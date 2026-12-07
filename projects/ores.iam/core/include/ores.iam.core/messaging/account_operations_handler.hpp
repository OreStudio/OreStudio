/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_IAM_MESSAGING_ACCOUNT_HANDLER_HPP
#define ORES_IAM_MESSAGING_ACCOUNT_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.iam.api/domain/session.hpp"
#include "ores.iam.api/messaging/account_operations_protocol.hpp"
#include "ores.iam.api/messaging/account_protocol.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.iam.core/domain/token_settings.hpp"
#include "ores.iam.core/messaging/principal.hpp"
#include "ores.iam.core/repository/account_party_repository.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/auth_event_log.hpp"
#include "ores.iam.core/repository/tenant_lookups.hpp"
#include "ores.iam.core/service/account_operations_service.hpp"
#include "ores.iam.core/service/account_setup_service.hpp"
#include "ores.iam.core/service/authorization_service.hpp"
#include "ores.iam.core/service/cache/party_cache.hpp"
#include "ores.iam.core/service/nats_signup_request_channel.hpp"
#include "ores.iam.core/service/signup_approval.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/concurrency/atomic_shared_ptr.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <boost/uuid/nil_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <format>
#include <memory>
#include <stdexcept>
#include <unordered_set>

namespace ores::iam::messaging {

namespace {

inline auto& account_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.iam.messaging.account_operations_handler");
    return instance;
}

inline std::vector<boost::uuids::uuid>
acct_compute_visible_party_ids(const service::cache::party_cache& cache,
                               const std::string& tenant_id,
                               const boost::uuids::uuid& party_id) {
    return cache.compute_visible_party_ids(tenant_id, party_id);
}

inline std::optional<refdata::domain::party>
acct_lookup_party(const service::cache::party_cache& cache,
                  const std::string& tenant_id,
                  const boost::uuids::uuid& party_id) {
    return cache.lookup(tenant_id, party_id);
}

/**
 * @brief One association, named as the member's own party list states it.
 *
 * The association carries the identifier alone, so the name, the short code,
 * the category and the business centre come from the party the cache holds. A
 * party the cache cannot name projects to empty strings rather than to a
 * half-read row: the screen states the gap instead of inventing a name.
 */
inline ores::iam::messaging::my_party
acct_project_my_party(const boost::uuids::uuid& party_id,
                      const std::optional<refdata::domain::party>& party) {
    return ores::iam::messaging::my_party{
        .party_id = boost::uuids::to_string(party_id),
        .name = party ? party->full_name : std::string{},
        .short_code = party ? party->short_code : std::string{},
        .party_category = party ? party->party_category : std::string{},
        .business_center_code = party ? party->business_center_code : std::string{}};
}

/**
 * @brief Names the parties a reporting shape is drawn under.
 *
 * The service states the parties by id, because it holds no party data. IAM's
 * party cache mirrors refdata's parties, so the name, the short code and the
 * parent come from it, reloaded once when a party is missing. The parent is
 * stated only when it is in scope too, so a viewer is not shown a party they
 * cannot see. A party the cache cannot name keeps empty strings: the screen
 * states the gap and invents no name.
 */
inline void
acct_name_tree_parties(service::cache::party_cache& cache,
                       const std::string& tenant_id,
                       std::vector<ores::iam::messaging::reporting_tree_party>& parties) {
    boost::uuids::string_generator sg;
    std::unordered_set<std::string> in_scope;
    for (const auto& party : parties) {
        in_scope.insert(party.party_id);
    }
    const auto lookup = [&](const std::string& id) {
        return acct_lookup_party(cache, tenant_id, sg(id));
    };
    if (std::any_of(parties.begin(), parties.end(), [&](const auto& party) {
            return !lookup(party.party_id);
        })) {
        (void)cache.load(tenant_id);
    }
    for (auto& party : parties) {
        const auto found = lookup(party.party_id);
        if (!found) {
            continue;
        }
        party.name = found->full_name;
        party.short_code = found->short_code;
        if (found->parent_party_id) {
            const auto parent = boost::uuids::to_string(*found->parent_party_id);
            if (in_scope.count(parent) > 0) {
                party.parent_party_id = parent;
            }
        }
    }
}

// Reads onboarding.party directly from the DB (never the party cache), so
// it is immune to cache staleness after a heavy import — unlike the
// party.status check it replaces, which conflated the party's own domain
// status with whether its provisioner wizard has run.
inline bool acct_is_party_onboarding_complete(const ores::database::context& ctx,
                                              const std::string& tenant_id_str,
                                              const std::string& party_id_str) {
    try {
        auto tid_result = ores::utility::uuid::tenant_id::from_string(tenant_id_str);
        if (!tid_result)
            return false;
        auto tenant_ctx = ctx.with_tenant(*tid_result, "");
        variability::service::system_settings_service sfs(tenant_ctx, tenant_id_str, party_id_str);
        sfs.refresh();
        return sfs.is_onboarding_party_complete();
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(account_handler_lg(), warn)
            << "Failed to check party onboarding completion: " << e.what();
    }
    return false;
}

inline std::string acct_lookup_tenant_name(const ores::database::context& ctx,
                                           const boost::uuids::uuid& tenant_id) {
    try {
        const auto tenants = repository::read_active_tenant_by_id(ctx, tenant_id);
        if (!tenants.empty())
            return tenants.front().name;
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to look up tenant name: " << e.what();
    }
    return {};
}

} // namespace

using ores::service::messaging::reply;
using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::log_handler_entry;
using namespace ores::logging;

class account_operations_handler {
public:
    account_operations_handler(ores::nats::service::client& nats,
                               const ores::database::context& ctx,
                               ores::security::jwt::jwt_authenticator signer,
                               std::shared_ptr<service::cache::party_cache> party_cache)
        : nats_(nats)
        , ctx_(ctx)
        , signer_(signer)
        , party_cache_(party_cache) {
        reload_token_settings();
    }

    /**
     * @brief The token settings as of the last reload.
     *
     * A handler holds the snapshot it read for the whole of its work, so a
     * reload landing mid-request cannot change the lifetimes the request is
     * already answering with.
     */
    [[nodiscard]] std::shared_ptr<const domain::token_settings> token_settings() const {
        return token_settings_.load();
    }

    void reload_token_settings() {
        try {
            variability::service::system_settings_service svc(
                ctx_, database::service::tenant_context::system_tenant_id);
            svc.refresh();
            token_settings_.store(
                std::make_shared<const domain::token_settings>(domain::token_settings::load(svc)));
        } catch (const std::exception& e) {
            using namespace ores::logging;
            ORES_LOG_SEV(account_handler_lg(), warn)
                << "Failed to load token settings, using defaults: " << e.what();
        }
    }

    void save(ores::nats::message msg) {
        using ores::service::messaging::is_workflow_command;
        using ores::service::messaging::extract_workflow_header;
        using ores::service::messaging::publish_step_completion;
        using ores::service::messaging::check_step_idempotency;
        using ores::workflow::messaging::step_id_header;
        using ores::workflow::messaging::instance_id_header;
        using ores::workflow::messaging::tenant_id_header;

        // Workflow step command: bypass JWT auth; use X-Tenant-Id header.
        if (is_workflow_command(msg)) {
            const auto step_id = extract_workflow_header(msg, step_id_header);
            const auto inst_id = extract_workflow_header(msg, instance_id_header);
            const auto tenant_id = extract_workflow_header(msg, tenant_id_header);

            // Idempotency guard: replay cached result if this step already completed.
            if (auto cached = check_step_idempotency(nats_, step_id, tenant_id)) {
                publish_step_completion(nats_,
                                        step_id,
                                        inst_id,
                                        cached->outcome,
                                        cached->result_json,
                                        cached->error_message,
                                        cached->log);
                return;
            }

            auto req = decode<save_account_request>(msg);
            if (!req) {
                publish_step_completion(nats_,
                                        step_id,
                                        inst_id,
                                        ores::workflow::messaging::step_outcome::failed,
                                        "",
                                        "Failed to decode save_account_request");
                return;
            }
            try {
                using ores::database::service::tenant_context;
                auto wf_ctx = tenant_context::with_tenant(ctx_, tenant_id);

                const auto username = username_of(req->principal);

                service::account_operations_service acct_svc(wf_ctx);
                auto auth_svc = std::make_shared<service::authorization_service>(wf_ctx);
                service::account_setup_service setup_svc(acct_svc, auth_svc);
                auto acct = setup_svc.create_account(
                    username, req->email, req->password, ctx_.service_account());

                ORES_LOG_SEV(account_handler_lg(), debug)
                    << "Workflow step completed: " << msg.subject;
                const auto resp = save_account_response{
                    .success = true, .account_id = boost::uuids::to_string(acct.id)};
                publish_step_completion(
                    nats_,
                    step_id,
                    inst_id,
                    ores::workflow::messaging::step_outcome::completed,
                    ores::utility::codec::wire_traits<save_account_response>::write_json(resp),
                    "");
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), error)
                    << "Workflow step failed: " << msg.subject << " — " << e.what();
                publish_step_completion(nats_,
                                        step_id,
                                        inst_id,
                                        ores::workflow::messaging::step_outcome::failed,
                                        "",
                                        e.what());
            }
            return;
        }

        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<save_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto base_ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!base_ctx_expected) {
                error_reply(nats_, msg, base_ctx_expected.error());
                return;
            }
            const auto& base_ctx = *base_ctx_expected;
            if (!has_permission(base_ctx, "iam::accounts:create")) {
                error_reply(nats_, msg, ores::service::error_code::forbidden);
                return;
            }

            // Parse principal: if username@hostname, route to that tenant's
            // context so accounts can be created in any tenant by a system
            // admin whose JWT is in the system tenant.
            const auto principal = split_principal(req->principal);
            const auto& username = principal.username;
            ores::database::context op_ctx = base_ctx;
            if (principal.has_hostname) {
                const auto& hostname = principal.hostname;
                const auto tenants = repository::read_active_tenant_by_hostname(ctx_, hostname);
                if (!tenants.empty()) {
                    using ores::database::service::tenant_context;
                    op_ctx = tenant_context::with_tenant(
                        ctx_, boost::uuids::to_string(tenants.front().id));
                } else {
                    throw std::runtime_error("Tenant not found for hostname: " + hostname +
                                             ". Cannot create account in an unknown tenant.");
                }
            }

            service::account_operations_service acct_svc(op_ctx);
            auto auth_svc = std::make_shared<service::authorization_service>(op_ctx);
            service::account_setup_service setup_svc(acct_svc, auth_svc);
            auto acct =
                setup_svc.create_account(username, req->email, req->password, base_ctx.actor());
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_,
                  msg,
                  save_account_response{.success = true,
                                        .account_id = boost::uuids::to_string(acct.id)});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, save_account_response{.success = false, .message = e.what()});
        }
    }

    void remove(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<delete_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;
            if (!has_permission(ctx, "iam::accounts:delete")) {
                error_reply(nats_, msg, ores::service::error_code::forbidden);
                return;
            }
            service::account_operations_service svc(ctx);
            boost::uuids::string_generator sg;
            svc.delete_account(sg(req->account_id));
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, delete_account_response{.success = true});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, delete_account_response{.success = false, .message = e.what()});
        }
    }

    void lock(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<lock_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        lock_account_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:lock")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::account_operations_service svc(ctx);
        boost::uuids::string_generator sg;
        for (const auto& id : req->account_ids) {
            try {
                svc.lock_account(sg(id), std::format("Locked by {}", ctx.actor()));
                resp.results.push_back({.success = true});
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
                resp.results.push_back({.success = false, .message = e.what()});
            }
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void unlock(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<unlock_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        unlock_account_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:unlock")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::account_operations_service svc(ctx);
        boost::uuids::string_generator sg;
        for (const auto& id : req->account_ids) {
            try {
                svc.unlock_account(sg(id), std::format("Unlocked by {}", ctx.actor()));
                resp.results.push_back({.success = true});
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
                resp.results.push_back({.success = false, .message = e.what()});
            }
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void waiting_accounts(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<waiting_accounts_request>(msg);
        if (!req) {
            /*
             * A caller that cannot be read is still a caller waiting for an answer, so
             * the refusal is a reply rather than a silence.
             */
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            reply(nats_,
                  msg,
                  waiting_accounts_response{
                      .result = {.outcome = ores::utility::domain::outcome::invalid,
                                 .code = "invalid_request",
                                 .message = "The request could not be read."}});
            return;
        }
        waiting_accounts_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        try {
            service::account_operations_service svc(ctx);
            std::uint64_t total = 0;
            for (const auto& row : svc.list_waiting_accounts(req->offset, req->limit, total)) {
                resp.rows.push_back(
                    waiting_account_row{.account_id = row.account_id,
                                        .username = row.username,
                                        .email = row.email,
                                        .provider_code = row.provider_code,
                                        .provider_display_name = row.provider_display_name,
                                        .issuer = row.issuer,
                                        .subject = row.subject,
                                        .email_verified = row.email_verified,
                                        .linked_at = row.linked_at});
            }
            resp.total = total;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.message = e.what();
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void sign_up_account(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<sign_up_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            reply(nats_,
                  msg,
                  sign_up_account_response{
                      .result = {.outcome = ores::utility::domain::outcome::invalid,
                                 .code = "invalid_request",
                                 .message = "The request could not be read."}});
            return;
        }
        sign_up_account_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        try {
            service::account_operations_service svc(ctx);
            const auto account = svc.sign_up_account(req->request_id);
            if (!account) {
                /*
                 * A request that holds no account is answered rather than refused:
                 * a caller asking about one that has been decided is asking a fair
                 * question, and the answer is that there is nothing to open.
                 */
                resp.result.outcome = ores::utility::domain::outcome::missing;
                resp.result.code = "no_sign_up_account";
                resp.result.message = "That request is about no waiting account.";
            } else {
                resp.account_id = account->id;
                resp.username = account->username;
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.message = e.what();
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void decide_sign_up(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<decide_sign_up_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            reply(nats_,
                  msg,
                  decide_sign_up_response{
                      .result = {.outcome = ores::utility::domain::outcome::invalid,
                                 .code = "invalid_request",
                                 .message = "The request could not be read."}});
            return;
        }
        decide_sign_up_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:update")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        try {
            boost::uuids::string_generator sg;
            const auto account_id = sg(req->account_id);

            /*
             * The decision is the use case's: it asks the rule the write
             * applies, closes the request that asks about the account, and
             * writes the account after it. IAM cannot hold the request in the
             * transaction, so the two commits are ordered rather than shared.
             */
            service::nats_signup_request_channel channel(nats_);
            service::signup_approval approval(channel, ctx_, signer_);
            const auto answer = approval.decide(ctx,
                                                ores::service::messaging::caller_token(msg),
                                                account_id,
                                                req->decision,
                                                req->party_ids,
                                                req->role_ids,
                                                req->change_reason_code,
                                                req->change_commentary);
            resp.result.outcome = answer.outcome;
            resp.result.code = answer.code;
            resp.result.message = answer.message;
            resp.account_status = answer.account_status;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.message = e.what();
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    /**
     * @brief What the signed-in person may know about their own sign-up.
     *
     * This read asks no permission, and that is its whole point: an account
     * that waits for a decision holds no role and therefore no permission, and
     * a person who is nobody yet must still learn that they are waiting, since
     * when, and until when. The subject is the session, so the read cannot name
     * another account and tells a caller nothing about anybody else.
     */
    void my_sign_up(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<my_sign_up_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            reply(nats_,
                  msg,
                  my_sign_up_response{.result = {.outcome = ores::utility::domain::outcome::invalid,
                                                 .code = "invalid_request",
                                                 .message = "The request could not be read."}});
            return;
        }
        my_sign_up_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        try {
            /*
             * The caller's own account, read by the name the session carries.
             * The account policy lets a person read their own row, which is why
             * this read needs no permission of its own.
             */
            repository::account_repository accounts;
            const auto rows = accounts.read_latest_by_username(ctx, ctx.actor());
            if (rows.empty()) {
                resp.result.outcome = ores::utility::domain::outcome::missing;
                resp.result.code = "no_account";
                resp.result.message = "The session names no account.";
            } else {
                service::nats_signup_request_channel channel(nats_);
                service::signup_approval approval(channel, ctx_, signer_);
                const auto facts = approval.read_waiting_facts(ctx, rows.front().id);
                if (!facts) {
                    /*
                     * A person nobody asked about is answered rather than
                     * refused: they are signed in, and the fact that no
                     * question stands is the answer to the question.
                     */
                    resp.result.outcome = ores::utility::domain::outcome::missing;
                    resp.result.code = "no_sign_up";
                    resp.result.message = "No decision is outstanding for this account.";
                    resp.account_status = rows.front().account_status;
                } else {
                    resp.result.outcome = ores::utility::domain::outcome::ok;
                    resp.account_status = facts->account_status;
                    resp.state_code = facts->state_code;
                    resp.requested_at =
                        ores::platform::time::datetime::to_iso8601_utc(facts->requested_at);
                    if (facts->expires_at)
                        resp.expires_at =
                            ores::platform::time::datetime::to_iso8601_utc(*facts->expires_at);
                }
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.message = e.what();
        }
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void reset_password(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<reset_password_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        reset_password_response resp;
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "iam::accounts:reset_password")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        // Reissuing a password writes a credential, which is a different
        // access path from the profile write. It takes the credential's own
        // code, so a role that may edit an account cannot thereby change what
        // the account signs in with.
        if (!has_permission(ctx, "iam::account_credentials:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        service::account_operations_service svc(ctx);
        boost::uuids::string_generator sg;
        for (const auto& id_str : req->account_ids) {
            try {
                auto account_id = sg(id_str);
                auto err = svc.reset_password(account_id, req->new_password);
                if (err.empty()) {
                    resp.results.push_back({.success = true});
                } else {
                    resp.results.push_back({.success = false, .message = err});
                }
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
                resp.results.push_back({.success = false, .message = e.what()});
            }
        }
        resp.success = true;
        ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    void change_password(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<change_password_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto token = ores::service::messaging::caller_token(msg);
            if (token.empty()) {
                reply(nats_,
                      msg,
                      change_password_response{.success = false,
                                               .message = "Missing authorization token"});
                return;
            }
            auto claims_result = signer_.validate(token);
            if (!claims_result) {
                reply(nats_,
                      msg,
                      change_password_response{.success = false,
                                               .message = "Invalid or expired token"});
                return;
            }
            boost::uuids::string_generator sg;
            auto account_id = sg(claims_result->subject);
            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;
            service::account_operations_service svc(ctx);
            auto err = svc.change_password(account_id, req->current_password, req->new_password);
            if (err.empty()) {
                ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
                reply(nats_, msg, change_password_response{.success = true});
            } else {
                reply(nats_, msg, change_password_response{.success = false, .message = err});
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            // The caller is told the change failed, never the exception's own text.
            reply(nats_,
                  msg,
                  change_password_response{.success = false,
                                           .message = "The password could not be changed."});
        }
    }

    void update(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<update_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;
            if (!has_permission(ctx, "iam::accounts:update")) {
                error_reply(nats_, msg, ores::service::error_code::forbidden);
                return;
            }
            boost::uuids::string_generator sg;
            const auto account_id = sg(req->account_id);

            std::optional<boost::uuids::uuid> default_party_id;
            if (!req->default_party_id.empty()) {
                boost::uuids::uuid party_id;
                try {
                    party_id = sg(req->default_party_id);
                } catch (const std::exception&) {
                    reply(nats_,
                          msg,
                          update_account_response{.success = false,
                                                  .message = "Invalid default_party_id format"});
                    return;
                }
                repository::account_party_repository ap_repo(ctx);
                auto parties = ap_repo.read_latest_by_account(account_id);
                const bool is_member =
                    std::any_of(parties.begin(), parties.end(), [&](const auto& ap) {
                        return ap.party_id == party_id;
                    });
                if (!is_member) {
                    reply(nats_,
                          msg,
                          update_account_response{
                              .success = false,
                              .message = "Account is not a member of the requested default party"});
                    return;
                }
                default_party_id = party_id;
            }

            auto reports_to_account_id = boost::uuids::nil_uuid();
            if (!req->reports_to_account_id.empty()) {
                try {
                    reports_to_account_id = sg(req->reports_to_account_id);
                } catch (const std::exception&) {
                    reply(nats_,
                          msg,
                          update_account_response{
                              .success = false, .message = "Invalid reports_to_account_id format"});
                    return;
                }
            }

            auto image_id = boost::uuids::nil_uuid();
            if (!req->image_id.empty()) {
                try {
                    image_id = sg(req->image_id);
                } catch (const std::exception&) {
                    reply(nats_,
                          msg,
                          update_account_response{.success = false,
                                                  .message = "Invalid image_id format"});
                    return;
                }
            }

            service::account_operations_service svc(ctx);
            svc.update_account(account_id,
                               req->email,
                               req->full_name,
                               default_party_id,
                               req->job_title,
                               reports_to_account_id,
                               image_id,
                               ctx.actor(),
                               req->change_reason_code,
                               req->change_commentary);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, update_account_response{.success = true});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, update_account_response{.success = false, .message = e.what()});
        }
    }

    void update_email(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<update_my_email_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto token = ores::service::messaging::caller_token(msg);
            if (token.empty()) {
                reply(nats_,
                      msg,
                      update_my_email_response{.success = false,
                                               .message = "Missing authorization token"});
                return;
            }
            auto claims_result = signer_.validate(token);
            if (!claims_result) {
                reply(nats_,
                      msg,
                      update_my_email_response{.success = false,
                                               .message = "Invalid or expired token"});
                return;
            }
            boost::uuids::string_generator sg;
            auto account_id = sg(claims_result->subject);
            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;
            service::account_operations_service svc(ctx);
            auto err = svc.update_my_email(account_id, req->email);
            if (err.empty()) {
                ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
                reply(nats_, msg, update_my_email_response{.success = true});
            } else {
                reply(nats_, msg, update_my_email_response{.success = false, .message = err});
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, update_my_email_response{.success = false, .message = e.what()});
        }
    }

    void set_default_party(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<set_my_default_party_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto token = ores::service::messaging::caller_token(msg);
            if (token.empty()) {
                reply(nats_,
                      msg,
                      set_my_default_party_response{.success = false,
                                                    .message = "Missing authorization token"});
                return;
            }
            auto claims_result = signer_.validate(token);
            if (!claims_result) {
                reply(nats_,
                      msg,
                      set_my_default_party_response{.success = false,
                                                    .message = "Invalid or expired token"});
                return;
            }
            boost::uuids::string_generator sg;
            auto account_id = sg(claims_result->subject);

            // An empty party states "no default", which is the only way the
            // request can say it: a party id is a UUID, so an empty string is
            // unambiguous. Nothing is checked against the account's parties,
            // because clearing names none.
            const bool clearing = req->party_id.empty();
            boost::uuids::uuid party_id;
            if (!clearing) {
                try {
                    party_id = sg(req->party_id);
                } catch (const std::exception&) {
                    ORES_LOG_SEV(account_handler_lg(), warn)
                        << "set_default_party: invalid party_id: " << req->party_id;
                    reply(nats_,
                          msg,
                          set_my_default_party_response{.success = false,
                                                        .message = "Invalid party_id format"});
                    return;
                }
            }

            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;

            if (clearing) {
                service::account_operations_service svc(ctx);
                auto err = svc.set_my_default_party(account_id, std::nullopt);
                if (err.empty()) {
                    ORES_LOG_SEV(account_handler_lg(), debug)
                        << "Completed " << msg.subject << " (cleared)";
                    reply(nats_, msg, set_my_default_party_response{.success = true});
                } else {
                    reply(nats_,
                          msg,
                          set_my_default_party_response{.success = false, .message = err});
                }
                return;
            }

            repository::account_party_repository ap_repo(ctx);
            auto parties = ap_repo.read_latest_by_account(account_id);
            const bool is_member = std::any_of(parties.begin(), parties.end(), [&](const auto& ap) {
                return ap.party_id == party_id;
            });
            if (!is_member) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "set_default_party: party " << req->party_id
                    << " not in account's party list (account has " << parties.size()
                    << " parties)";
                reply(nats_,
                      msg,
                      set_my_default_party_response{
                          .success = false, .message = "User is not a member of requested party"});
                return;
            }

            service::account_operations_service svc(ctx);
            auto err = svc.set_my_default_party(account_id, party_id);
            if (err.empty()) {
                ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
                reply(nats_, msg, set_my_default_party_response{.success = true});
            } else {
                reply(nats_, msg, set_my_default_party_response{.success = false, .message = err});
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, set_my_default_party_response{.success = false, .message = e.what()});
        }
    }

    /**
     * @brief Serves iam.v1.ops.update_self_account.
     *
     * The adapter decides nothing: it reads the account from the validated
     * token -- an account identifier is not among the request context's
     * names -- and calls the service, which holds the list of fields a
     * member owns and reports the refusal.
     */
    void update_self(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<update_self_account_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.update_self_account(*req, account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            // The service reports what it decided in the response; an
            // exception here is the store failing, which is a different
            // thing and is reported as such. The store's own text describes
            // the schema to whoever reads it, so it stays in the log.
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            update_self_account_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The write failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.update_self_account_contact_information.
     *
     * Served from this handler rather than the contact-information handler
     * because the contact handler is generated from the entity's CRUD
     * operations, which have no self verb; the operation belongs to the
     * account_operations model, whose surface is this hand-written handler.
     */
    void update_self_account_contact_information(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<update_self_account_contact_information_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.update_self_account_contact_information(*req, account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            update_self_account_contact_information_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The write failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_my_account_contact_information.
     *
     * The account comes from the validated token, so the read can answer only
     * the caller's own record and needs no permission. It is a self read on
     * the allow-list of Authorised reads.
     */
    void get_my_account_contact_information(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.get_my_account_contact_information(account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_my_account_contact_information_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_my_account.
     *
     * The account comes from the validated token, so the read can answer only
     * the caller's own account and needs no permission. It is a self read on
     * the allow-list of Authorised reads.
     */
    void get_my_account(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.get_my_account(account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_my_account_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_my_login_info.
     *
     * The account comes from the validated token, so the read can answer only
     * the caller's own sign-in state and needs no permission. It is a self read
     * on the allow-list of Authorised reads.
     */
    void get_my_login_info(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.get_my_login_info(account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_my_login_info_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_my_sessions.
     *
     * The account comes from the validated token, so the read can answer only
     * the caller's own sessions and needs no permission. It is a self read on
     * the allow-list of Authorised reads.
     */
    void get_my_sessions(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            service::account_operations_service svc(ctx);
            auto response = svc.get_my_sessions(account_id);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_my_sessions_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_my_parties.
     *
     * The account comes from the validated token, so the read answers only the
     * caller's own list and needs no permission. The associations come from the
     * junction repository and the names from IAM's party cache, which is
     * reloaded once when a party is missing from it. A party the cache still
     * cannot name answers with empty strings: the screen shows the gap rather
     * than a half-read row.
     */
    void get_my_parties(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;

            repository::account_repository account_repo;
            const auto accounts =
                account_repo.read_latest(ctx, boost::uuids::to_string(account_id));
            if (accounts.empty()) {
                get_my_parties_response missing;
                missing.result.outcome = ores::utility::domain::outcome::missing;
                missing.result.code = "account_missing";
                missing.result.message = "The signed-in account was not found.";
                reply(nats_, msg, missing);
                return;
            }
            const auto& account = accounts.front();
            const auto tenant_id = account.tenant_id.to_string();

            repository::account_party_repository party_repo(ctx);
            const auto associations = party_repo.read_latest_by_account(account_id);

            const bool cache_miss =
                std::any_of(associations.begin(), associations.end(), [&](const auto& ap) {
                    return !acct_lookup_party(*party_cache_, tenant_id, ap.party_id);
                });
            if (cache_miss)
                (void)party_cache_->load(tenant_id);

            get_my_parties_response response;
            response.result.outcome = ores::utility::domain::outcome::ok;
            response.default_party_id = account.default_party_id ?
                                            boost::uuids::to_string(*account.default_party_id) :
                                            std::string{};
            for (const auto& ap : associations) {
                response.parties.push_back(acct_project_my_party(
                    ap.party_id, acct_lookup_party(*party_cache_, tenant_id, ap.party_id)));
            }
            ORES_LOG_SEV(account_handler_lg(), debug)
                << "Completed " << msg.subject << " with " << response.parties.size() << " parties";
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_my_parties_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.set_reporting_line.
     *
     * An administered write, so the caller needs =iam::accounts:update=. The
     * service owns the decisions — which account, the version precondition and
     * the refusal — and this adapter only carries them.
     */
    void set_reporting_line(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<set_reporting_line_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto ctx_expected = ores::service::service::make_request_context(
                ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
            if (!ctx_expected) {
                error_reply(nats_, msg, ctx_expected.error());
                return;
            }
            const auto& ctx = *ctx_expected;
            if (!has_permission(ctx, "iam::accounts:update")) {
                error_reply(nats_, msg, ores::service::error_code::forbidden);
                return;
            }
            service::account_operations_service svc(ctx);
            auto response = svc.set_reporting_line(*req);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            set_reporting_line_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The write failed.";
            reply(nats_, msg, failure);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_reporting_tree.
     *
     * A read of the tenant's own roster, which names no tenant: row-level
     * security bounds what it can see. A caller with =iam::accounts:read= reads
     * the accounts the account policy admits: those that work in a party the
     * caller's own account works in, which is the whole tenant for a tenant
     * administrator. A caller with =iam::organisation:read= and not that code
     * reads the parties their own account works in, and the people who report to
     * them. The node carries no email or contact detail.
     */
    void get_reporting_tree(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<get_reporting_tree_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto scope = self_request_scope(msg);
            if (!scope)
                return;
            const auto& [account_id, ctx] = *scope;
            // The scope follows what the caller holds: the accounts permission
            // reads what the account policy admits, the organisation permission
            // reads the parties the caller's own account works in, and a caller
            // with neither is refused.
            const bool tenant_wide = has_permission(ctx, "iam::accounts:read");
            if (!tenant_wide && !has_permission(ctx, "iam::organisation:read")) {
                error_reply(nats_, msg, ores::service::error_code::forbidden);
                return;
            }
            service::account_operations_service svc(ctx);
            auto response = svc.get_reporting_tree(
                *req, tenant_wide ? std::nullopt : std::optional<boost::uuids::uuid>{account_id});
            acct_name_tree_parties(*party_cache_, ctx.tenant_id().to_string(), response.parties);
            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, response);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_reporting_tree_response failure;
            failure.result.outcome = ores::utility::domain::outcome::failed;
            failure.result.code = "internal_error";
            failure.result.message = "The read failed.";
            reply(nats_, msg, failure);
        }
    }

    void select_party(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<select_party_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto token = ores::service::messaging::caller_token(msg);
            if (token.empty()) {
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Missing authorization token"});
                return;
            }

            auto claims_result = signer_.validate(token);
            if (!claims_result) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "select_party: JWT validation failed";
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid or expired token"});
                return;
            }
            if (claims_result->audience != security::jwt::party_selection_audience) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "select_party: unexpected token audience: " << claims_result->audience;
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid or expired token"});
                return;
            }

            boost::uuids::string_generator sg;
            auto account_id = sg(claims_result->subject);
            ORES_LOG_SEV(account_handler_lg(), debug)
                << "select_party: account=" << claims_result->subject
                << " requested_party=" << req->party_id;

            // Build the DB context directly from the already-validated claims.
            // Do NOT call make_request_context here — it re-validates the JWT
            // using the standard audience ("authenticated"), which would reject
            // the "select_party_only" token.
            const auto tenant_id_str = claims_result->tenant_id.value_or("");
            if (tenant_id_str.empty()) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "select_party: token has no tenant_id";
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Invalid token: missing tenant"});
                return;
            }
            auto tid_result = ores::utility::uuid::tenant_id::from_string(tenant_id_str);
            if (!tid_result) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "select_party: invalid tenant_id in token: " << tenant_id_str;
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Invalid token: malformed tenant"});
                return;
            }
            const auto ctx = ctx_.with_tenant(*tid_result, claims_result->username.value_or(""));

            boost::uuids::uuid requested_party_id;
            try {
                requested_party_id = sg(req->party_id);
            } catch (const std::exception&) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "select_party: invalid party_id: " << req->party_id;
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid party_id format"});
                return;
            }
            repository::account_party_repository ap_repo(ctx);
            auto parties = ap_repo.read_latest_by_account(account_id);

            ORES_LOG_SEV(account_handler_lg(), debug)
                << "select_party: account has " << parties.size() << " party membership(s)";

            bool is_member = false;
            for (const auto& ap : parties) {
                if (ap.party_id == requested_party_id) {
                    is_member = true;
                    break;
                }
            }

            if (!is_member) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "select_party: party " << req->party_id
                    << " not in account's party list (account has " << parties.size()
                    << " parties)";
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "User is not a member of requested party"});
                return;
            }

            auto visible =
                acct_compute_visible_party_ids(*party_cache_, tenant_id_str, requested_party_id);

            security::jwt::jwt_claims new_claims;
            new_claims.subject = claims_result->subject;
            new_claims.issued_at = std::chrono::system_clock::now();
            new_claims.expires_at =
                new_claims.issued_at + std::chrono::seconds(token_settings()->access_lifetime_s);
            new_claims.username = claims_result->username;
            new_claims.email = claims_result->email;
            new_claims.tenant_id = tenant_id_str;
            new_claims.party_id = boost::uuids::to_string(requested_party_id);
            new_claims.roles =
                service::authorization_service(ctx).get_effective_permissions(account_id);
            // Carry the session identifiers forward so logout can end
            // the session record created at login.
            new_claims.session_id = claims_result->session_id;
            new_claims.session_start_time = claims_result->session_start_time;
            for (const auto& vid : visible)
                new_claims.visible_party_ids.push_back(boost::uuids::to_string(vid));

            auto new_token = signer_.create_token(new_claims).value_or("");

            std::string t_name;
            std::string p_name;
            try {
                auto tid = sg(tenant_id_str);
                t_name = acct_lookup_tenant_name(ctx, tid);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to look up tenant name during "
                                                            "party selection: "
                                                         << e.what();
            }
            const bool onboarding_complete = acct_is_party_onboarding_complete(
                ctx, tenant_id_str, boost::uuids::to_string(requested_party_id));
            const bool party_setup_required = !onboarding_complete;
            std::string party_setup_warning;
            if (const auto p =
                    acct_lookup_party(*party_cache_, tenant_id_str, requested_party_id)) {
                p_name = p->full_name;
                if (party_setup_required) {
                    ORES_LOG_SEV(account_handler_lg(), info)
                        << "select_party: party_setup_required=true for party "
                        << boost::uuids::to_string(requested_party_id);
                } else if (p->status == "Inactive") {
                    party_setup_warning =
                        "Party setup completed, but the party is still marked Inactive.";
                    ORES_LOG_SEV(account_handler_lg(), warn)
                        << "select_party: onboarding.party complete but party "
                        << boost::uuids::to_string(requested_party_id) << " still Inactive";
                }
            } else {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "select_party: party not found in cache for party "
                    << boost::uuids::to_string(requested_party_id);
            }

            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            /*
             * The login that led here recorded nothing, because an account
             * with several parties only finishes signing in when one is
             * chosen. This is the sign-in event, so it is recorded here --
             * against the chosen party, since that is the scope the session
             * actually opened in. A failure to record it must not refuse a
             * sign-in that already succeeded.
             */
            try {
                repository::auth_event_log ev_repo(ctx);
                ev_repo.record_login_success(std::chrono::system_clock::now(),
                                             tenant_id_str,
                                             boost::uuids::to_string(account_id),
                                             claims_result->username.value_or(""),
                                             claims_result->session_id.value_or(""),
                                             boost::uuids::to_string(requested_party_id));
            } catch (const std::exception& ev_err) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "Failed to record login_success event: " << ev_err.what();
            }
            reply(nats_,
                  msg,
                  select_party_response{.success = true,
                                        .message = "Party selected",
                                        .token = new_token,
                                        .username = claims_result->username.value_or(""),
                                        .tenant_name = t_name,
                                        .party_name = p_name,
                                        .party_setup_required = party_setup_required,
                                        .party_setup_warning = party_setup_warning,
                                        .access_lifetime_s = token_settings()->access_lifetime_s});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, select_party_response{.success = false, .message = e.what()});
        }
    }

    /**
     * @brief Re-scopes an already-logged-in session to a different party.
     *
     * Intentionally a near-duplicate of select_party() above rather than a
     * shared helper -- the only real difference is which token audience is
     * accepted (any normal, already-authenticated session token, instead of
     * select_party's single-use "select_party_only"), and the two are kept
     * fully independent so a future change to one's validation rules can
     * never accidentally weaken the other's. See switch_party_request's own
     * doc comment (account_protocol.hpp) for why this is a separate subject
     * rather than a relaxed select_party.
     */
    void switch_party(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(account_handler_lg(), msg);
        auto req = decode<switch_party_request>(msg);
        if (!req) {
            ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        try {
            auto token = ores::service::messaging::caller_token(msg);
            if (token.empty()) {
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Missing authorization token"});
                return;
            }

            auto claims_result = signer_.validate(token);
            if (!claims_result) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "switch_party: JWT validation failed";
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid or expired token"});
                return;
            }
            // Reject only the login-pending, single-use token -- a normal,
            // already-authenticated session token has an empty audience
            // (jwt_claims::audience is only ever set to a non-empty value
            // for that one special case, in auth_handler.hpp), not the
            // literal string "authenticated".
            if (claims_result->audience == security::jwt::party_selection_audience) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "switch_party: rejecting single-use select_party_only token -- "
                       "use select_party to complete initial login instead";
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid or expired token"});
                return;
            }

            boost::uuids::string_generator sg;
            auto account_id = sg(claims_result->subject);
            ORES_LOG_SEV(account_handler_lg(), debug)
                << "switch_party: account=" << claims_result->subject
                << " requested_party=" << req->party_id;

            const auto tenant_id_str = claims_result->tenant_id.value_or("");
            if (tenant_id_str.empty()) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "switch_party: token has no tenant_id";
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Invalid token: missing tenant"});
                return;
            }
            auto tid_result = ores::utility::uuid::tenant_id::from_string(tenant_id_str);
            if (!tid_result) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "switch_party: invalid tenant_id in token: " << tenant_id_str;
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "Invalid token: malformed tenant"});
                return;
            }
            const auto ctx = ctx_.with_tenant(*tid_result, claims_result->username.value_or(""));

            boost::uuids::uuid requested_party_id;
            try {
                requested_party_id = sg(req->party_id);
            } catch (const std::exception&) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "switch_party: invalid party_id: " << req->party_id;
                reply(
                    nats_,
                    msg,
                    select_party_response{.success = false, .message = "Invalid party_id format"});
                return;
            }
            repository::account_party_repository ap_repo(ctx);
            auto parties = ap_repo.read_latest_by_account(account_id);

            ORES_LOG_SEV(account_handler_lg(), debug)
                << "switch_party: account has " << parties.size() << " party membership(s)";

            bool is_member = false;
            for (const auto& ap : parties) {
                if (ap.party_id == requested_party_id) {
                    is_member = true;
                    break;
                }
            }

            if (!is_member) {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "switch_party: party " << req->party_id
                    << " not in account's party list (account has " << parties.size()
                    << " parties)";
                reply(nats_,
                      msg,
                      select_party_response{.success = false,
                                            .message = "User is not a member of requested party"});
                return;
            }

            auto visible =
                acct_compute_visible_party_ids(*party_cache_, tenant_id_str, requested_party_id);

            security::jwt::jwt_claims new_claims;
            new_claims.subject = claims_result->subject;
            new_claims.issued_at = std::chrono::system_clock::now();
            new_claims.expires_at =
                new_claims.issued_at + std::chrono::seconds(token_settings()->access_lifetime_s);
            new_claims.username = claims_result->username;
            new_claims.email = claims_result->email;
            new_claims.tenant_id = tenant_id_str;
            new_claims.party_id = boost::uuids::to_string(requested_party_id);
            new_claims.roles =
                service::authorization_service(ctx).get_effective_permissions(account_id);
            // Carry the session identifiers forward so logout can end
            // the session record created at login.
            new_claims.session_id = claims_result->session_id;
            new_claims.session_start_time = claims_result->session_start_time;
            for (const auto& vid : visible)
                new_claims.visible_party_ids.push_back(boost::uuids::to_string(vid));

            auto new_token = signer_.create_token(new_claims).value_or("");

            std::string t_name;
            std::string p_name;
            try {
                auto tid = sg(tenant_id_str);
                t_name = acct_lookup_tenant_name(ctx, tid);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(account_handler_lg(), warn) << "Failed to look up tenant name during "
                                                            "party switch: "
                                                         << e.what();
            }
            const bool onboarding_complete = acct_is_party_onboarding_complete(
                ctx, tenant_id_str, boost::uuids::to_string(requested_party_id));
            const bool party_setup_required = !onboarding_complete;
            std::string party_setup_warning;
            if (const auto p =
                    acct_lookup_party(*party_cache_, tenant_id_str, requested_party_id)) {
                p_name = p->full_name;
                if (party_setup_required) {
                    ORES_LOG_SEV(account_handler_lg(), info)
                        << "switch_party: party_setup_required=true for party "
                        << boost::uuids::to_string(requested_party_id);
                } else if (p->status == "Inactive") {
                    party_setup_warning =
                        "Party setup completed, but the party is still marked Inactive.";
                    ORES_LOG_SEV(account_handler_lg(), warn)
                        << "switch_party: onboarding.party complete but party "
                        << boost::uuids::to_string(requested_party_id) << " still Inactive";
                }
            } else {
                ORES_LOG_SEV(account_handler_lg(), warn)
                    << "switch_party: party not found in cache for party "
                    << boost::uuids::to_string(requested_party_id);
            }

            ORES_LOG_SEV(account_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_,
                  msg,
                  select_party_response{.success = true,
                                        .message = "Party switched",
                                        .token = new_token,
                                        .username = claims_result->username.value_or(""),
                                        .tenant_name = t_name,
                                        .party_name = p_name,
                                        .party_setup_required = party_setup_required,
                                        .party_setup_warning = party_setup_warning,
                                        .access_lifetime_s = token_settings()->access_lifetime_s});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(account_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, select_party_response{.success = false, .message = e.what()});
        }
    }

private:
    /**
     * @brief Resolves the caller's own account and request context.
     *
     * The self subjects carry no account id, so the account comes from the
     * bearer token. A refusal -- no token, a token that does not validate, a
     * token whose subject is not an account id, or an unusable request
     * context -- is answered through the message here, and the call returns
     * nothing, so the caller's own reply is reserved for what the service
     * decided.
     */
    std::optional<std::pair<boost::uuids::uuid, ores::database::context>>
    self_request_scope(const ores::nats::message& msg) {
        auto token = ores::service::messaging::caller_token(msg);
        if (token.empty()) {
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        auto claims_result = signer_.validate(token);
        if (!claims_result) {
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        boost::uuids::string_generator sg;
        boost::uuids::uuid account_id;
        try {
            account_id = sg(claims_result->subject);
        } catch (const std::exception&) {
            ORES_LOG_SEV(account_handler_lg(), warn)
                << "Self request refused: token subject is not an account id: "
                << claims_result->subject;
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        auto ctx_expected = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return std::nullopt;
        }
        return std::make_pair(account_id, *ctx_expected);
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::security::jwt::jwt_authenticator signer_;
    std::shared_ptr<service::cache::party_cache> party_cache_;
    // Written by reload_token_settings, which the settings-change event now
    // calls from a NATS dispatch thread, and read by every request handler on
    // its own thread. Handlers take a snapshot through token_settings(), so a
    // reader sees one whole settings object rather than a half-written one.
    // Initialised rather than left empty, because the reload can fail and a
    // handler that reads it anyway must find the defaults, not a null pointer.
    platform::concurrency::atomic_shared_ptr<const domain::token_settings> token_settings_{
        std::make_shared<const domain::token_settings>()};
};

} // namespace ores::iam::messaging
#endif
