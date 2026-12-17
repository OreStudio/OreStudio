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
#ifndef ORES_IAM_MESSAGING_AUTH_HANDLER_HPP
#define ORES_IAM_MESSAGING_AUTH_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/repository_exception.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.geo/service/geolocation_service.hpp"
#include "ores.iam.api/domain/role_codec.hpp"
#include "ores.iam.api/domain/session_codec.hpp"
#include "ores.iam.api/messaging/external_link_protocol.hpp"
#include "ores.iam.api/messaging/identity_provider_door_protocol.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.iam.api/messaging/password_policy_protocol.hpp"
#include "ores.iam.api/messaging/registration_policy_protocol.hpp"
#include "ores.iam.api/messaging/signup_protocol.hpp"
#include "ores.iam.core/domain/token_settings.hpp"
#include "ores.iam.core/messaging/principal.hpp"
#include "ores.iam.core/repository/account_credential_repository.hpp"
#include "ores.iam.core/repository/account_party_repository.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/auth_event_log.hpp"
#include "ores.iam.core/repository/database_info_lookups.hpp"
#include "ores.iam.core/repository/external_identity_repository.hpp"
#include "ores.iam.core/repository/identity_provider_repository.hpp"
#include "ores.iam.core/repository/login_info_repository.hpp"
#include "ores.iam.core/repository/role_repository.hpp"
#include "ores.iam.core/repository/session_repository.hpp"
#include "ores.iam.core/repository/tenant_lookups.hpp"
#include "ores.iam.core/repository/tenant_repository.hpp"
#include "ores.iam.core/service/account_operations_service.hpp"
#include "ores.iam.core/service/account_setup_service.hpp"
#include "ores.iam.core/service/authorization_service.hpp"
#include "ores.iam.core/service/cache/party_cache.hpp"
#include "ores.iam.core/service/nats_signup_request_channel.hpp"
#include "ores.iam.core/service/service_session_service.hpp"
#include "ores.iam.core/service/signup_approval.hpp"
#include "ores.iam.core/service/signup_service.hpp"
#include "ores.logging/boost_severity.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/concurrency/atomic_shared_ptr.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.security/crypto/password_hasher.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.security/validation/password_validator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "ores.utility/version/version.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <boost/asio/ip/address.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <memory>
#include <stdexcept>

namespace ores::iam::messaging {

/*
 * Imported at the namespace's head because the free functions above the handler use
 * both, and the header is read on its own in a unity build: the names must resolve
 * without another header having introduced them first.
 */
using ores::service::messaging::error_reply;
using namespace ores::logging;


namespace {

inline auto& auth_handler_lg() {
    static auto instance = ores::logging::make_logger("ores.iam.messaging.auth_handler");
    return instance;
}

/**
 * @brief Why the account a provider's proof names may not sign in, or nothing.
 *
 * The password path states these rules in the account service, which a
 * provider sign-in never reaches. They are stated here for the same reason
 * there: a provider is neither a second door into a closed tenant, nor a way
 * past a lock, nor a way in for an account no person signs in with.
 *
 * A read that fails refuses: the deployment cannot say whether the account may
 * enter, and holding the door is the safer direction.
 */
inline std::optional<std::pair<ores::utility::serialization::error_code, std::string>>
auth_external_account_refusal(const ores::database::context& ctx,
                              const ores::iam::domain::account& account) {
    using ores::utility::serialization::error_code;
    try {
        const auto system_ctx = ctx.with_tenant(ores::utility::uuid::tenant_id::system(), "");
        const auto tenants =
            repository::read_active_tenant_by_id(system_ctx, account.tenant_id.to_uuid());
        if (tenants.empty() || !repository::admits_sign_in(tenants.front().status))
            return std::make_pair(error_code::tenant_inactive, std::string("Tenant is not active"));
        if (account.account_type != "user")
            return std::make_pair(error_code::invalid_credentials,
                                  std::string("This account does not sign in through a provider"));
        repository::login_info_repository tracks;
        const auto tracking = tracks.read_latest(ctx, boost::uuids::to_string(account.id));
        if (!tracking.empty() && tracking.front().locked)
            return std::make_pair(error_code::account_locked,
                                  std::string("Account is locked due to too many failed attempts"));
        return std::nullopt;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(auth_handler_lg(), error)
            << "The account's admission could not be read: " << e.what();
        return std::make_pair(error_code::tenant_inactive,
                              std::string("This deployment cannot say whether that account may "
                                          "sign in."));
    }
}

/**
 * @brief How refresh treats a session whose account waited for a decision.
 *
 * A waiting session reaches only the person's own state, so renewing it grants
 * nothing and it is renewed for as long as the decision is outstanding. Once
 * the account is authorised it is a session of the ordinary kind, with a party
 * the person must choose, and a refresh cannot choose one: the session ends and
 * the person signs in again. The two are told apart by the account's own state,
 * which is what the decision writes.
 */
enum class awaiting_refresh {
    /// The token is an ordinary session's, and this rule has nothing to say.
    not_awaiting,
    /// The account still waits, so the session is renewed as what it is.
    still_waiting,
    /// The account is no longer waiting, so the session ends here.
    ended
};

inline awaiting_refresh auth_awaiting_refresh(const ores::database::context& ctx,
                                              const ores::security::jwt::jwt_claims& claims) {
    if (!claims.awaiting_authorisation)
        return awaiting_refresh::not_awaiting;
    const auto tenant = ores::utility::uuid::tenant_id::from_string(claims.tenant_id.value_or(""));
    if (!tenant)
        return awaiting_refresh::ended;
    repository::account_repository accounts;
    const auto rows = accounts.read_latest(ctx.with_tenant(*tenant, claims.username.value_or("")),
                                           claims.subject);
    if (rows.empty() || rows.front().account_status != "pending")
        return awaiting_refresh::ended;
    return awaiting_refresh::still_waiting;
}

/**
 * @brief Why refresh refuses a token, or nothing when it may be refreshed.
 *
 * A session inside another tenant lasts one access lifetime and is not
 * renewed. A token that only lets a person choose a party carries its own
 * audience, and refreshing it would hand back a full token before a party was
 * chosen. A service's token names no party either, and is refreshed.
 */
inline std::optional<std::string> auth_refresh_refusal(const security::jwt::jwt_claims& claims) {
    if (claims.acting_from_tenant_id)
        return "A session inside a tenant is not refreshed.";
    if (claims.audience == security::jwt::party_selection_audience)
        return "A token that only chooses a party is not refreshed.";
    return std::nullopt;
}

/**
 * @brief Why refresh refuses a token's tenant, or nothing when it admits people.
 *
 * Sign-in refuses a tenant that is removed or neither active nor still being
 * set up, and refresh refuses the same tenants, so a person signed in before
 * the tenant closed loses access within one access lifetime. The registry is
 * the system tenant's, so the read runs there.
 */
inline std::optional<std::string> auth_tenant_refusal(const ores::database::context& ctx,
                                                      const security::jwt::jwt_claims& claims) {
    const auto tenant = ores::utility::uuid::tenant_id::from_string(claims.tenant_id.value_or(""));
    if (!tenant)
        return "The token names no tenant.";
    const auto system_ctx = ctx.with_tenant(ores::utility::uuid::tenant_id::system(), "");
    const auto tenants = repository::read_active_tenant_by_id(system_ctx, tenant->to_uuid());
    if (tenants.empty())
        return "The tenant is closed.";
    if (!repository::admits_sign_in(tenants.front().status))
        return "The tenant is not active.";
    return std::nullopt;
}

/**
 * @brief The permissions a refreshed token carries, read from the database.
 *
 * They are read again rather than copied, so a role granted or revoked since
 * the last token reaches this one. The account belongs to the token's tenant,
 * so the read runs there.
 */
inline std::vector<std::string>
auth_refreshed_permissions(const ores::database::context& ctx,
                           const security::jwt::jwt_claims& claims) {
    const auto tenant = ores::utility::uuid::tenant_id::from_string(claims.tenant_id.value_or(""));
    if (!tenant)
        throw std::runtime_error("The token names no tenant to read permissions in.");
    const auto account_id = boost::uuids::string_generator()(claims.subject);
    return service::authorization_service(ctx.with_tenant(*tenant, claims.username.value_or("")))
        .get_effective_permissions(account_id);
}

inline std::vector<boost::uuids::uuid>
auth_compute_visible_party_ids(const service::cache::party_cache& cache,
                               const std::string& tenant_id,
                               const boost::uuids::uuid& party_id) {
    return cache.compute_visible_party_ids(tenant_id, party_id);
}

inline std::optional<refdata::domain::party>
auth_lookup_party(const service::cache::party_cache& cache,
                  const std::string& tenant_id,
                  const boost::uuids::uuid& party_id) {
    return cache.lookup(tenant_id, party_id);
}

inline void
auth_ensure_parties_cached(service::cache::party_cache& cache,
                           const std::string& tenant_id,
                           const std::vector<ores::iam::domain::account_party>& account_parties) {
    for (const auto& ap : account_parties) {
        if (!cache.lookup(tenant_id, ap.party_id)) {
            // Cache miss: reload from refdata (handles bootstrap and startup race).
            (void)cache.load(tenant_id);
            break;
        }
    }
}

inline std::string auth_lookup_tenant_name(const ores::database::context& ctx,
                                           const boost::uuids::uuid& tenant_id) {
    try {
        const auto tenants = repository::read_active_tenant_by_id(ctx, tenant_id);
        if (!tenants.empty())
            return tenants.front().name;
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to look up tenant name: " << e.what();
    }
    return {};
}

inline std::optional<ores::iam::domain::tenant>
auth_lookup_tenant_by_hostname(const ores::database::context& ctx, const std::string& hostname) {
    try {
        const auto tenants = repository::read_active_tenant_by_hostname(ctx, hostname);
        if (!tenants.empty())
            return tenants.front();
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), warn)
            << "Failed to look up tenant by hostname: " << e.what();
    }
    return std::nullopt;
}

/**
 * @brief The tenant a sign-in's qualified name names, by address or by code.
 *
 * A person writes the tenant they belong to as =username@tenant=, and the name
 * they know is the one the deployment calls the tenant by: the code its
 * administrator chose. The address is what routes a request to a tenant, and on
 * a deployment that gives each tenant its own address the two are the same, so
 * the address is asked first and the code second. A code names a tenant the
 * deployment holds and no other, and the account is then looked up inside it, so
 * neither form reaches past the tenant it names.
 */
inline std::optional<ores::iam::domain::tenant>
auth_lookup_tenant_by_name_or_host(const ores::database::context& ctx, const std::string& name) {
    if (name.empty())
        return std::nullopt;
    if (auto tenant = auth_lookup_tenant_by_hostname(ctx, name))
        return tenant;
    try {
        repository::tenant_repository tenants;
        const auto found = tenants.read_latest_by_code(ctx, name);
        for (const auto& tenant : found)
            if (tenant.status == "active")
                return tenant;
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to look up tenant by code: " << e.what();
    }
    return std::nullopt;
}

inline bool auth_is_tenant_bootstrap_mode(const ores::database::context& ctx,
                                          const std::string& tenant_id_str) {
    try {
        auto tid_result = ores::utility::uuid::tenant_id::from_string(tenant_id_str);
        if (!tid_result)
            return false;
        auto tenant_ctx = ctx.with_tenant(*tid_result, "");
        variability::service::system_settings_service sfs(tenant_ctx, tenant_id_str);
        sfs.refresh();
        return sfs.is_bootstrap_mode_enabled();
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), warn)
            << "Failed to check tenant bootstrap mode: " << e.what();
    }
    return false;
}

/**
 * @brief Whether the tenant's own row still states that it is being set up.
 *
 * The status is the lifecycle fact the tenant's completing step flips, and it
 * is a fact about the tenant row, so every party of the tenant reads it the
 * same way. The setting beside it, @c system.bootstrap_mode, is cleared by the
 * same step as a warning rather than a condition, so a tenant that is already
 * active can still report the setting as set. A read that fails answers false:
 * the deployment cannot prove the tenant is still being set up, and holding a
 * signed-in person on a rail is the worse direction.
 */
inline bool auth_is_tenant_bootstrapping(const ores::database::context& ctx,
                                         const boost::uuids::uuid& tenant_id) {
    try {
        const auto tenants = repository::read_active_tenant_by_id(ctx, tenant_id);
        if (!tenants.empty())
            return tenants.front().status == "bootstrapping";
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to read tenant status: " << e.what();
    }
    return false;
}

// Reads onboarding.party directly from the DB (never the party cache), so
// it is immune to cache staleness after a heavy import — unlike the
// party.status check it replaces, which conflated the party's own domain
// status with whether its provisioner wizard has run.
inline bool auth_is_party_onboarding_complete(const ores::database::context& ctx,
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
        ORES_LOG_SEV(auth_handler_lg(), warn)
            << "Failed to check party onboarding completion: " << e.what();
    }
    return false;
}

/**
 * @brief The party a sign-in must open on while the tenant is being set up.
 *
 * The setup writes tenant-wide settings, which are scoped to the tenant's
 * system party, so a session in any other party cannot write them. A tenant
 * being set up therefore signs its administrator in to that party and offers
 * no choice; offering one would offer a way to fail. Nothing when the sign-in
 * is ordinary, or when the account holds no system party: the choice is then
 * the person's, as it is once the setup has finished.
 */
inline std::optional<boost::uuids::uuid>
auth_bootstrap_party_id(bool in_tenant_bootstrap,
                        const std::vector<party_summary>& available_parties) {
    if (!in_tenant_bootstrap)
        return std::nullopt;
    for (const auto& party : available_parties) {
        if (party.party_category == "System")
            return boost::uuids::string_generator()(party.id);
    }
    return std::nullopt;
}

/**
 * @brief The deployment's answer to a registration, given its two flags.
 *
 * Nothing when the door is open, and the code and the sentence when it is shut.
 * Split from the read so the decision can be tested without a database, and so
 * the handler asks in one place.
 *
 * A deployment that approves accounts by hand still opens the door: the person
 * registers, the account waits, and the approval the destination raises decides
 * it. The flag travel with the answer rather than refusing it, because the
 * screen says what will happen to the account and the waiting state is the
 * feature, not a reason to send somebody away.
 */
inline std::optional<std::pair<std::string, std::string>>
auth_registration_refusal(bool signups_enabled, bool authorization_required) {
    (void)authorization_required;
    if (!signups_enabled) {
        return std::make_pair(std::string("signup_disabled"),
                              std::string("This deployment does not accept new accounts. Ask an "
                                          "administrator."));
    }
    return std::nullopt;
}

/**
 * @brief Reads the deployment's registration flags and answers with the decision.
 *
 * The switch is the deployment's answer rather than a tenant's, so it is read at
 * system scope. A read that fails closes the door: a deployment that cannot say
 * whether it accepts registrations does not accept them.
 */
inline std::optional<std::pair<std::string, std::string>>
auth_registration_refusal(const ores::database::context& ctx) {
    try {
        variability::service::system_settings_service flags(
            ctx, database::service::tenant_context::system_tenant_id);
        flags.refresh();
        return auth_registration_refusal(flags.is_user_signups_enabled(),
                                         flags.is_signup_requires_authorization_enabled());
    } catch (const std::exception& e) {
        using namespace ores::logging;
        ORES_LOG_SEV(auth_handler_lg(), error)
            << "Failed to read the registration flags, closing the door: " << e.what();
        return std::make_pair(
            std::string("signup_disabled"),
            std::string("The deployment could not say whether it accepts registrations, so it "
                        "does not."));
    }
}

/**
 * @brief The destination's answer, given what the deployment has nominated.
 *
 * Nothing when a registration has somewhere to land and something to hold,
 * and the code and the sentence when it does not. Split from the reads so the
 * decision can be tested without a database.
 */
inline std::optional<std::pair<std::string, std::string>>
auth_registration_destination_refusal(bool has_tenant, bool has_role) {
    if (!has_tenant) {
        return std::make_pair(
            std::string("no_registration_destination"),
            std::string("This deployment has not said where registrations land. Ask an "
                        "administrator."));
    }
    if (!has_role) {
        return std::make_pair(
            std::string("no_default_role"),
            std::string("This deployment has not nominated a role for new accounts. Ask an "
                        "administrator."));
    }
    return std::nullopt;
}

/**
 * @brief The tenant a registration lands in, given the address it arrived at.
 *
 * The address names a tenant, which is the multi-tenant case and needs no
 * configuration at all, and that tenant receives its own people. The platform
 * tenant is the exception: it owns the installation's registers and its service
 * accounts, nobody works in it, and its address is the deployment's own. So an
 * address that names it means "this deployment", and the tenant flagged
 * =is_registration_default= receives the person — which is the only way a
 * deployment that serves one address can admit anybody at all.
 *
 * When neither names a tenant there is no destination, and the caller refuses
 * rather than placing the registration in the platform tenant by omission.
 */
inline std::optional<domain::tenant> auth_registration_tenant(const ores::database::context& ctx,
                                                              const std::string& hostname) {
    static const std::string platform(database::service::tenant_context::system_tenant_id);
    if (!hostname.empty()) {
        if (auto t = auth_lookup_tenant_by_hostname(ctx, hostname);
            t && boost::uuids::to_string(t->id) != platform)
            return t;
    }
    const auto defaults = repository::read_registration_default_tenant(ctx);
    if (!defaults.empty())
        return defaults.front();
    return std::nullopt;
}

/**
 * @brief The context of the tenant a registration lands in, or nothing.
 */
inline std::optional<ores::database::context>
auth_registration_context(const ores::database::context& ctx, const std::string& hostname) {
    const auto tenant = auth_registration_tenant(ctx, hostname);
    if (!tenant)
        return std::nullopt;
    auto tid = ores::utility::uuid::tenant_id::from_uuid(tenant->id);
    if (!tid)
        return std::nullopt;
    return ctx.with_tenant(*tid, "");
}

/**
 * @brief The party and role a new account receives in the resolved tenant.
 *
 * The two flags are read in the tenant's own scope, because that is where the
 * flagged rows live and what row-level security admits. A tenant that
 * nominates no party still admits a registration; one that nominates no role
 * does not, because an account that holds nothing is not an account somebody
 * can use.
 */
inline service::signup_destination
auth_registration_destination(const ores::database::context& tenant_ctx) {
    service::signup_destination destination;
    refdata::repository::party_repository party_repo;
    if (auto p = party_repo.read_registration_default(tenant_ctx))
        destination.party_id = p->id;
    repository::role_repository role_repo;
    if (auto r = role_repo.read_registration_default(tenant_ctx))
        destination.role_id = r->id;
    return destination;
}

/**
 * @brief Why a waiting sign-up asks: the door it came through and the address
 * it gave.
 *
 * A decider reads the reason before anything else, so it names the provider
 * the person used and the address ORE recorded for them, which is what tells
 * two waiting people apart.
 */
inline std::string signup_approval_reason(const domain::identity_provider& provider,
                                          const std::string& email) {
    const auto& door = provider.display_name.empty() ? provider.issuer : provider.display_name;
    std::string reason = "A first sign-in through " + door;
    if (door != provider.issuer)
        reason += " (" + provider.issuer + ")";
    reason += " for " + (email.empty() ? std::string("an address the provider stated") : email) +
              " asks to join.";
    return reason;
}

} // namespace

using ores::service::messaging::reply;
using ores::service::messaging::decode;
using ores::service::messaging::log_handler_entry;
using namespace ores::logging;

class auth_handler {
public:
    auth_handler(ores::nats::service::client& nats,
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
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Failed to load token settings, using defaults: " << e.what();
        }
    }

    void signup(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<signup_request>(msg);
        if (!req) {
            /*
             * A request that cannot be read is answered rather than dropped: a
             * caller that gets no reply waits until it times out, and a subject
             * that never answers is indistinguishable from a service that is
             * down.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        /*
         * The deployment's gate, read before anything is created. A deployment
         * that has turned self-registration off refuses here, over NATS and over
         * the HTTP gateway alike, and the refusal carries the code a screen
         * branches on.
         */
        if (const auto refusal = auth_registration_refusal(ctx_)) {
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Signup refused for " << req->principal << ": " << refusal->first;
            record_auth_event(ctx_, "signup_failure", [&](auto& ev_repo) {
                ev_repo.record_signup_failure(
                    std::chrono::system_clock::now(), "", req->principal, refusal->second);
            });
            reply(nats_,
                  msg,
                  signup_response{
                      .success = false, .message = refusal->second, .error_code = refusal->first});
            return;
        }

        /*
         * Where the registration lands, resolved before anything is created.
         * The address names the tenant, and the tenant flagged
         * is_registration_default answers when it names none. A deployment
         * that resolved neither refuses, rather than landing the account in
         * the system tenant by omission.
         */
        const auto tenant_ctx = auth_registration_context(ctx_, req->hostname);
        if (!tenant_ctx) {
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Signup refused for " << req->principal << ": no_registration_destination";
            record_auth_event(ctx_, "signup_failure", [&](auto& ev_repo) {
                ev_repo.record_signup_failure(
                    std::chrono::system_clock::now(),
                    "",
                    req->principal,
                    "The address names no tenant and the deployment nominates no default.");
            });
            reply(nats_,
                  msg,
                  signup_response{.success = false,
                                  .message = "This deployment has not said where registrations "
                                             "land. Ask an administrator.",
                                  .error_code = "no_registration_destination"});
            return;
        }

        const auto destination = auth_registration_destination(*tenant_ctx);

        try {
            /*
             * The registration is the self-registration service's, not the
             * administrator path's. That service checks the username and the
             * email for uniqueness and the password against the policy, and
             * answers with a code for each refusal; the administrator path
             * checks none of them. It re-reads the flags the gate above already
             * read, which is deliberate: it must refuse for every caller and not
             * only for this one.
             */
            auto flags = std::make_shared<variability::service::system_settings_service>(
                ctx_, database::service::tenant_context::system_tenant_id);
            auto auth_svc = std::make_shared<service::authorization_service>(*tenant_ctx);
            service::signup_service signup_svc(*tenant_ctx, flags, auth_svc);
            const auto result =
                signup_svc.register_user(req->principal, req->email, req->password, destination);

            if (!result.success) {
                const auto code = ores::utility::serialization::to_string(result.error_code);
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Signup refused for " << req->principal << ": " << code;
                record_auth_event(*tenant_ctx, "signup_failure", [&](auto& ev_repo) {
                    ev_repo.record_signup_failure(std::chrono::system_clock::now(),
                                                  tenant_ctx->tenant_id().to_string(),
                                                  req->principal,
                                                  result.error_message);
                });
                reply(nats_,
                      msg,
                      signup_response{
                          .success = false, .message = result.error_message, .error_code = code});
                return;
            }

            ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
            record_auth_event(*tenant_ctx, "signup_success", [&](auto& ev_repo) {
                ev_repo.record_signup_success(std::chrono::system_clock::now(),
                                              tenant_ctx->tenant_id().to_string(),
                                              boost::uuids::to_string(result.account_id),
                                              result.username);
            });
            reply(nats_,
                  msg,
                  signup_response{
                      .success = true,
                      .account_id = boost::uuids::to_string(result.account_id),
                      .account_status = result.account_status,
                      .party_id = result.party_id ? boost::uuids::to_string(*result.party_id) : "",
                      .role_id = result.role_id ? boost::uuids::to_string(*result.role_id) : ""});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            record_auth_event(*tenant_ctx, "signup_failure", [&](auto& ev_repo) {
                ev_repo.record_signup_failure(std::chrono::system_clock::now(),
                                              tenant_ctx->tenant_id().to_string(),
                                              req->principal,
                                              e.what());
            });
            reply(nats_,
                  msg,
                  signup_response{
                      .success = false, .message = e.what(), .error_code = "invalid_request"});
        }
    }

    /**
     * @brief Serves iam.v1.ops.registration_policy.
     *
     * The one question the door asks before it offers a form. It answers the
     * deployment's switch, whether a registration also waits on an approval,
     * the tenant a registration lands in, the party and role a new account
     * receives, and whether the result is usable at once. A refusal states why
     * as a code, because each reason names a different thing for an
     * administrator to fix.
     */
    void registration_policy(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);

        registration_policy_response resp;
        std::string hostname;
        if (!msg.data.empty()) {
            if (auto req = decode<registration_policy_request>(msg))
                hostname = req->hostname;
        }

        try {
            variability::service::system_settings_service flags(
                ctx_, database::service::tenant_context::system_tenant_id);
            flags.refresh();
            resp.signups_enabled = flags.is_user_signups_enabled();
            resp.authorization_required = flags.is_signup_requires_authorization_enabled();
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error)
                << "Failed to read the registration flags, closing the door: " << e.what();
            resp.message = "The deployment could not say whether it accepts registrations, so it "
                           "does not.";
            resp.error_code = "signup_disabled";
            reply(nats_, msg, resp);
            return;
        }

        if (const auto refusal =
                auth_registration_refusal(resp.signups_enabled, resp.authorization_required)) {
            resp.message = refusal->second;
            resp.error_code = refusal->first;
            reply(nats_, msg, resp);
            return;
        }

        const auto tenant = auth_registration_tenant(ctx_, hostname);
        if (!tenant) {
            const auto refusal = auth_registration_destination_refusal(false, false);
            resp.message = refusal->second;
            resp.error_code = refusal->first;
            reply(nats_, msg, resp);
            return;
        }
        resp.tenant_id = boost::uuids::to_string(tenant->id);
        resp.tenant_name = tenant->name;

        auto tid = ores::utility::uuid::tenant_id::from_uuid(tenant->id);
        if (!tid) {
            resp.message = "The tenant this address names could not be read.";
            resp.error_code = "no_registration_destination";
            reply(nats_, msg, resp);
            return;
        }
        const auto tenant_ctx = ctx_.with_tenant(*tid, "");

        refdata::repository::party_repository party_repo;
        if (auto p = party_repo.read_registration_default(tenant_ctx)) {
            resp.party_id = boost::uuids::to_string(p->id);
            resp.party_name = p->full_name;
        }
        repository::role_repository role_repo;
        if (auto r = role_repo.read_registration_default(tenant_ctx)) {
            resp.role_id = boost::uuids::to_string(r->id);
            resp.role_name = r->name;
        }

        /*
         * A tenant that nominates no role cannot admit a registration: the
         * account would hold nothing. A tenant that nominates no party still
         * can, and the account it creates waits in the pending state.
         */
        if (const auto refusal =
                auth_registration_destination_refusal(true, !resp.role_id.empty())) {
            resp.message = refusal->second;
            resp.error_code = refusal->first;
            reply(nats_, msg, resp);
            return;
        }

        resp.usable_now = !resp.party_id.empty();
        resp.success = true;
        ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves iam.v1.ops.identity_providers_by_host.
     *
     * The other question the door asks before it offers a form: which
     * providers this address may sign a person in with. It answers without a
     * session, and it answers the providers and nothing else, because the
     * person reading it is the person who has not signed in.
     *
     * A tenant that enables none answers an empty list, which is a deployment
     * with a password alone. An address that names no tenant is a refusal:
     * the browser is somewhere this deployment does not serve.
     */
    void identity_providers_by_host(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);

        identity_providers_by_host_response resp;
        std::string hostname;
        if (!msg.data.empty()) {
            if (auto req = decode<identity_providers_by_host_request>(msg))
                hostname = req->hostname;
        }

        try {
            const auto tenant = auth_lookup_tenant_by_hostname(ctx_, hostname);
            if (!tenant) {
                resp.message = "This address does not name a tenant of this deployment.";
                resp.error_code = "no_tenant";
                reply(nats_, msg, resp);
                return;
            }

            const auto doors_of = [this](const boost::uuids::uuid& tenant_id) {
                std::vector<domain::identity_provider> rows;
                const auto tid = ores::utility::uuid::tenant_id::from_uuid(tenant_id);
                if (!tid)
                    return rows;
                repository::identity_provider_repository providers;
                rows = providers.read_latest(ctx_.with_tenant(*tid, ""));
                return rows;
            };

            /*
             * The door belongs to the tenant that receives the person, because a
             * door that leads to another tenant's destination lies about where
             * the person will end up. At a deployment address that names the
             * platform tenant, that tenant is the one flagged for registrations.
             * A tenant that states no door of its own keeps the address's, which
             * is what an installation provisioned before this rule relies on.
             */
            auto door = *tenant;
            auto rows = doors_of(door.id);
            if (const auto receiving = auth_registration_tenant(ctx_, hostname);
                receiving && receiving->id != tenant->id) {
                if (auto held = doors_of(receiving->id); !held.empty()) {
                    door = *receiving;
                    rows = std::move(held);
                }
            }

            for (auto& provider : rows)
                if (provider.is_enabled)
                    resp.providers.push_back(std::move(provider));

            resp.success = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error)
                << "Failed to read the providers an address offers: " << e.what();
            resp.message = "The deployment could not read the sign-in providers it offers.";
            resp.error_code = "providers_unreadable";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves iam.v1.ops.verify_my_password.
     *
     * The one proof a person holds that a stolen session does not: the acts
     * that widen their account ask for the password they type. Nothing is kept
     * after the answer, and the answer says only whether it was right.
     */
    void verify_my_password(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<verify_my_password_request>(msg);
        if (!req) {
            /*
             * A request that cannot be read is answered rather than dropped: a
             * caller that gets no reply waits until it times out, and a subject
             * that never answers is indistinguishable from a service that is
             * down.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        auto scope = caller_scope(msg);
        if (!scope)
            return;
        const auto& [account_id, ctx] = *scope;

        verify_my_password_response resp;
        try {
            /*
             * The check is the sign-in's own, so a run of wrong answers locks
             * the account exactly as a run of wrong sign-ins does: a session
             * that was stolen must not be a way to guess the password beside a
             * sign-in that counts the guesses.
             */
            service::account_operations_service accounts(ctx);
            switch (accounts.prove_password(account_id, req->password)) {
                case service::account_operations_service::password_proof::holds:
                    resp.success = true;
                    ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
                    break;
                case service::account_operations_service::password_proof::locked:
                    resp.message = "Wrong answers have locked this account, so its password is not "
                                   "checked. Ask an administrator to unlock it.";
                    resp.error_code = "account_locked";
                    break;
                case service::account_operations_service::password_proof::refused:
                    resp.message = "That password is not the one this account signs in with.";
                    resp.error_code = "password_refused";
                    break;
            }
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.message = "The password could not be checked.";
            resp.error_code = "internal_error";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves iam.v1.ops.link_external_account.
     *
     * The account is the caller's, named by the token; the provider account is
     * the pair the gateway validated. A pair already attached to this account
     * is answered as such, and a pair attached to another account is refused:
     * a link is never moved by following an address.
     */
    void link_external_account(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<link_external_account_request>(msg);
        if (!req) {
            /*
             * A request that cannot be read is answered rather than dropped: a
             * caller that gets no reply waits until it times out, and a subject
             * that never answers is indistinguishable from a service that is
             * down.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        auto scope = caller_scope(msg);
        if (!scope)
            return;
        const auto& [account_id, ctx] = *scope;

        link_external_account_response resp;
        try {
            repository::identity_provider_repository providers;
            const auto configured = providers.read_latest(ctx);
            const auto provider =
                std::find_if(configured.begin(), configured.end(), [&](const auto& row) {
                    return row.is_enabled && row.issuer == req->issuer;
                });
            if (provider == configured.end()) {
                resp.message = "This deployment does not offer that way of signing in.";
                resp.error_code = "provider_not_offered";
                reply(nats_, msg, resp);
                return;
            }
            if (!req->email_verified) {
                resp.message = "The provider has not verified the address of that account.";
                resp.error_code = "address_unverified";
                reply(nats_, msg, resp);
                return;
            }

            repository::external_identity_repository links;
            for (const auto& link : links.read_latest(ctx)) {
                if (link.issuer != req->issuer || link.subject != req->subject)
                    continue;
                if (link.account_id == account_id) {
                    resp.message = "This account is already linked to that provider account.";
                    resp.error_code = "already_linked";
                } else {
                    resp.message = "That provider account is linked to another account.";
                    resp.error_code = "another_account";
                }
                reply(nats_, msg, resp);
                return;
            }

            const auto actor = ctx.actor();
            domain::external_identity link;
            boost::uuids::random_generator generate;
            link.id = generate();
            link.tenant_id = ctx.tenant_id();
            link.issuer = req->issuer;
            link.subject = req->subject;
            link.account_id = account_id;
            link.identity_provider_id = provider->id;
            link.email = req->email;
            link.email_verified = req->email_verified;
            link.linked_at = std::chrono::system_clock::now();
            link.modified_by = actor;
            link.performed_by = actor;
            // A link is not a joiner: the person joined the tenant by some
            // other means, and this act attaches a way in they already have.
            link.change_reason_code = "common.other";
            link.change_commentary = "Link the provider account its owner proved.";
            links.write(ctx, link);

            resp.success = true;
            resp.link_id = boost::uuids::to_string(link.id);
            ORES_LOG_SEV(auth_handler_lg(), info)
                << "Linked " << req->issuer << " to an account at " << actor;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.message = "The link could not be made.";
            resp.error_code = "internal_error";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves iam.v1.ops.list_external_links.
     *
     * The caller's own links and never another person's: the account comes from
     * the token, so the read needs no permission and no request states a
     * subject.
     */
    void list_external_links(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto scope = caller_scope(msg);
        if (!scope)
            return;
        const auto& [account_id, ctx] = *scope;

        list_external_links_response resp;
        try {
            repository::identity_provider_repository providers;
            const auto configured = providers.read_latest(ctx);
            const auto code_of = [&](const boost::uuids::uuid& id) {
                const auto found = std::find_if(configured.begin(),
                                                configured.end(),
                                                [&](const auto& row) { return row.id == id; });
                return found == configured.end() ? std::string{} : found->code;
            };

            repository::external_identity_repository links;
            for (const auto& link : links.read_latest(ctx)) {
                if (link.account_id != account_id)
                    continue;
                // A link last used at the epoch has never been used, so the
                // answer states no time rather than one from 1970.
                const auto unused = link.last_used_at == std::chrono::system_clock::time_point{};
                resp.links.push_back(external_link{
                    .id = boost::uuids::to_string(link.id),
                    .provider_code = code_of(link.identity_provider_id),
                    .issuer = link.issuer,
                    .email = link.email,
                    .linked_at = ores::platform::time::datetime::to_iso8601_utc(link.linked_at),
                    .last_used_at = unused ? std::string{} :
                                             ores::platform::time::datetime::to_iso8601_utc(
                                                 link.last_used_at)});
            }
            resp.success = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.message = "The links could not be read.";
            resp.error_code = "internal_error";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief Serves iam.v1.ops.unlink_external_account.
     *
     * A removal that would leave the account with no password and no other
     * link is refused: an account nobody can reach is not a removal, it is a
     * lockout with no key.
     */
    void unlink_external_account(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<unlink_external_account_request>(msg);
        if (!req) {
            /*
             * A request that cannot be read is answered rather than dropped: a
             * caller that gets no reply waits until it times out, and a subject
             * that never answers is indistinguishable from a service that is
             * down.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        auto scope = caller_scope(msg);
        if (!scope)
            return;
        const auto& [account_id, ctx] = *scope;

        unlink_external_account_response resp;
        try {
            /*
             * The count of what is left and the removal are one decision. Two
             * removals of one account's last two links would each read the
             * other's row as still there, and both would proceed: the account
             * would be left with no password and no link. One transaction makes
             * the second read see what the first wrote.
             */
            ores::database::repository::unit_of_work work(ctx);
            const auto& tx = work.ctx();
            repository::external_identity_repository links;
            const auto rows = links.read_latest(tx, req->link_id);
            const auto held = std::find_if(rows.begin(), rows.end(), [&](const auto& row) {
                return row.account_id == account_id;
            });
            if (held == rows.end()) {
                resp.message = "This account holds no such link.";
                resp.error_code = "not_found";
                reply(nats_, msg, resp);
                return;
            }

            const auto own = links.read_latest(tx);
            const auto held_by_account =
                std::count_if(own.begin(), own.end(), [&](const auto& row) {
                    return row.account_id == account_id;
                });
            repository::account_credential_repository credentials;
            const auto passwords = credentials.read_latest_by_account_id(
                tx, boost::uuids::to_string(account_id), 0, 1);
            const auto holds_password =
                !passwords.empty() && !passwords.front().password_hash.empty();
            if (!holds_password && held_by_account <= 1) {
                resp.message = "This is the only way into this account, so it stays.";
                resp.error_code = "last_way_in";
                reply(nats_, msg, resp);
                return;
            }

            links.remove(tx, req->link_id);
            work.commit();
            resp.success = true;
            ORES_LOG_SEV(auth_handler_lg(), info) << "Removed a link for " << ctx.actor();
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.message = "The link could not be removed.";
            resp.error_code = "internal_error";
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief The provider this tenant enables for an issuer, or a refusal.
     *
     * A proof for an issuer the tenant does not offer is refused before any
     * account is looked at: the deployment answers which doors it has, and a
     * door it does not have is not a person it does not know.
     */
    domain::identity_provider enabled_provider(const ores::database::context& login_ctx,
                                               const std::string& issuer) {
        repository::identity_provider_repository providers;
        const auto configured = providers.read_latest(login_ctx);
        const auto offered =
            std::find_if(configured.begin(), configured.end(), [&](const auto& provider) {
                return provider.is_enabled && provider.issuer == issuer;
            });
        if (offered == configured.end())
            throw service::login_error(
                ores::utility::serialization::error_code::invalid_request,
                "No provider this deployment enables signs in with that issuer.");
        return *offered;
    }

    /**
     * @brief The account a provider's proof names, or nothing when ORE has never
     * seen the pair.
     *
     * The links are read for the tenant and matched here, because the natural
     * key's own read is not generated: a tenant's links are bounded by the
     * people it has admitted, and a read that walks them is affordable while a
     * repository query for the pair is not yet written.
     */
    std::optional<domain::account>
    external_identity_account(const ores::database::context& login_ctx,
                              const std::string& issuer,
                              const std::string& subject) {
        repository::external_identity_repository links;
        for (const auto& link : links.read_latest(login_ctx)) {
            if (link.issuer != issuer || link.subject != subject)
                continue;
            repository::account_repository accounts;
            const auto rows =
                accounts.read_latest(login_ctx, boost::uuids::to_string(link.account_id));
            if (!rows.empty())
                return rows.front();
        }
        return std::nullopt;
    }

    /**
     * @brief The deployment's own name, which is the author of an act whose
     * person has no account yet.
     *
     * The account row records who made it, and the store refuses a name that is
     * no account and no service. A person registering for the first time has no
     * account to be named by, so the act is the service's: the deployment's own
     * database account, which the store knows.
     *
     * The name is the context's own and nothing else. A context that names no
     * service account is a deployment that lost its identity on the way here,
     * and the registration is then refused rather than recorded against
     * whichever actor the request carried: an author that is merely plausible is
     * worse than none.
     */
    std::string service_actor() const {
        return ctx_.service_account();
    }

    /**
     * @brief Registers the account a first sign-in through a provider names, or
     * refuses with the policy's own answer.
     *
     * The deployment's policy is the one the form asks at, asked in the same
     * order: whether the door is open, where the account lands, and what it may
     * hold. The account, its login tracking, the tenant's role, its party and
     * the link are written through one unit of work, so a failure between them
     * leaves neither the account nor the link.
     *
     * @throws service::login_error with the policy's code and sentence when it
     * refuses.
     */
    domain::account register_external_account(const ores::database::context& login_ctx,
                                              const domain::identity_provider& provider,
                                              const std::string& subject,
                                              const std::string& email,
                                              const std::string& full_name) {
        const auto destination = auth_registration_destination(login_ctx);
        auto flags = std::make_shared<variability::service::system_settings_service>(
            ctx_, database::service::tenant_context::system_tenant_id);
        bool signups_enabled = false;
        bool waits_for_approval = false;
        try {
            flags->refresh();
            signups_enabled = flags->is_user_signups_enabled();
            /*
             * An account waits only when the deployment asks for an
             * authorization and the installation enforces approvals. A
             * deployment that approves its own registrations finishes the
             * account at the door and raises nothing, so the two answers are
             * asked together and before the transaction opens.
             */
            waits_for_approval = signup_needs_a_decision(login_ctx, *flags);
        } catch (const std::exception& e) {
            /*
             * A deployment that cannot say whether it accepts registrations does
             * not accept them, and one that cannot say whether it approves them
             * by hand does approve them: a session it did not mean to grant is
             * worse than an account that waits.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "The registration flags could not be read, so the door is shut: " << e.what();
            signups_enabled = false;
            waits_for_approval = true;
        }

        service::signup_result result;
        try {
            ores::database::repository::unit_of_work work(login_ctx);
            const auto& tx = work.ctx();
            auto auth_svc = std::make_shared<service::authorization_service>(tx);
            service::signup_service registration(tx, flags, auth_svc);
            result = registration.register_external_user(provider.issuer,
                                                         subject,
                                                         provider.id,
                                                         email,
                                                         destination,
                                                         // The act is the deployment's on
                                                         // the person's behalf: the sign-in
                                                         // has no account yet.
                                                         service_actor(),
                                                         signups_enabled,
                                                         waits_for_approval,
                                                         full_name);
            if (result.success)
                work.commit();
        } catch (const service::login_error&) {
            throw;
        } catch (const std::exception& e) {
            /*
             * Two callbacks for one person can both find no link and both write,
             * and the pair's own unique index refuses the second. Only that one
             * refusal is a race: any other failure is the person's sign-in
             * failing, and the store's own words are kept rather than read as
             * another callback having won.
             */
            const auto* refused =
                dynamic_cast<const ores::database::repository::repository_exception*>(&e);
            if (refused == nullptr || refused->sqlstate() != "23505") {
                ORES_LOG_SEV(auth_handler_lg(), error) << "The registration failed: " << e.what();
                throw;
            }
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Another callback registered the pair first: " << e.what();
            std::optional<domain::account> raced;
            try {
                raced = external_identity_account(login_ctx, provider.issuer, subject);
            } catch (const std::exception& again) {
                ORES_LOG_SEV(auth_handler_lg(), error)
                    << "The pair could not be read after the refusal (" << e.what()
                    << "): " << again.what();
            }
            if (raced) {
                ensure_signup_approval(login_ctx, *raced, provider, email);
                return *raced;
            }
            throw;
        }
        if (!result.success)
            throw service::login_error(result.error_code, result.error_message);

        ORES_LOG_SEV(auth_handler_lg(), info)
            << "Registered an account for a first sign-in through " << provider.issuer << " in "
            << result.account_status;
        /*
         * The account is committed, so a request never names one that does not
         * exist. The request is asked for over NATS and the detail row follows,
         * which is two transactions and not one: a detail row that cannot be
         * written withdraws the request rather than leave it naming nothing.
         */
        if (waits_for_approval) {
            try {
                service::nats_signup_request_channel channel(nats_);
                service::signup_approval approval(channel, ctx_, signer_);
                approval.raise(
                    login_ctx, result.account_id, signup_approval_reason(provider, email));
            } catch (const std::exception& e) {
                /*
                 * The account waits either way, so the sign-in still answers
                 * with the state it reached. The retry a person makes raises
                 * the request it could not raise now.
                 */
                ORES_LOG_SEV(auth_handler_lg(), error) << "The approval for the waiting account "
                                                       << boost::uuids::to_string(result.account_id)
                                                       << " was not raised: " << e.what();
            }
        }
        repository::account_repository accounts;
        const auto rows =
            accounts.read_latest(login_ctx, boost::uuids::to_string(result.account_id));
        if (rows.empty())
            throw service::login_error(ores::utility::serialization::error_code::database_error,
                                       "The account that registered could not be read back.");
        return rows.front();
    }

    /**
     * @brief The tenant a provider's proof is read in, when the address names
     * the platform tenant and that tenant holds no link for the pair.
     *
     * The platform tenant's address is the deployment's own, and the door a
     * browser is shown there is the receiving tenant's. A pair the platform
     * tenant has linked signs its account in where it is; any other pair
     * belongs to the tenant flagged for registrations, which is where its link
     * is looked for and where a first sign-in registers. Nothing is answered
     * for an address that names a tenant of its own.
     *
     * @throws service::login_error when the deployment flags no tenant, because
     * a person is never placed in the platform tenant by omission.
     */
    std::optional<ores::database::context>
    receiving_context_of_unlinked_pair(const ores::database::context& login_ctx,
                                       const std::string& hostname,
                                       const std::string& issuer,
                                       const std::string& subject) {
        if (!login_ctx.tenant_id().is_system())
            return std::nullopt;
        if (external_identity_account(login_ctx, issuer, subject))
            return std::nullopt;
        auto receiving = auth_registration_context(ctx_, hostname);
        if (!receiving) {
            const auto refusal = auth_registration_destination_refusal(false, false);
            throw service::login_error(ores::utility::serialization::error_code::invalid_request,
                                       refusal->second);
        }
        return receiving;
    }

    /**
     * @brief Whether a registration must be decided by a person.
     *
     * Two answers together: the deployment asks for an authorization, and the
     * installation enforces approvals. A deployment that approves its own
     * registrations finishes the account at the door, so nothing is raised for
     * it. The caller reads the flags, because the door needs them too, and the
     * mode is asked of the inbox, which owns it.
     */
    bool signup_needs_a_decision(const ores::database::context& tenant_ctx,
                                 variability::service::system_settings_service& flags) {
        if (!flags.is_signup_requires_authorization_enabled())
            return false;
        service::nats_signup_request_channel channel(nats_);
        service::signup_approval approval(channel, ctx_, signer_);
        return approval.approvals_enforced(tenant_ctx);
    }

    /**
     * @brief Asks for the approval a waiting account needs, when none was asked.
     *
     * A sign-in that retries after a raise failed finds the account still
     * waiting, and a waiting account nobody asked about cannot be decided. The
     * ask names an account that has no request, so a retry raises nothing new.
     */
    void ensure_signup_approval(const ores::database::context& login_ctx,
                                const domain::account& account,
                                const domain::identity_provider& provider,
                                const std::string& email) {
        if (account.account_status != "pending")
            return;
        try {
            auto flags = std::make_shared<variability::service::system_settings_service>(
                ctx_, database::service::tenant_context::system_tenant_id);
            flags->refresh();
            if (!signup_needs_a_decision(login_ctx, *flags))
                return;
            service::nats_signup_request_channel channel(nats_);
            service::signup_approval approval(channel, ctx_, signer_);
            approval.raise(login_ctx, account.id, signup_approval_reason(provider, email));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "The waiting account " << boost::uuids::to_string(account.id)
                << " was not asked about: " << e.what();
        }
    }

    void login(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<login_request>(msg);
        if (!req) {
            /*
             * A request that cannot be read is answered rather than dropped: a
             * caller that gets no reply waits until it times out, and a subject
             * that never answers is indistinguishable from a service that is
             * down.
             */
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        /*
         * The database row rides with the build every reply states, so it is
         * read once here and placed on every reply path below, refusals
         * included. The login answer is the row's second reader: each
         * service's startup check is the first.
         */
        const auto db_info = repository::read_database_info(ctx_);
        /*
         * The hostname routes the request to a tenant; the username is what
         * the account row is stored under. Both are resolved before the
         * service call rather than inside the block below, so a refusal can
         * be recorded against the tenant the person was reaching for and
         * under the username they typed -- not against the handler's own
         * system tenant, and not under the hostname-qualified principal they
         * signed in with.
         */
        const auto principal = split_principal(req->principal);
        const auto& username = principal.username;
        ores::database::context login_ctx = ctx_;
        if (principal.has_hostname) {
            if (auto t = auth_lookup_tenant_by_name_or_host(ctx_, principal.hostname)) {
                auto tid_result = ores::utility::uuid::tenant_id::from_uuid(t->id);
                if (tid_result)
                    login_ctx = ctx_.with_tenant(*tid_result, "");
            }
        } else {
            /*
             * A bare name is the platform tenant's first, which is where the
             * administrator the installation creates lives. A deployment that
             * receives its people at the tenant flagged for registrations has
             * them there and not in the platform tenant, so a name the platform
             * tenant does not hold is looked for in that tenant -- the same
             * exception the registration itself makes, stated here so a person
             * who types the name they know is not refused for it.
             */
            repository::account_repository accounts;
            if (accounts.read_latest_by_username(ctx_, principal.username).empty()) {
                const auto defaults = repository::read_registration_default_tenant(ctx_);
                if (!defaults.empty()) {
                    auto tid_result =
                        ores::utility::uuid::tenant_id::from_uuid(defaults.front().id);
                    if (tid_result)
                        login_ctx = ctx_.with_tenant(*tid_result, "");
                }
            }
        }
        try {
            service::account_operations_service svc(login_ctx);
            auto ip = boost::asio::ip::address_v4::loopback();

            /*
             * A sign-in that carries a provider's proof takes the account the
             * link names; a sign-in that carries a password goes the way it
             * always did. Everything after the proof is one path, so a provider
             * opens the same session a password opens.
             */
            domain::account acct;
            bool password_reset_required = false;
            std::optional<std::chrono::system_clock::time_point> previous_login;
            if (req->provider_subject && !req->provider_subject->empty()) {
                /*
                 * The proof names a pair. A pair that names a link signs in; a
                 * pair ORE has never seen asks the deployment's policy whether it
                 * registers, and in what state.
                 */
                if (auto receiving = receiving_context_of_unlinked_pair(login_ctx,
                                                                        principal.hostname,
                                                                        *req->provider_issuer,
                                                                        *req->provider_subject))
                    login_ctx = std::move(*receiving);
                const auto provider = enabled_provider(login_ctx, *req->provider_issuer);
                const auto email = req->provider_email.value_or(std::string{});
                const auto linked =
                    external_identity_account(login_ctx, provider.issuer, *req->provider_subject);
                if (linked) {
                    acct = *linked;
                    ensure_signup_approval(login_ctx, acct, provider, email);
                } else {
                    if (email.empty())
                        throw service::login_error(
                            ores::utility::serialization::error_code::invalid_request,
                            "The provider stated no address for this person, so no account can be "
                            "registered for them.");
                    acct = register_external_account(login_ctx,
                                                     provider,
                                                     *req->provider_subject,
                                                     email,
                                                     req->provider_name.value_or(std::string{}));
                }
                if (const auto refusal = auth_external_account_refusal(login_ctx, acct); refusal)
                    throw service::login_error(refusal->first, refusal->second);
            } else {
                const auto outcome = svc.login(username, req->password, ip);
                acct = outcome.account;
                password_reset_required = outcome.password_reset_required;
                previous_login = outcome.previous_login;
            }

            // Check if this non-system tenant needs its provisioning wizard
            const bool in_tenant_bootstrap =
                !acct.tenant_id.is_system() &&
                auth_is_tenant_bootstrap_mode(login_ctx, acct.tenant_id.to_string());
            /*
             * The session's setup rail is decided by the tenant's lifecycle
             * status, not by the setting above: the completing step clears the
             * setting as a warning, and a tenant that is already active can
             * still report it as set. The status is a fact about the tenant row,
             * so a session in any of the tenant's parties reads it the same
             * way.
             */
            const bool tenant_bootstrapping =
                !acct.tenant_id.is_system() &&
                auth_is_tenant_bootstrapping(login_ctx, acct.tenant_id.to_uuid());

            repository::account_party_repository ap_repo(login_ctx);
            auto account_parties = ap_repo.read_latest_by_account(acct.id);

            /*
             * An account that waits for a decision signs in. Its identity is
             * established and its authorisation is not, and the session it
             * holds says exactly that: the person is authenticated and
             * unauthorised, which is a state a screen can describe, rather
             * than anonymous, which leaves the client to guess from a
             * refusal. Every read that consults a permission refuses it by
             * the ordinary rule, because an account with no role holds none
             * (Account lifecycle).
             *
             * It is refused before a party-less account is, and with its own
             * mark, so the client states a wait rather than sending the person
             * to ask about a party they have never heard of.
             */
            const bool awaiting_authorisation = acct.account_status == "pending";
            if (awaiting_authorisation)
                ORES_LOG_SEV(auth_handler_lg(), info)
                    << "Signing in " << username << " to an account that waits for a decision";

            /*
             * An account that works in no party cannot be placed, so the
             * session it would open names nothing to act in. A waiting account
             * holds no party on purpose, and is the one exception: it is
             * admitted to a session that reaches only its own state.
             */
            if (account_parties.empty() && !awaiting_authorisation) {
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Login rejected for " << username << ": account has no party assignment";
                throw service::login_error(
                    ores::utility::serialization::error_code::no_party_assignment,
                    "Account has no party assignment. Please contact your administrator.");
            }

            // Ensure party details are in the cache. Bootstrap parties are
            // created directly via SQL (no NATS event), so the cache may be
            // cold even though the account-party association exists in the DB.
            auth_ensure_parties_cached(*party_cache_, acct.tenant_id.to_string(), account_parties);

            // Create a session record so that analytics, session listings,
            // and logout end-time tracking all work correctly.
            const auto now = std::chrono::system_clock::now();
            boost::uuids::random_generator uuid_gen;
            domain::session sess;
            sess.id = uuid_gen();
            sess.account_id = acct.id;
            sess.tenant_id = acct.tenant_id;
            sess.start_time = now;
            sess.protocol = "http";
            sess.client_ip = ip;
            // Resolve where the session came from. The ranges are published
            // per tenant, so a tenant that has published none leaves the
            // country empty rather than guessing.
            try {
                geo::service::geolocation_service geo(login_ctx);
                if (const auto located = geo.lookup(ip)) {
                    sess.country_code = located->country_code;
                }
            } catch (const std::exception& e) {
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Failed to resolve the session's country: " << e.what();
            }
            // party_id set below once we know which party is active
            try {
                repository::session_repository sess_repo;
                sess_repo.write(login_ctx, sess);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Failed to create session record: " << e.what();
            }
            const auto session_id_str = boost::uuids::to_string(sess.id);

            /*
             * The account's parties as the answer states them. The category
             * names the tenant's system party, which a sign-in during the
             * tenant's setup opens on without asking.
             */
            std::vector<party_summary> available_parties;
            for (const auto& ap : account_parties) {
                const auto p =
                    auth_lookup_party(*party_cache_, acct.tenant_id.to_string(), ap.party_id);
                available_parties.push_back(party_summary{
                    .id = boost::uuids::to_string(ap.party_id),
                    .name = p ? p->full_name : std::string{},
                    .party_category = p ? p->party_category : std::string{},
                    .business_center_code = p ? p->business_center_code : std::string{}});
            }
            const auto bootstrap_party_id =
                auth_bootstrap_party_id(in_tenant_bootstrap, available_parties);

            /*
             * The session of an account that holds nothing. It names no party
             * and carries no permission, and the one claim that marks it is
             * what tells a reader the empty claims are the point rather than a
             * fault. Everything the person may read is what a session without
             * a permission can read about itself: the account's own state and
             * the request that waits for a decision.
             */
            if (awaiting_authorisation) {
                security::jwt::jwt_claims claims;
                claims.subject = boost::uuids::to_string(acct.id);
                claims.issued_at = now;
                claims.expires_at = now + std::chrono::seconds(token_settings()->access_lifetime_s);
                claims.username = acct.username;
                claims.email = acct.email;
                claims.tenant_id = acct.tenant_id.to_string();
                claims.session_id = session_id_str;
                claims.session_start_time = now;
                claims.awaiting_authorisation = true;
                auto token = signer_.create_token(claims).value_or("");

                login_response resp;
                resp.success = true;
                resp.token = token;
                resp.account_id = boost::uuids::to_string(acct.id);
                resp.tenant_id = acct.tenant_id.to_string();
                resp.tenant_name = auth_lookup_tenant_name(login_ctx, acct.tenant_id.to_uuid());
                resp.version = utility::version::full_version_string();
                resp.database = db_info;
                resp.username = acct.username;
                resp.email = acct.email;
                resp.tenant_bootstrap_mode = in_tenant_bootstrap;
                resp.tenant_bootstrapping = tenant_bootstrapping;
                if (previous_login)
                    resp.previous_login =
                        ores::platform::time::datetime::to_iso8601_utc(*previous_login);
                resp.access_lifetime_s = token_settings()->access_lifetime_s;
                resp.session_id = session_id_str;
                // The answer and the token state the same fact, written here
                // together: a client renders from the answer and a service
                // reads the token, and neither may disagree with the other.
                resp.awaiting_authorisation = true;
                ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
                record_auth_event(login_ctx, "login_success", [&](auto& ev_repo) {
                    ev_repo.record_login_success(now,
                                                 acct.tenant_id.to_string(),
                                                 boost::uuids::to_string(acct.id),
                                                 acct.username,
                                                 session_id_str,
                                                 "");
                });
                reply(nats_, msg, resp);
            } else if (account_parties.size() == 1 || bootstrap_party_id) {
                const auto party_id =
                    bootstrap_party_id ? *bootstrap_party_id : account_parties.front().party_id;
                auto visible = auth_compute_visible_party_ids(
                    *party_cache_, acct.tenant_id.to_string(), party_id);

                security::jwt::jwt_claims claims;
                claims.subject = boost::uuids::to_string(acct.id);
                claims.issued_at = now;
                claims.expires_at = now + std::chrono::seconds(token_settings()->access_lifetime_s);
                claims.username = acct.username;
                claims.email = acct.email;
                claims.tenant_id = acct.tenant_id.to_string();
                claims.party_id = boost::uuids::to_string(party_id);
                claims.roles =
                    service::authorization_service(login_ctx).get_effective_permissions(acct.id);
                claims.session_id = session_id_str;
                claims.session_start_time = now;
                for (const auto& vid : visible)
                    claims.visible_party_ids.push_back(boost::uuids::to_string(vid));
                auto token = signer_.create_token(claims).value_or("");

                login_response resp;
                resp.success = true;
                resp.token = token;
                resp.account_id = boost::uuids::to_string(acct.id);
                resp.tenant_id = acct.tenant_id.to_string();
                resp.tenant_name = auth_lookup_tenant_name(login_ctx, acct.tenant_id.to_uuid());
                /*
                 * A session is a session with a deployment, so the answer that
                 * opens one says which build it was opened against.
                 */
                resp.version = utility::version::full_version_string();
                resp.database = db_info;
                resp.username = acct.username;
                resp.email = acct.email;
                resp.selected_party_id = boost::uuids::to_string(party_id);
                resp.tenant_bootstrap_mode = in_tenant_bootstrap;
                resp.tenant_bootstrapping = tenant_bootstrapping;
                resp.password_reset_required = password_reset_required;
                if (previous_login)
                    resp.previous_login =
                        ores::platform::time::datetime::to_iso8601_utc(*previous_login);
                resp.access_lifetime_s = token_settings()->access_lifetime_s;
                resp.session_id = session_id_str;
                resp.available_parties = available_parties;
                const auto selected =
                    auth_lookup_party(*party_cache_, acct.tenant_id.to_string(), party_id);
                const bool onboarding_complete = auth_is_party_onboarding_complete(
                    login_ctx, acct.tenant_id.to_string(), boost::uuids::to_string(party_id));
                resp.party_setup_required = !onboarding_complete;
                if (resp.party_setup_required) {
                    ORES_LOG_SEV(auth_handler_lg(), info)
                        << "login: party_setup_required=true for party "
                        << boost::uuids::to_string(party_id);
                } else if (selected && selected->status == "Inactive") {
                    resp.party_setup_warning =
                        "Party setup completed, but the party is still marked Inactive.";
                    ORES_LOG_SEV(auth_handler_lg(), warn)
                        << "login: onboarding.party complete but party "
                        << boost::uuids::to_string(party_id) << " still Inactive";
                }
                ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
                record_auth_event(login_ctx, "login_success", [&](auto& ev_repo) {
                    ev_repo.record_login_success(now,
                                                 acct.tenant_id.to_string(),
                                                 boost::uuids::to_string(acct.id),
                                                 acct.username,
                                                 session_id_str,
                                                 boost::uuids::to_string(party_id));
                });
                reply(nats_, msg, resp);
            } else {
                // Multiple parties: issue a short-lived select-party token.
                security::jwt::jwt_claims claims;
                claims.subject = boost::uuids::to_string(acct.id);
                claims.issued_at = now;
                claims.expires_at =
                    now + std::chrono::seconds(token_settings()->party_selection_lifetime_s);
                claims.audience = std::string(security::jwt::party_selection_audience);
                claims.username = acct.username;
                claims.email = acct.email;
                claims.tenant_id = acct.tenant_id.to_string();
                claims.session_id = session_id_str;
                claims.session_start_time = now;
                auto token = signer_.create_token(claims).value_or("");

                login_response resp;
                resp.success = true;
                resp.token = token;
                resp.account_id = boost::uuids::to_string(acct.id);
                resp.tenant_id = acct.tenant_id.to_string();
                resp.tenant_name = auth_lookup_tenant_name(login_ctx, acct.tenant_id.to_uuid());
                /*
                 * A session is a session with a deployment, so the answer that
                 * opens one says which build it was opened against.
                 */
                resp.version = utility::version::full_version_string();
                resp.database = db_info;
                resp.username = acct.username;
                resp.email = acct.email;
                resp.tenant_bootstrap_mode = in_tenant_bootstrap;
                resp.tenant_bootstrapping = tenant_bootstrapping;
                resp.password_reset_required = password_reset_required;
                if (previous_login)
                    resp.previous_login =
                        ores::platform::time::datetime::to_iso8601_utc(*previous_login);
                resp.access_lifetime_s = token_settings()->party_selection_lifetime_s;
                resp.session_id = session_id_str;
                resp.available_parties = available_parties;
                if (acct.default_party_id) {
                    const auto default_id = *acct.default_party_id;
                    const bool is_available =
                        std::any_of(account_parties.begin(),
                                    account_parties.end(),
                                    [&](const auto& ap) { return ap.party_id == default_id; });
                    if (is_available)
                        resp.default_party_id = boost::uuids::to_string(default_id);
                }
                ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
                // Multi-party: login_success recorded after party selection
                reply(nats_, msg, resp);
            }
        } catch (const service::login_error& e) {
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Login refused for " << req->principal << ": "
                << ores::utility::serialization::to_string(e.code);
            record_auth_event(login_ctx, "login_failure", [&](auto& ev_repo) {
                ev_repo.record_login_failure(std::chrono::system_clock::now(),
                                             login_ctx.tenant_id().to_string(),
                                             username,
                                             e.what());
            });
            login_response resp;
            resp.success = false;
            resp.error_message = e.what();
            /*
             * The code is what a screen branches on, so a locked account, a
             * pending one and a wrong password are three states rather than
             * three sentences to match.
             */
            resp.error_code = ores::utility::serialization::to_string(e.code);
            /*
             * A refusal still says which build refused, so a client can state
             * the deployment's version without having signed in at all.
             */
            resp.version = utility::version::full_version_string();
            resp.database = db_info;
            reply(nats_, msg, resp);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            record_auth_event(login_ctx, "login_failure", [&](auto& ev_repo) {
                ev_repo.record_login_failure(std::chrono::system_clock::now(),
                                             login_ctx.tenant_id().to_string(),
                                             username,
                                             e.what());
            });
            login_response resp;
            resp.success = false;
            resp.error_message = e.what();
            /*
             * A refusal still says which build refused, so a client can state
             * the deployment's version without having signed in at all.
             */
            resp.version = utility::version::full_version_string();
            resp.database = db_info;
            reply(nats_, msg, resp);
        }
    }

    /**
     * @brief Serves iam.v1.ops.get_password_policy.
     *
     * The rules the server enforces, answered from the validator that enforces
     * them, so a screen states the server's rules rather than keeping a copy.
     * A caller reaches this before it has a session, because the screen that
     * shows the rules is the one a person signs in on.
     */
    void password_policy(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);

        const auto rules = ores::security::validation::password_validator::policy();
        get_password_policy_response resp;
        resp.success = true;
        resp.min_length = static_cast<int>(rules.min_length);
        resp.require_uppercase = rules.require_uppercase;
        resp.require_lowercase = rules.require_lowercase;
        resp.require_digit = rules.require_digit;
        resp.require_special = rules.require_special;
        resp.special_chars = rules.special_chars;
        reply(nats_, msg, resp);
    }

    void public_key(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        if (msg.reply_subject.empty())
            return;
        try {
            auto pub_key = signer_.get_public_key_pem();
            if (pub_key.empty())
                throw std::runtime_error("No RSA private key configured for JWT signing. "
                                         "Run generate_keys.sh in publish/bin/ to generate "
                                         "the key, then restart the IAM service.");
            const auto json =
                std::string("{\"public_key\":") + ores::utility::codec::json::write(pub_key) + "}";
            nats_.publish(msg.reply_subject, ores::nats::as_bytes(json));
            ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
        }
    }

    void logout(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto token = ores::service::messaging::caller_token(msg);
        try {
            if (!token.empty()) {
                auto claims_result = signer_.validate(token);
                if (claims_result) {
                    boost::uuids::string_generator sg;
                    // Update the login_info online flag
                    try {
                        auto account_id = sg(claims_result->subject);
                        service::account_operations_service svc(ctx_);
                        svc.logout(account_id);
                    } catch (const std::exception& e) {
                        ORES_LOG_SEV(auth_handler_lg(), warn)
                            << "Failed to update logout state: " << e.what();
                    }
                    // Persist session end time using the IDs embedded in
                    // the JWT at login. The byte counters are the session's
                    // own running totals, so they are carried through rather
                    // than zeroed: a sign-out closes the session, it does not
                    // erase what the session moved.
                    if (claims_result->session_id && claims_result->session_start_time) {
                        try {
                            const auto session_id = sg(*claims_result->session_id);
                            repository::session_repository sess_repo;
                            const auto ended = sess_repo.read(ctx_, session_id);
                            sess_repo.end_session(ctx_,
                                                  session_id,
                                                  *claims_result->session_start_time,
                                                  std::chrono::system_clock::now(),
                                                  ended ? ended->bytes_sent : 0,
                                                  ended ? ended->bytes_received : 0);
                        } catch (const std::exception& e) {
                            ORES_LOG_SEV(auth_handler_lg(), warn)
                                << "Failed to end session record: " << e.what();
                        }
                    }
                }
            }
            if (!token.empty()) {
                // Record logout event from the validated claims.
                auto claims_result = signer_.validate_allow_expired(token);
                if (claims_result) {
                    record_auth_event(ctx_, "logout", [&](auto& ev_repo) {
                        ev_repo.record_logout(std::chrono::system_clock::now(),
                                              claims_result->tenant_id.value_or(""),
                                              claims_result->subject,
                                              claims_result->username.value_or(""),
                                              claims_result->session_id.value_or(""));
                    });
                }
            }
            ORES_LOG_SEV(auth_handler_lg(), debug) << "Completed " << msg.subject;
            reply(nats_, msg, logout_response{.success = true, .message = "Logged out"});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, logout_response{.success = false, .message = e.what()});
        }
    }

    void refresh(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);

        const auto token = ores::service::messaging::caller_token(msg);
        if (token.empty()) {
            reply(nats_,
                  msg,
                  refresh_response{.success = false, .message = "Missing Authorization header"});
            return;
        }

        try {
            // Validate token ignoring expiry — we still verify the signature.
            auto claims_result = signer_.validate_allow_expired(token);
            if (!claims_result) {
                reply(nats_, msg, refresh_response{.success = false, .message = "Invalid token"});
                return;
            }

            if (const auto refusal = auth_refresh_refusal(*claims_result)) {
                reply(nats_, msg, refresh_response{.success = false, .message = *refusal});
                return;
            }
            if (const auto closed = auth_tenant_refusal(ctx_, *claims_result)) {
                ORES_LOG_SEV(auth_handler_lg(), info)
                    << "Refresh refused for subject " << claims_result->subject << ": " << *closed;
                reply(nats_, msg, refresh_response{.success = false, .message = *closed});
                return;
            }

            // Enforce max session ceiling using session_start_time embedded
            // in the token at login.
            const auto now = std::chrono::system_clock::now();
            if (claims_result->session_start_time) {
                const auto session_age = now - *claims_result->session_start_time;
                const auto max_session = std::chrono::seconds(token_settings()->max_session_s);
                if (session_age >= max_session) {
                    ORES_LOG_SEV(auth_handler_lg(), info)
                        << "Max session exceeded for subject: " << claims_result->subject;
                    record_auth_event(ctx_, "max_session_exceeded", [&](auto& ev_repo) {
                        ev_repo.record_max_session_exceeded(now,
                                                            claims_result->tenant_id.value_or(""),
                                                            claims_result->subject,
                                                            claims_result->username.value_or(""),
                                                            claims_result->session_id.value_or(""));
                    });
                    reply(nats_,
                          msg,
                          refresh_response{.success = false, .message = "max_session_exceeded"});
                    return;
                }
            }

            // Issue a fresh token carrying the same identity claims.
            security::jwt::jwt_claims new_claims;

            /*
             * A session that waits for a decision is renewed as what it is,
             * for as long as the decision is outstanding: it reaches only the
             * person's own state, so renewing it grants nothing. Once the
             * account is authorised it is a session of the ordinary kind, with
             * a party the person must choose, and this call cannot choose one:
             * the person signs in again and is given the choice.
             */
            if (claims_result->awaiting_authorisation) {
                const auto state = auth_awaiting_refresh(ctx_, *claims_result);
                if (state == awaiting_refresh::ended) {
                    ORES_LOG_SEV(auth_handler_lg(), info)
                        << "Refresh ended the waiting session of " << claims_result->subject
                        << ": the account no longer waits for a decision.";
                    reply(nats_,
                          msg,
                          refresh_response{.success = false,
                                           .message = "The account is no longer waiting. Sign in "
                                                      "again to continue."});
                    return;
                }
                new_claims.awaiting_authorisation = true;
            }

            new_claims.subject = claims_result->subject;
            new_claims.issued_at = now;
            new_claims.expires_at = now + std::chrono::seconds(token_settings()->access_lifetime_s);
            new_claims.username = claims_result->username;
            new_claims.email = claims_result->email;
            new_claims.tenant_id = claims_result->tenant_id;
            new_claims.party_id = claims_result->party_id;
            new_claims.session_id = claims_result->session_id;
            new_claims.session_start_time = claims_result->session_start_time;
            // The permissions are read again rather than copied, so a role
            // granted or revoked since the last token reaches this one.
            new_claims.roles = auth_refreshed_permissions(ctx_, *claims_result);
            new_claims.visible_party_ids = claims_result->visible_party_ids;

            const auto new_token = signer_.create_token(new_claims).value_or("");
            if (new_token.empty()) {
                reply(nats_,
                      msg,
                      refresh_response{.success = false, .message = "Token creation failed"});
                return;
            }

            ORES_LOG_SEV(auth_handler_lg(), debug)
                << "Completed " << msg.subject << " for subject: " << claims_result->subject;
            record_auth_event(ctx_, "token_refresh", [&](auto& ev_repo) {
                ev_repo.record_token_refresh(now,
                                             claims_result->tenant_id.value_or(""),
                                             claims_result->subject,
                                             claims_result->username.value_or(""),
                                             claims_result->session_id.value_or(""));
            });
            reply(nats_,
                  msg,
                  refresh_response{.success = true,
                                   .token = new_token,
                                   .access_lifetime_s = token_settings()->access_lifetime_s});

        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, refresh_response{.success = false, .message = e.what()});
        }
    }

    void service_login(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id = log_handler_entry(auth_handler_lg(), msg);
        auto req = decode<service_login_request>(msg);
        if (!req) {
            ORES_LOG_SEV(auth_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            reply(nats_,
                  msg,
                  service_login_response{.success = false, .message = "Failed to decode request"});
            return;
        }
        try {
            service::account_operations_service account_svc(ctx_);
            const auto account_id =
                account_svc.verify_service_credentials(req->username, req->password);
            if (!account_id) {
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Service login failed: invalid credentials for " << req->username;
                reply(nats_,
                      msg,
                      service_login_response{.success = false, .message = "Invalid credentials"});
                return;
            }

            service::service_session_service sess_svc(ctx_);
            auto sess = sess_svc.start_service_session(req->username, "ores.service.binary");
            if (!sess) {
                ORES_LOG_SEV(auth_handler_lg(), error)
                    << "Failed to start service session for " << req->username;
                reply(nats_,
                      msg,
                      service_login_response{.success = false,
                                             .message = "Failed to create session"});
                return;
            }

            const auto now = std::chrono::system_clock::now();
            security::jwt::jwt_claims claims;
            claims.subject = boost::uuids::to_string(sess->account_id);
            claims.issued_at = now;
            claims.expires_at = now + std::chrono::seconds(token_settings()->access_lifetime_s);
            claims.username = req->username;
            claims.tenant_id = sess->tenant_id.to_string();
            claims.session_id = boost::uuids::to_string(sess->id);
            claims.session_start_time = sess->start_time;

            // Embed effective permission codes so handlers can enforce
            // permissions without a round-trip to the database.
            try {
                service::authorization_service auth_svc(ctx_);
                claims.roles = auth_svc.get_effective_permissions(sess->account_id);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(auth_handler_lg(), warn)
                    << "Failed to load permissions for service account " << req->username << ": "
                    << e.what();
            }

            auto token = signer_.create_token(claims).value_or("");
            if (token.empty()) {
                reply(nats_,
                      msg,
                      service_login_response{.success = false, .message = "Token creation failed"});
                return;
            }

            ORES_LOG_SEV(auth_handler_lg(), info)
                << "Service login successful for " << req->username;
            reply(nats_,
                  msg,
                  service_login_response{.success = true,
                                         .token = std::move(token),
                                         .access_lifetime_s = token_settings()->access_lifetime_s});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(auth_handler_lg(), error) << msg.subject << " failed: " << e.what();
            reply(nats_, msg, service_login_response{.success = false, .message = e.what()});
        }
    }

private:
    /**
     * @brief Records an auth telemetry event, swallowing any exceptions.
     *
     * Used to avoid boilerplate try/catch around every event recording site.
     */
    template <typename Func>
    void record_auth_event(const ores::database::context& ctx, const char* event_name, Func&& fn) {
        try {
            repository::auth_event_log ev_repo(ctx);
            fn(ev_repo);
        } catch (const std::exception& ev_err) {
            using namespace ores::logging;
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Failed to record " << event_name << " event: " << ev_err.what();
        }
    }

    /**
     * @brief The caller's own account and request context.
     *
     * The self operations name no account, so the account comes from the
     * bearer token. A refusal is answered here and the handler returns, so the
     * caller's own reply stays reserved for what the operation decided.
     */
    std::optional<std::pair<boost::uuids::uuid, ores::database::context>>
    caller_scope(const ores::nats::message& msg) {
        const auto token = ores::service::messaging::caller_token(msg);
        if (token.empty()) {
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        auto claims = signer_.validate(token);
        if (!claims) {
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        boost::uuids::uuid account_id;
        try {
            account_id = boost::uuids::string_generator()(claims->subject);
        } catch (const std::exception&) {
            ORES_LOG_SEV(auth_handler_lg(), warn)
                << "Self request refused: token subject is not an account id";
            error_reply(nats_, msg, ores::service::error_code::unauthorized);
            return std::nullopt;
        }
        auto ctx = ores::service::service::make_request_context(
            ctx_, msg, std::optional<ores::security::jwt::jwt_authenticator>{signer_});
        if (!ctx) {
            error_reply(nats_, msg, ctx.error());
            return std::nullopt;
        }
        return std::make_pair(account_id, *ctx);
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
