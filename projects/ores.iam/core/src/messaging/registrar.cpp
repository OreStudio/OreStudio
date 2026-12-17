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
#include "ores.iam.core/messaging/registrar.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.eventing.core/service/cache/partition_token_cache.hpp"
#include "ores.iam.api/messaging/account_contact_information_protocol.hpp"
#include "ores.iam.api/messaging/account_operations_protocol.hpp"
#include "ores.iam.api/messaging/account_party_protocol.hpp"
#include "ores.iam.api/messaging/account_protocol.hpp"
#include "ores.iam.api/messaging/auth_event_operations_protocol.hpp"
#include "ores.iam.api/messaging/authorization_protocol.hpp"
#include "ores.iam.api/messaging/bootstrap_protocol.hpp"
#include "ores.iam.api/messaging/external_link_protocol.hpp"
#include "ores.iam.api/messaging/geo_operations_protocol.hpp"
#include "ores.iam.api/messaging/identity_provider_door_protocol.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.iam.api/messaging/password_policy_protocol.hpp"
#include "ores.iam.api/messaging/registration_policy_protocol.hpp"
#include "ores.iam.api/messaging/reset_protocol.hpp"
#include "ores.iam.api/messaging/session_operations_protocol.hpp"
#include "ores.iam.api/messaging/session_protocol.hpp"
#include "ores.iam.api/messaging/session_samples_protocol.hpp"
#include "ores.iam.api/messaging/session_statistics_operations_protocol.hpp"
#include "ores.iam.api/messaging/signup_protocol.hpp"
#include "ores.iam.api/messaging/tenant_protocol.hpp"
#include "ores.iam.api/messaging/tenant_provisioning_protocol.hpp"
#include "ores.iam.api/messaging/tenant_status_protocol.hpp"
#include "ores.iam.api/messaging/tenant_type_protocol.hpp"
#include "ores.iam.api/workflow/provision_tenant_workflow.hpp"
#include "ores.iam.core/messaging/account_contact_information_registrar.hpp"
#include "ores.iam.core/messaging/account_credential_registrar.hpp"
#include "ores.iam.core/messaging/account_operations_handler.hpp"
#include "ores.iam.core/messaging/account_party_handler.hpp"
#include "ores.iam.core/messaging/account_registrar.hpp"
#include "ores.iam.core/messaging/account_type_registrar.hpp"
#include "ores.iam.core/messaging/agent_grant_operations_handler.hpp"
#include "ores.iam.core/messaging/agent_grant_registrar.hpp"
#include "ores.iam.core/messaging/agent_key_registrar.hpp"
#include "ores.iam.core/messaging/auth_event_handler.hpp"
#include "ores.iam.core/messaging/auth_handler.hpp"
#include "ores.iam.core/messaging/authorization_handler.hpp"
#include "ores.iam.core/messaging/bootstrap_handler.hpp"
#include "ores.iam.core/messaging/geo_handler.hpp"
#include "ores.iam.core/messaging/login_info_registrar.hpp"
#include "ores.iam.core/messaging/permission_registrar.hpp"
#include "ores.iam.core/messaging/publish_from_dq_handler.hpp"
#include "ores.iam.core/messaging/reset_handler.hpp"
#include "ores.iam.core/messaging/role_grant_request_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/role_grant_request_registrar.hpp"
#include "ores.iam.core/messaging/role_grant_request_role_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/role_grant_request_role_registrar.hpp"
#include "ores.iam.core/messaging/role_registrar.hpp"
#include "ores.iam.core/messaging/role_request_handler.hpp"
#include "ores.iam.core/messaging/run_grant_operations_handler.hpp"
#include "ores.iam.core/messaging/run_grant_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_parameter_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_step_registrar.hpp"
#include "ores.iam.core/messaging/session_operations_handler.hpp"
#include "ores.iam.core/messaging/session_registrar.hpp"
#include "ores.iam.core/messaging/storage_capability_handler.hpp"
#include "ores.iam.core/messaging/tenant_provisioning_handler.hpp"
#include "ores.iam.core/messaging/tenant_registrar.hpp"
#include "ores.iam.core/messaging/tenant_session_handler.hpp"
#include "ores.iam.core/messaging/tenant_status_registrar.hpp"
#include "ores.iam.core/messaging/tenant_type_registrar.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include "ores.variability.api/messaging/system_setting_protocol.hpp"

// Generic history.v1.get subject.
#include "ores.history.core/messaging/registrar.hpp"
#include "ores.history.core/service/dispatch_registry.hpp"

// Per-entity history-provider registrars (generated by the
// history-provider-registrar facet).
#include "ores.iam.core/messaging/account_contact_information_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/account_credential_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/account_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/account_party_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/account_role_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/account_type_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/role_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/role_permission_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/run_grant_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_parameter_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/seed_profile_step_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/tenant_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/tenant_status_history_provider_registrar.hpp"
#include "ores.iam.core/messaging/tenant_type_history_provider_registrar.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/tenant_lookups.hpp"
#include "ores.iam.core/service/cache/party_cache.hpp"
#include "ores.iam.core/service/cache/party_cache_registrar.hpp"
#include "ores.iam.core/service/internal_impersonation_service.hpp"
#include "ores.iam.core/service/tenant_session_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <array>
#include <chrono>
#include <memory>
#include <string>
#include <vector>

namespace ores::iam::messaging {

namespace {

using namespace ores::logging;
inline static std::string_view registrar_logger_name = "ores.iam.messaging.registrar";
static auto& registrar_lg() {
    static auto instance = make_logger(registrar_logger_name);
    return instance;
}

// Function-local static: must outlive the history.v1.get subscription
// (see ores::history::messaging::register_history_handlers's doc), and
// register_handlers is only ever called once per service process.
ores::history::service::dispatch_registry& history_registry() {
    static ores::history::service::dispatch_registry instance;
    return instance;
}

/// How long a party_cache partition token lasts; renewed shortly before.
constexpr std::chrono::seconds partition_token_lifetime{300};

} // namespace

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             ores::security::jwt::jwt_authenticator signer) {

    std::vector<ores::nats::service::subscription> subs;
    constexpr auto qg = "ores.iam.service";

    // === Phase 1: Wiring & Readiness ===
    // Construct and subscribe every handler, including this service's own
    // (e.g. auth_handler owns service-login, which Phase 2 below calls on
    // itself). See "Service Bootstrap Phases" in the architecture docs: a
    // subject is answerable from the moment it is subscribed (NATS dispatch
    // runs on its own thread, independent of this function returning), so
    // nothing below may be called until every subject is registered.

    // party_cache is constructed here (token-less) only because auth_handler
    // et al. take a shared_ptr to it; it is not usable until Phase 2 arms it
    // with a token and warms it.
    auto pc = std::make_shared<service::cache::party_cache>(nats);

    // --- Auth ---
    auto ah = std::make_shared<auth_handler>(nats, ctx, signer, pc);
    subs.push_back(
        nats.queue_subscribe(signup_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->signup(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(login_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->login(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(logout_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->logout(std::move(msg));
        }));
    // The rules a password must satisfy, answered before anybody has signed
    // in, because the sign-in screen is where they are shown.
    subs.push_back(nats.queue_subscribe(
        get_password_policy_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->password_policy(std::move(msg));
        }));
    // What the deployment offers a person who is not in it: the switch, the
    // destination and the defaults. The door asks this before it offers a
    // form, so it is answered without a session too.
    subs.push_back(nats.queue_subscribe(
        registration_policy_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->registration_policy(std::move(msg));
        }));
    // Which providers this address offers. Asked beside the registration
    // policy and answered without a session for the same reason: the door is
    // where a person who holds no session arrives.
    subs.push_back(nats.queue_subscribe(
        identity_providers_by_host_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->identity_providers_by_host(std::move(msg));
        }));
    // A person's own links: proving their password, attaching a provider
    // account, listing what is attached and removing one. Each names its
    // account in the bearer token, so none of them states a subject.
    subs.push_back(nats.queue_subscribe(
        verify_my_password_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->verify_my_password(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        link_external_account_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->link_external_account(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_external_links_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->list_external_links(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        unlink_external_account_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->unlink_external_account(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(public_key_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->public_key(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(refresh_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->refresh(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        service_login_request::nats_subject, qg, [ah](ores::nats::message msg) {
            ah->service_login(std::move(msg));
        }));

    // --- Bootstrap ---
    auto bh = std::make_shared<bootstrap_handler>(nats, ctx, signer, pc);
    subs.push_back(nats.queue_subscribe(
        bootstrap_status_request::nats_subject, qg, [bh](ores::nats::message msg) {
            bh->status(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        create_initial_admin_request::nats_subject, qg, [bh](ores::nats::message msg) {
            bh->create_admin(std::move(msg));
        }));

    // --- Accounts: the derived reads ---
    for (auto& sub : register_account_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- Account credentials: the derived reads. The writes are the
    // service's, because a credential has no write record to carry. ---
    for (auto& sub : register_account_credential_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- Accounts: the operations a table's columns cannot state ---
    auto acth = std::make_shared<account_operations_handler>(nats, ctx, signer, pc);
    subs.push_back(nats.queue_subscribe(
        save_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->save(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        delete_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->remove(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        lock_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->lock(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        unlock_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->unlock(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        waiting_accounts_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->waiting_accounts(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        sign_up_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->sign_up_account(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        decide_sign_up_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->decide_sign_up(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(my_sign_up_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->my_sign_up(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        reset_password_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->reset_password(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        change_password_request_typed::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->change_password(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        update_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->update(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        update_my_email_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->update_email(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        select_party_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->select_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        switch_party_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->switch_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        set_my_default_party_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->set_default_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        update_self_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->update_self(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(update_self_account_contact_information_request::nats_subject,
                             qg,
                             [acth](ores::nats::message msg) {
                                 acth->update_self_account_contact_information(std::move(msg));
                             }));
    subs.push_back(nats.queue_subscribe(get_my_account_contact_information_request::nats_subject,
                                        qg,
                                        [acth](ores::nats::message msg) {
                                            acth->get_my_account_contact_information(
                                                std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(
        get_my_account_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->get_my_account(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_my_login_info_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->get_my_login_info(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_my_sessions_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->get_my_sessions(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_my_parties_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->get_my_parties(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        set_reporting_line_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->set_reporting_line(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_reporting_tree_request::nats_subject, qg, [acth](ores::nats::message msg) {
            acth->get_reporting_tree(std::move(msg));
        }));

    // --- Account parties ---
    // The associations are stored in a junction the codegen owns, but their
    // messaging layer is hand-written, so their subjects are wired here. One
    // subscription per canonical operation, in the order the protocol states
    // them.
    auto aph = std::make_shared<account_party_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        list_account_parties_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->list_account_parties(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(list_by_account_id_account_parties_request::nats_subject,
                                        qg,
                                        [aph](ores::nats::message msg) {
                                            aph->list_by_account_id_account_parties(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(
        get_account_party_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->get_account_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_many_account_parties_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->get_many_account_parties(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        put_account_party_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->put_account_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        put_many_account_parties_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->put_many_account_parties(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        delete_account_party_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->delete_account_party(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        delete_many_account_parties_request::nats_subject, qg, [aph](ores::nats::message msg) {
            aph->delete_many_account_parties(std::move(msg));
        }));

    // --- Sessions: the derived CRUD protocol ---
    for (auto& sub : register_session_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- Sessions: the operations a session's CRUD verbs cannot state ---
    auto sh = std::make_shared<session_operations_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        get_active_sessions_request::nats_subject, qg, [sh](ores::nats::message msg) {
            sh->active(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_session_samples_request::nats_subject, qg, [sh](ores::nats::message msg) {
            sh->samples(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(end_session_request::nats_subject, qg, [sh](ores::nats::message msg) {
            sh->end(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_session_statistics_request::nats_subject, qg, [sh](ores::nats::message msg) {
            sh->statistics(std::move(msg));
        }));

    // --- Auth events: the record of what sign-in actually did ---
    auto aeh = std::make_shared<auth_event_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        list_auth_events_request::nats_subject, qg, [aeh](ores::nats::message msg) {
            aeh->list(std::move(msg));
        }));

    // --- Geography: where a sign-in came from ---
    auto gh = std::make_shared<geo_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        lookup_country_request::nats_subject, qg, [gh](ores::nats::message msg) {
            gh->lookup_country(std::move(msg));
        }));

    // --- Roles: the derived CRUD protocol ---
    for (auto& sub : register_role_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- Authorization: the operations a role's CRUD verbs cannot state ---
    auto rh = std::make_shared<authorization_handler>(nats, ctx, signer);
    subs.push_back(
        nats.queue_subscribe(assign_role_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->assign(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(revoke_role_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->revoke(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_account_roles_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->by_account(std::move(msg));
        }));
    subs.push_back(
        nats.queue_subscribe(get_my_roles_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->mine(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_account_permissions_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->permissions_by_account(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_my_permissions_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->my_permissions(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_role_permissions_page_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->role_permissions_page(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_role_holders_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->role_holders(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_roles_page_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->roles_page(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_role_permissions_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->permissions(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        put_role_permissions_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->put_permissions(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        assign_role_by_name_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->assign_by_name(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        revoke_role_by_name_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->revoke_by_name(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        suggest_role_commands_request::nats_subject, qg, [rh](ores::nats::message msg) {
            rh->suggest_commands(std::move(msg));
        }));

    // --- Tenants ---
    service::internal_impersonation_service impersonation(
        signer, [pc](const std::string& tenant_id, const boost::uuids::uuid& party_id) {
            return pc->compute_visible_party_ids(tenant_id, party_id);
        });
    // Entering and leaving a tenant are hand-written, because they issue a
    // session rather than act on an entity. A tenant session lasts one access
    // lifetime, read from the auth handler's current token settings.
    auto tsh = std::make_shared<tenant_session_handler>(nats, ctx, signer, [ah] {
        return std::chrono::seconds(ah->token_settings()->access_lifetime_s);
    });
    subs.push_back(nats.queue_subscribe(
        enter_tenant_request::nats_subject, qg, [tsh](ores::nats::message msg) {
            tsh->enter(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        enter_tenant_as_service_request::nats_subject, qg, [tsh](ores::nats::message msg) {
            tsh->enter_as_service(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        leave_tenant_request::nats_subject, qg, [tsh](ores::nats::message msg) {
            tsh->leave(std::move(msg));
        }));
    // --- Tenant provisioning ---
    // The provisioning commands are hand-written, so they are wired here
    // beside the handler that serves them. Completing a tenant is not one of
    // them: it is the last step of the run the provision request starts, so it
    // acts on the tenant the run provisions rather than on the caller's own.
    auto tph =
        std::make_shared<tenant_provisioning_handler>(nats, ctx, signer, std::move(impersonation));
    subs.push_back(nats.queue_subscribe(
        provision_tenant_command::nats_subject, qg, [tph](ores::nats::message msg) {
            tph->provision_tenant(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        provision_party_command::nats_subject, qg, [tph](ores::nats::message msg) {
            tph->provision_party(std::move(msg));
        }));
    // Every step of a provisioning run is dispatched here, whatever kind it is,
    // because the payload names the kind. The engine sends a step with no caller
    // token, so the handler mints its own from the run's administrator.
    //
    // The subscription is durable, on the stream the service declares from this
    // same table. A step dispatched while this service is restarting waits on
    // the server for a consumer; as a core subscription it was discarded, with
    // no trace on either side, and the run expired twenty minutes later.
    ores::service::messaging::step_routes provisioning_routes;
    provisioning_routes.on(
        ores::iam::workflow::provision_tenant_step_subject,
        [tph](ores::nats::delivery delivery) { tph->provision_step(std::move(delivery)); });
    // A provisioning run dispatches several steps at once, and one of them,
    // generate_trades, waits on the synthetic service for many minutes. On one
    // thread it would hold back the steps dispatched beside it until the
    // workflow fails them as unclaimed. These steps mostly ask other services
    // and hold a database connection only for their own short writes, so four
    // of them run at once.
    constexpr std::size_t provisioning_step_workers = 4;
    subs.push_back(ores::service::messaging::serve_step_commands(
        nats, qg, provisioning_routes, provisioning_step_workers));
    // The account-picture reconcile the attach_photos step runs is also a
    // subject, so an operator can re-run it from a client and a scope that is
    // not a provisioning run can be reconciled.
    subs.push_back(nats.queue_subscribe(
        ores::iam::messaging::attach_account_pictures_request::nats_subject,
        qg,
        [tph](ores::nats::message msg) { tph->attach_account_pictures(std::move(msg)); }));

    // --- Tenants, tenant statuses and tenant types ---
    // The generated registrars own these subjects, so the component registrar
    // asks each of them for its subscriptions rather than naming the subjects
    // again here. A subject added to the protocol is then wired by the same
    // change that declares it.
    for (auto& sub : register_tenant_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_tenant_status_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_tenant_type_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // The rest of the derived resource protocols. Each entity already had a
    // generated header, service and registrar; only the wiring was missing, so
    // the subject had no handler and the shell reached nothing.
    for (auto& sub : register_account_type_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_login_info_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_permission_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- System reset ---
    auto rsh = std::make_shared<reset_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        reset_tenant_command::nats_subject, qg, [rsh](ores::nats::message msg) {
            rsh->reset_tenant(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        reset_system_command::nats_subject, qg, [rsh](ores::nats::message msg) {
            rsh->reset_system(std::move(msg));
        }));

    // --- Reload token settings on variability change ---
    // Any change to a setting can affect one of iam.token.*, so all three
    // event actions reload. The subjects come from the generated protocol
    // rather than from a literal here: the literal this used to carry named a
    // subject no publisher has ever used, so the reload never fired.
    {
        using namespace ores::variability::messaging;
        const auto reload = [ah, acth](ores::nats::message) {
            ah->reload_token_settings();
            acth->reload_token_settings();
        };
        for (const auto subject : {system_setting_event_subjects::created,
                                   system_setting_event_subjects::updated,
                                   system_setting_event_subjects::deleted})
            subs.push_back(nats.queue_subscribe(std::string(subject), qg, reload));
    }

    ORES_LOG_SEV(registrar_lg(), debug) << "Registered " << subs.size() << " IAM message handlers.";

    // === Phase 2: Post-Readiness Activities ===
    // Every IAM subject is now live, so party_cache can be warmed. Each
    // partition is one tenant's copy of refdata's parties, so it is read
    // inside that tenant: IAM issues itself a short-lived token for the
    // tenant, carrying only the parties read, and row-level security returns
    // that tenant's parties alone. The tokens come from Token Exchange
    // behind a partition token cache.
    const auto system_ctx = ores::database::service::tenant_context::with_system_tenant(ctx);
    const auto self =
        repository::account_repository().read_latest_by_username(system_ctx, ctx.service_account());
    if (self.empty()) {
        ORES_LOG_SEV(registrar_lg(), error) << "IAM's service account " << ctx.service_account()
                                            << " is missing, so party_cache cannot be loaded.";
    } else {
        const service::tenant_reader reader{.account_id = self.front().id,
                                            .username = ctx.service_account(),
                                            .permissions = {"refdata::parties:read"}};
        auto readers = std::make_shared<service::tenant_session_service>(
            ctx, signer, partition_token_lifetime);
        auto tokens = std::make_shared<ores::eventing::service::cache::partition_token_cache>(
            [readers, reader](const std::string& tenant_id) {
                return readers->read_inside(reader, tenant_id, partition_token_lifetime);
            });
        pc->set_token_provider([tokens](const std::string& tenant_id, bool renew) {
            return tokens->get(tenant_id, renew);
        });
    }

    std::vector<std::string> tenant_ids;
    try {
        const auto tenants = repository::read_all_active_tenants(ctx);
        tenant_ids.reserve(tenants.size());
        for (const auto& t : tenants)
            tenant_ids.push_back(boost::uuids::to_string(t.id));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(registrar_lg(), warn) << "Party cache warm-up failed: " << e.what();
    }
    // One subscription per event action, so the cache follows the canonical
    // events rather than a single changed-event subject.
    auto party_cache_subs = service::cache::warm_and_subscribe_party_cache(nats, pc, tenant_ids);
    subs.insert(subs.end(),
                std::make_move_iterator(party_cache_subs.begin()),
                std::make_move_iterator(party_cache_subs.end()));

    // --- Account contact information ---
    auto aci_subs = register_account_contact_information_handlers(nats, ctx, signer);
    subs.insert(subs.end(),
                std::make_move_iterator(aci_subs.begin()),
                std::make_move_iterator(aci_subs.end()));

    // --- Run grants ---
    // Reads only on the wire: IAM's own create, revoke and exchange operations
    // write the table after their checks. The exchange is the one that mints a
    // run token, so the handler is given the signer.
    for (auto& sub : register_run_grant_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    auto rgh = std::make_shared<run_grant_operations_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        create_run_grant_request::nats_subject, qg, [rgh](ores::nats::message msg) {
            rgh->create(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        revoke_run_grant_request::nats_subject, qg, [rgh](ores::nats::message msg) {
            rgh->revoke(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        exchange_run_grant_request::nats_subject, qg, [rgh](ores::nats::message msg) {
            rgh->exchange(std::move(msg));
        }));

    // --- Agent grants and keys ---
    // Reads only on the wire: IAM's own operations write both tables after
    // their checks. The exchange mints an LLM agent's token, so the handler is
    // given the signer.
    for (auto& sub : register_agent_grant_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_agent_key_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    auto agh = std::make_shared<agent_grant_operations_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        create_agent_grant_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->create_grant(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        create_agent_key_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->create_key(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        revoke_agent_grant_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->revoke_grant(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        revoke_agent_key_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->revoke_key(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_own_agent_grants_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->list_own(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_every_agent_grant_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->list_every(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        list_own_agent_activity_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->list_activity(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        get_agent_held_write_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->get_held_write(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        issue_agent_replay_token_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->issue_replay_token(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        exchange_agent_key_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->exchange(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        rotate_agent_key_request::nats_subject, qg, [agh](ores::nats::message msg) {
            agh->rotate(std::move(msg));
        }));

    // --- Storage capabilities ---
    // A service that dispatches work asks for the object-scoped token a worker
    // node presents to storage. It is the one operation that signs with the
    // key IAM already publishes, so the handler is given the signer.
    auto sch = std::make_shared<storage_capability_handler>(nats, ctx, signer);
    subs.push_back(nats.queue_subscribe(
        mint_storage_capability_request::nats_subject, qg, [sch](ores::nats::message msg) {
            sch->mint(std::move(msg));
        }));

    // --- Seed profiles, their steps and their parameters ---
    // Provisioning reads a profile, its ordered step kinds and its form
    // schema before the tenant it creates exists, so all three resources
    // answer on their own derived subjects.
    for (auto& sub : register_seed_profile_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_seed_profile_step_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_seed_profile_parameter_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));

    // --- Role requests ---
    // The detail of an iam.role_grant approval request is generated; asking
    // for roles is an operation that raises the request in the inbox as the
    // person and records the detail.
    for (auto& sub : register_role_grant_request_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    for (auto& sub : register_role_grant_request_role_handlers(nats, ctx, signer))
        subs.push_back(std::move(sub));
    {
        auto role_requests = std::make_shared<role_request_handler>(nats, ctx, signer);
        subs.push_back(nats.queue_subscribe(
            ask_for_roles_request::nats_subject, qg, [role_requests](ores::nats::message msg) {
                role_requests->ask(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            get_request_roles_request::nats_subject, qg, [role_requests](ores::nats::message msg) {
                role_requests->get_roles(std::move(msg));
            }));
    }

    // --- Publish-from-DQ workflow step handlers ---
    {
        auto h = std::make_shared<publish_from_dq_handler>(nats, ctx);
        // The subjects are the protocol's own. The DQ artefact-type rows that
        // publish onto them carry the same strings in SQL, so a subscription
        // that falls behind the model is a compile-time name, not a literal a
        // reviewer has to compare against a table.
        static constexpr std::array publish_subjects{
            publish_accounts_from_dq_request::nats_subject,
            publish_account_contact_informations_from_dq_request::nats_subject,
        };
        ores::service::messaging::step_routes routes{"from_dq"};
        for (const auto subject : publish_subjects)
            routes.on(subject,
                      [h](ores::nats::delivery delivery) { h->handle(std::move(delivery)); });
        subs.push_back(ores::service::messaging::serve_step_commands(nats, qg, routes));
    }

    // ----------------------------------------------------------------
    // Generic history.v1.get subject. The registrar resolves each
    // request into a scoped context exactly like every other subject
    // (make_request_context), so a provider sees the same
    // tenant/party/roles visibility any other handler in
    // this file would. Providers are keyed by entity_type, which is a
    // domain type's entity_type_of(), so one subject serves every
    // entity in this component.
    // ----------------------------------------------------------------
    {
        auto& hist_registry = history_registry();
        // Per-entity history providers (generated by the
        // history-provider-registrar facet).
        register_account_contact_information_history_provider(hist_registry);
        register_role_grant_request_role_history_provider(hist_registry);
        register_account_history_provider(hist_registry);
        register_account_party_history_provider(hist_registry);
        register_account_role_history_provider(hist_registry);
        register_role_permission_history_provider(hist_registry);
        register_account_credential_history_provider(hist_registry);
        register_role_grant_request_history_provider(hist_registry);
        register_account_type_history_provider(hist_registry);
        register_role_history_provider(hist_registry);
        register_run_grant_history_provider(hist_registry);
        register_seed_profile_history_provider(hist_registry);
        register_seed_profile_parameter_history_provider(hist_registry);
        register_seed_profile_step_history_provider(hist_registry);
        register_tenant_history_provider(hist_registry);
        register_tenant_status_history_provider(hist_registry);
        register_tenant_type_history_provider(hist_registry);

        subs.push_back(ores::history::messaging::register_history_handlers(
            nats, hist_registry, "iam", qg, ctx, signer));
    }

    return subs;
}

} // namespace ores::iam::messaging
