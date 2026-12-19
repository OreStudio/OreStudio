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
#ifndef ORES_VARIABILITY_MESSAGING_OPERATIONS_HANDLER_HPP
#define ORES_VARIABILITY_MESSAGING_OPERATIONS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.dq.api/domain/change_reason_constants.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "ores.variability.api/domain/system_settings.hpp"
#include "ores.variability.api/messaging/operations_protocol.hpp"
#include "ores.variability.core/repository/system_setting_repository.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <algorithm>
#include <optional>
#include <string>
#include <utility>

namespace ores::variability::messaging {

namespace {
inline auto& operations_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.variability.messaging.operations_handler");
    return instance;
}
} // namespace

/**
 * @brief Serves the component's own operations, which are not entity verbs.
 *
 * None of these is a write of one setting. Clearing bootstrap mode ends a
 * tenant's bootstrap window by changing two settings at once, completing a
 * party's onboarding names a party that is not the caller's own, and completing
 * system onboarding records a platform milestone that loads the interface after
 * the wizard. None can be an ordinary entity write, so all are domain
 * operations and all live in the reserved =ops= namespace.
 *
 * None checks a permission, deliberately. Clearing bootstrap mode has to work
 * for the tenant that is activating whether or not the activating account holds
 * the permission an ordinary settings write needs, and the other two have the
 * same trust model. Authentication is still required: the tenant comes from the
 * validated token below and never from the request, so an operation can only
 * ever affect a party inside the caller's own tenant.
 */
class operations_handler {
public:
    operations_handler(ores::nats::service::client& nats,
                       const ores::database::context& ctx,
                       std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void clear_bootstrap_mode(ores::nats::message msg) {
        using namespace ores::logging;
        ORES_LOG_SEV(operations_handler_lg(), debug) << "Handling " << msg.subject;

        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            ores::service::messaging::error_reply(nats_, msg, ctx_expected.error());
            return;
        }

        const auto& ctx = *ctx_expected;
        try {
            service::system_settings_service svc(ctx, ctx.tenant_id().to_string());
            svc.refresh();
            svc.set_bootstrap_mode(
                false,
                ctx.service_account(),
                std::string(ores::dq::domain::change_reason_constants::codes::new_record),
                "Bootstrap mode cleared on tenant activation");
            // The tenant's onboarding flag rides the same activation event:
            // same scope, same trust model, same caller.
            svc.set_onboarding_tenant_complete(
                true,
                ctx.service_account(),
                std::string(ores::dq::domain::change_reason_constants::codes::new_record),
                "Tenant onboarding completed on tenant activation");
            ores::service::messaging::reply(nats_, msg, clear_bootstrap_mode_response{});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(operations_handler_lg(), error) << msg.subject << " failed: " << e.what();
            clear_bootstrap_mode_response resp;
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "operation_failed";
            resp.result.message = e.what();
            ores::service::messaging::reply(nats_, msg, resp);
        }
    }

    void complete_system_onboarding(ores::nats::message msg) {
        using namespace ores::logging;
        ORES_LOG_SEV(operations_handler_lg(), debug) << "Handling " << msg.subject;

        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            ores::service::messaging::error_reply(nats_, msg, ctx_expected.error());
            return;
        }

        const auto& ctx = *ctx_expected;
        try {
            service::system_settings_service svc(ctx, ctx.tenant_id().to_string());
            svc.refresh();
            svc.set_onboarding_system_complete(
                true,
                ctx.service_account(),
                std::string(ores::dq::domain::change_reason_constants::codes::new_record),
                "System onboarding completed on system provisioner wizard completion");
            ores::service::messaging::reply(nats_, msg, complete_system_onboarding_response{});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(operations_handler_lg(), error) << msg.subject << " failed: " << e.what();
            complete_system_onboarding_response resp;
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "operation_failed";
            resp.result.message = e.what();
            ores::service::messaging::reply(nats_, msg, resp);
        }
    }

    void complete_party_onboarding(ores::nats::message msg) {
        using namespace ores::logging;
        ORES_LOG_SEV(operations_handler_lg(), debug) << "Handling " << msg.subject;

        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            ores::service::messaging::error_reply(nats_, msg, ctx_expected.error());
            return;
        }

        auto req = ores::service::messaging::decode<complete_party_onboarding_request>(msg);
        if (!req) {
            ORES_LOG_SEV(operations_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        const auto& ctx = *ctx_expected;
        try {
            service::system_settings_service svc(
                ctx, ctx.tenant_id().to_string(), boost::uuids::to_string(req->party_id));
            svc.refresh();
            svc.set_onboarding_party_complete(
                true,
                ctx.service_account(),
                std::string(ores::dq::domain::change_reason_constants::codes::new_record),
                "Party onboarding completed on party activation");
            ores::service::messaging::reply(nats_, msg, complete_party_onboarding_response{});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(operations_handler_lg(), error) << msg.subject << " failed: " << e.what();
            complete_party_onboarding_response resp;
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "operation_failed";
            resp.result.message = e.what();
            ores::service::messaging::reply(nats_, msg, resp);
        }
    }

    /**
     * @brief Reads one setting by the name it is known by.
     *
     * A component reads the installation's configuration over the wire rather
     * than reaching into this component's tables. A setting that is not there
     * is =missing= and not an error: the caller decides whether it can proceed
     * without one.
     */
    void get_setting(ores::nats::message msg) {
        using namespace ores::logging;
        ORES_LOG_SEV(operations_handler_lg(), debug) << "Handling " << msg.subject;

        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            ores::service::messaging::error_reply(nats_, msg, ctx_expected.error());
            return;
        }

        auto req = ores::service::messaging::decode<get_setting_request>(msg);
        if (!req) {
            ORES_LOG_SEV(operations_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        const auto& ctx = *ctx_expected;
        if (!ores::service::messaging::has_permission(ctx, "variability::system_settings:read")) {
            get_setting_response resp;
            resp.result.outcome = ores::utility::domain::outcome::denied;
            resp.result.code = "permission_denied";
            resp.result.message =
                "Reading a system setting needs variability::system_settings:read.";
            ores::service::messaging::reply(nats_, msg, resp);
            return;
        }
        try {
            get_setting_response resp;
            const auto found = setting_in_scope(ctx, req->name);
            if (!found) {
                resp.result.outcome = ores::utility::domain::outcome::missing;
                resp.result.code = "no_such_setting";
                resp.result.message = "No setting is named " + req->name + ".";
            } else {
                resp.result.outcome = ores::utility::domain::outcome::ok;
                resp.value = found->value;
                resp.data_type = found->data_type;
            }
            ores::service::messaging::reply(nats_, msg, resp);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(operations_handler_lg(), error) << msg.subject << " failed: " << e.what();
            get_setting_response resp;
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "operation_failed";
            resp.result.message = e.what();
            ores::service::messaging::reply(nats_, msg, resp);
        }
    }

    /**
     * @brief Gives a setting of the whole system its value.
     *
     * The row is found by its name, so a second switch replaces the first.
     */
    void set_system_setting(ores::nats::message msg) {
        using namespace ores::logging;
        ORES_LOG_SEV(operations_handler_lg(), debug) << "Handling " << msg.subject;

        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            ores::service::messaging::error_reply(nats_, msg, ctx_expected.error());
            return;
        }

        auto req = ores::service::messaging::decode<set_system_setting_request>(msg);
        if (!req) {
            ORES_LOG_SEV(operations_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        const auto& ctx = *ctx_expected;
        set_system_setting_response resp;
        if (!ores::service::messaging::has_permission(ctx, "variability::system_settings:write") ||
            !ctx.tenant_id().is_system()) {
            resp.result.outcome = ores::utility::domain::outcome::denied;
            resp.result.code = "permission_denied";
            resp.result.message = "Only an administrator of the system may switch a setting of the "
                                  "whole system.";
            ores::service::messaging::reply(nats_, msg, resp);
            return;
        }
        if (!is_system_wide(req->name)) {
            resp.result.outcome = ores::utility::domain::outcome::invalid;
            resp.result.code = "not_a_system_wide_setting";
            resp.result.message = "No setting of the whole system is named " + req->name + ".";
            ores::service::messaging::reply(nats_, msg, resp);
            return;
        }
        try {
            service::system_settings_service svc(ctx, ctx.tenant_id().to_string());
            namespace codes = ores::dq::domain::change_reason_constants::codes;
            const auto rows = svc.get_all();
            const bool replaces =
                std::ranges::any_of(rows, [&](const auto& row) { return row.name == req->name; });
            svc.set_value(req->name,
                          req->value,
                          ctx.actor().empty() ? ctx.service_account() : ctx.actor(),
                          replaces ? codes::non_material_update : codes::new_record,
                          "Setting of the system changed");
        } catch (const std::exception& e) {
            ORES_LOG_SEV(operations_handler_lg(), error) << msg.subject << " failed: " << e.what();
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "operation_failed";
            resp.result.message = e.what();
        }
        ores::service::messaging::reply(nats_, msg, resp);
    }

private:
    static bool is_system_wide(const std::string& name) {
        const auto& all = domain::system_setting_definitions;
        const auto found = std::ranges::find(all, name, &domain::system_setting_definition::name);
        return found != all.end() && found->system_wide;
    }

    static std::optional<domain::system_setting>
    setting_in_scope(const ores::database::context& ctx, const std::string& name) {
        if (!is_system_wide(name)) {
            repository::system_setting_repository repo;
            auto rows = repo.read_latest_by_name(ctx, name);
            return rows.empty() ? std::nullopt : std::optional{std::move(rows.front())};
        }
        service::system_settings_service settings(
            ctx, ores::utility::uuid::tenant_id::system().to_string());
        for (auto& row : settings.get_all())
            if (row.name == name)
                return std::move(row);
        return std::nullopt;
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

} // namespace ores::variability::messaging

#endif
