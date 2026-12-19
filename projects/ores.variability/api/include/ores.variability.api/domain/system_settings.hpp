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
#ifndef ORES_VARIABILITY_DOMAIN_SYSTEM_SETTINGS_HPP
#define ORES_VARIABILITY_DOMAIN_SYSTEM_SETTINGS_HPP

#include <array>
#include <stdexcept>
#include <string_view>

namespace ores::variability::domain {

/**
 * @brief Metadata for a well-known system setting.
 *
 * The registry drives: compile-time defaults (returned by service when a
 * setting is absent from the DB), the populate SQL seed script, and the UI
 * description column.
 */
struct system_setting_definition {
    std::string_view name;
    std::string_view data_type; // "boolean" | "integer" | "string" | "json"
    std::string_view default_value;
    std::string_view description;
    /// One value for the whole system, which the system tenant holds. A row of another tenant
    /// or of a party is never read.
    bool system_wide = false;
};

/**
 * @brief Compile-time registry of all well-known system settings.
 *
 * Modules add their settings here. JWT-related settings are added in the
 * JWT token refresh plan PR.
 */
inline constexpr std::array system_setting_definitions = {
    system_setting_definition{.name = "system.bootstrap_mode",
                              .data_type = "boolean",
                              .default_value = "true",
                              .description = "Indicates whether the system is in bootstrap mode "
                                             "(waiting for initial admin account)."},
    system_setting_definition{.name = "system.user_signups",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description = "Controls whether user self-registration is allowed."},
    system_setting_definition{
        .name = "system.signup_requires_authorization",
        .data_type = "boolean",
        .default_value = "false",
        .description = "Controls whether a new sign-up waits for an administrator: when "
                       "enabled, a registration that needs a decision leaves the account "
                       "pending and raises an approval request, and the account cannot "
                       "sign in until somebody decides it."},
    system_setting_definition{.name = "system.disable_password_validation",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description = "When enabled, disables strict password validation. "
                                             "FOR TESTING/DEVELOPMENT ONLY."},
    system_setting_definition{.name = "system.synthetic_data_generation",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description = "Enables synthetic test data generation in the UI. "
                                             "FOR TESTING/DEVELOPMENT ONLY."},
    // -------------------------------------------------------------------------
    // Onboarding completion flags — written by the system/tenant/party
    // provisioner wizards on completion, checked with a direct DB read
    // (never a cache) so they are immune to cache-staleness. Independent of
    // the entity's own domain status (party.status, tenant.status): these
    // track "has this wizard run", not "is this entity active".
    // -------------------------------------------------------------------------
    // The system provisioner wizard's completion flag. It is seeded in the
    // system tenant's scope and written there by the complete_system_onboarding
    // operation, whose caller's tenant the validated token states.
    system_setting_definition{.name = "onboarding.system",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description = "Whether the system provisioner wizard has completed. "
                                             "System-tenant-scoped."},
    system_setting_definition{.name = "onboarding.tenant",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description =
                                  "Whether the tenant provisioner wizard has completed for "
                                  "this tenant. Tenant-scoped (system party)."},
    system_setting_definition{.name = "onboarding.party",
                              .data_type = "boolean",
                              .default_value = "false",
                              .description =
                                  "Whether the party provisioner wizard has completed for this "
                                  "party. Party-scoped — replaces the party.status == Inactive "
                                  "check (which was cache-dependent and conflated wizard "
                                  "completion with the party's own domain status)."},
    // -------------------------------------------------------------------------
    // IAM token lifetime settings
    // -------------------------------------------------------------------------
    system_setting_definition{.name = "iam.token.access_lifetime_seconds",
                              .data_type = "integer",
                              .default_value = "1800",
                              .description =
                                  "Lifetime in seconds of every issued JWT access token. "
                                  "Default is 1800 (30 minutes)."},
    system_setting_definition{.name = "iam.token.party_selection_lifetime_seconds",
                              .data_type = "integer",
                              .default_value = "300",
                              .description =
                                  "Lifetime in seconds of the short-lived party-selection "
                                  "step token. Default is 300 (5 minutes)."},
    system_setting_definition{
        .name = "iam.token.max_session_seconds",
        .data_type = "integer",
        .default_value = "28800",
        .description =
            "Hard ceiling in seconds after which a session must "
            "re-authenticate regardless of refresh activity. Default is 28800 (8 hours)."},
    system_setting_definition{.name = "iam.token.refresh_threshold_pct",
                              .data_type = "integer",
                              .default_value = "80",
                              .description =
                                  "Percentage of token lifetime at which the client "
                                  "proactively requests a token refresh. Default is 80 (80%)."},
    system_setting_definition{.name = "reporting.device",
                              .data_type = "string",
                              .default_value = "cpu",
                              .description =
                                  "The device every report prices on: cpu, gpu_double or "
                                  "gpu_single. Default is cpu.",
                              .system_wide = true}};

/**
 * @brief Looks up a setting definition by name.
 *
 * @throws std::out_of_range if name is not registered.
 */
[[nodiscard]] inline const system_setting_definition&
get_setting_definition(std::string_view name) {
    for (const auto& def : system_setting_definitions) {
        if (def.name == name)
            return def;
    }
    throw std::out_of_range(std::string("System setting definition not found: ") +
                            std::string(name));
}

/**
 * @brief Returns the default value for a registered setting name.
 *
 * @throws std::out_of_range if name is not registered.
 */
[[nodiscard]] inline std::string_view get_setting_default(std::string_view name) {
    return get_setting_definition(name).default_value;
}

}

#endif
