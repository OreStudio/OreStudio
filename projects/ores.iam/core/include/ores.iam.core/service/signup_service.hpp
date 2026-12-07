/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#ifndef ORES_IAM_SERVICE_SIGNUP_SERVICE_HPP
#define ORES_IAM_SERVICE_SIGNUP_SERVICE_HPP

#include "ores.iam.api/domain/account.hpp"
#include "ores.iam.api/domain/account_credential.hpp"
#include "ores.iam.core/export.hpp"
#include "ores.iam.core/repository/account_credential_repository.hpp"
#include "ores.iam.core/repository/account_party_repository.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/login_info_repository.hpp"
#include "ores.iam.core/service/authorization_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.utility/serialization/error_code.hpp"
#include "ores.utility/uuid/uuid_v7_generator.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <boost/uuid/uuid.hpp>
#include <expected>
#include <memory>
#include <optional>
#include <string>

namespace ores::iam::service {

/**
 * @brief Result of a signup operation.
 */
struct signup_result {
    bool success = false;
    std::string error_message;
    ores::utility::serialization::error_code error_code =
        ores::utility::serialization::error_code::none;
    boost::uuids::uuid account_id;
    std::string username;
    /** @brief The state the account was created in: @c active or @c pending. */
    std::string account_status;
    /** @brief The party the account received, when the tenant nominated one. */
    std::optional<boost::uuids::uuid> party_id;
    /** @brief The role the account received, when the tenant nominated one. */
    std::optional<boost::uuids::uuid> role_id;
};

/**
 * @brief Where a registration lands: the tenant's nominated party and role.
 *
 * The tenant itself travels in the database context the service is
 * constructed with, so the two nominations are all this carries. A tenant
 * that nominates no party still admits a registration: the account is created
 * pending and waits for an administrator. A tenant that nominates no role
 * does not, because an account that holds nothing is not an account somebody
 * can use.
 */
struct signup_destination {
    std::optional<boost::uuids::uuid> party_id;
    std::optional<boost::uuids::uuid> role_id;
};

/**
 * @brief Service for user self-registration (signup).
 *
 * This service handles the signup workflow, allowing users to create their
 * own accounts when self-registration is enabled via the system.user_signups
 * system setting.
 *
 * The service validates:
 * - System settings (signup enabled, authorization not required)
 * - Username uniqueness
 * - Email uniqueness and format
 * - Password policy compliance
 */
class ORES_IAM_CORE_EXPORT signup_service {
private:
    inline static std::string_view logger_name = "ores.iam.service.signup_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a signup_service.
     *
     * @param ctx The database context for repository access.
     * @param system_flags Shared system settings service for settings access.
     * @param auth_service Shared authorization service for role assignment.
     */
    signup_service(const database::context& ctx,
                   std::shared_ptr<variability::service::system_settings_service> system_flags,
                   std::shared_ptr<authorization_service> auth_service);

    /**
     * @brief Registers a new user account.
     *
     * This method performs the full signup workflow:
     * 1. Checks if signups are enabled (system.user_signups flag)
     * 2. Checks if authorization is required (fails if enabled - not implemented)
     * 3. Validates username uniqueness
     * 4. Validates email format and uniqueness
     * 5. Validates password against policy
     * 6. Creates the account in the tenant its context names, active when the
     *    destination nominates a party and pending when it does not
     * 7. Grants the destination's role and, when nominated, the association
     *
     * @param username The desired username (must be unique)
     * @param email The user's email address (must be unique and valid format)
     * @param password The password (must meet policy requirements)
     * @param destination The tenant's nominated party and role
     * @return signup_result with success status and account details or error info
     */
    signup_result register_user(const std::string& username,
                                const std::string& email,
                                const std::string& password,
                                const signup_destination& destination);

    /**
     * @brief Registers the account a provider's proof names, for the first time.
     *
     * A person who signs in through a provider for the first time is not refused
     * because ORE has never seen them: the deployment's policy decides, exactly
     * as it decides for the form. The identity is the pair of issuer and subject
     * and never the address, so a subject ORE has never seen registers even when
     * the address already has an account here — and that case refuses, because
     * attaching to the account that holds the address is the act this door
     * forbids, and a second account with the address would collide with it.
     *
     * The account and its link are written through the context the caller
     * supplies, so a caller that opens one unit of work writes them as one act
     * and a failure between them leaves neither. The account holds no password
     * credential at all: a provider is its way in, and absence of the row is the
     * account saying it has no password.
     *
     * @param issuer The provider's issuer, as the ID token stated it.
     * @param subject The provider's own identifier for the person.
     * @param identity_provider_id The provider row the link was made through.
     * @param email The address the provider stated and verified.
     * @param destination The tenant's nominated party and role.
     * @param actor Who the act is recorded as. The account does not exist yet,
     * so it cannot be the author of its own row: the caller records the act as
     * the service acting for the person.
     * @param signups_enabled Whether the deployment accepts registrations at
     * all. The caller reads the setting because it is a read this service is
     * not the only writer of, and the decision stays here so a suite can drive
     * it without a database that states one.
     * @param waits_for_approval Whether the deployment approves new accounts by
     * hand, which creates the account pending rather than refusing it.
     * @param full_name The name the provider stated for the person, recorded
     * as the account's full name. Empty when the provider stated none.
     * @return signup_result with the account's details, or why it was refused.
     * A pair that already has a link answers the account it names and writes
     * nothing, so a callback that arrives twice registers one account.
     */
    signup_result register_external_user(const std::string& issuer,
                                         const std::string& subject,
                                         const boost::uuids::uuid& identity_provider_id,
                                         const std::string& email,
                                         const signup_destination& destination,
                                         const std::string& actor,
                                         bool signups_enabled,
                                         bool waits_for_approval,
                                         const std::string& full_name = {});

    /**
     * @brief Checks if signups are currently enabled.
     *
     * @return true if the system.user_signups flag is enabled
     */
    bool is_signup_enabled() const;

private:
    repository::account_repository account_repo_;
    repository::account_credential_repository credential_repo_;
    repository::login_info_repository login_info_repo_;
    database::context ctx_;
    std::shared_ptr<variability::service::system_settings_service> system_flags_;
    std::shared_ptr<authorization_service> auth_service_;
    utility::uuid::uuid_v7_generator uuid_generator_;
};

}

#endif
