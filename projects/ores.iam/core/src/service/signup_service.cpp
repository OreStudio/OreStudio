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
#include "ores.iam.core/service/signup_service.hpp"
#include "ores.dq.api/domain/change_reason_constants.hpp"
#include "ores.iam.api/domain/account_party.hpp"
#include "ores.iam.api/domain/external_identity.hpp"
#include "ores.iam.core/repository/external_identity_repository.hpp"
#include "ores.security/crypto/password_hasher.hpp"
#include "ores.security/validation/email_validator.hpp"
#include "ores.security/validation/password_validator.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cctype>
#include <chrono>
#include <optional>

namespace ores::iam::service {

using namespace ores::logging;
using error_code = ores::utility::serialization::error_code;
namespace crypto = ores::security::crypto;
namespace validation = ores::security::validation;
namespace reason = ores::dq::domain::change_reason_constants;

namespace {

/**
 * @brief The username a registration derives from an address.
 *
 * The provider states an opaque subject and an address, and never a username, so
 * the local part of the address is the only friendly thing to derive one from.
 * It is made safe for a username -- lower case, and every character that is not
 * a letter, a digit, a dot, a hyphen or an underscore becomes a dot -- and a
 * local part that yields nothing falls back to =person=, because an empty
 * username is not one.
 *
 * The result is a label and not the identity, which is why a collision is
 * resolved by a suffix rather than refused: two people whose addresses derive
 * the same name both register, and the second is numbered. Which one is numbered
 * depends on the order they arrive in, so the name is theirs to change, and the
 * answer to their first sign-in states it.
 */
std::string derived_username(const std::string& email) {
    const auto at = email.find('@');
    const std::string local = at == std::string::npos ? email : email.substr(0, at);
    std::string safe;
    safe.reserve(local.size());
    for (const auto c : local) {
        const auto lower = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
        const auto kept = std::isalnum(static_cast<unsigned char>(lower)) || lower == '.' ||
                          lower == '-' || lower == '_';
        const auto mapped = kept ? lower : '.';
        /*
         * Every run of dots collapses to one, and not only the run a character
         * outside ASCII leaves behind: such a character is more than one byte,
         * so an umlaut would otherwise be two dots, and a name the person wrote
         * as "a..b" reads the same as the "a.b" it means.
         */
        if (mapped == '.' && !safe.empty() && safe.back() == '.')
            continue;
        safe.push_back(mapped);
    }
    const auto first = safe.find_first_not_of('.');
    const auto last = safe.find_last_not_of('.');
    if (first == std::string::npos)
        return std::string("person");
    return safe.substr(first, last - first + 1);
}

}


signup_service::signup_service(
    const database::context& ctx,
    std::shared_ptr<variability::service::system_settings_service> system_flags,
    std::shared_ptr<authorization_service> auth_service)
    : ctx_(ctx)
    , system_flags_(system_flags)
    , auth_service_(auth_service) {}

signup_result signup_service::register_user(const std::string& username,
                                            const std::string& email,
                                            const std::string& password,
                                            const signup_destination& destination) {

    ORES_LOG_SEV(lg(), info) << "Signup attempt for username: " << username << ", email: " << email;

    signup_result result;
    result.username = username;

    // Check if signups are enabled
    if (!system_flags_->is_user_signups_enabled()) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: signups are disabled";
        result.error_message = "User registration is currently disabled";
        result.error_code = error_code::signup_disabled;
        return result;
    }

    /*
     * A deployment that approves accounts by hand raises the approval on the
     * provider door, where the account it creates waits and the inbox decides
     * it. The form does not raise one, so it refuses rather than create an
     * account that nobody was asked about.
     */
    if (system_flags_->is_signup_requires_authorization_enabled()) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: the form does not raise an approval";
        result.error_message = "This deployment approves new accounts by hand. Sign in with a "
                               "provider to ask for one, or ask an administrator to create it.";
        result.error_code = error_code::signup_requires_authorization;
        return result;
    }

    // Validate username is not empty
    if (username.empty()) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: empty username";
        result.error_message = "Username cannot be empty";
        result.error_code = error_code::invalid_request;
        return result;
    }

    // Check username uniqueness
    auto existing_by_username = account_repo_.read_latest_by_username(ctx_, username);
    if (!existing_by_username.empty()) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: username already taken: " << username;
        result.error_message = "Username is already taken";
        result.error_code = error_code::username_taken;
        return result;
    }

    // Validate email format
    auto email_validation = validation::email_validator::validate(email);
    if (!email_validation.is_valid) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: invalid email format: " << email;
        result.error_message = email_validation.error_message;
        result.error_code = error_code::invalid_request;
        return result;
    }

    // Check email uniqueness
    auto existing_by_email = account_repo_.read_latest_by_email(ctx_, email);
    if (!existing_by_email.empty()) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: email already in use: " << email;
        result.error_message = "Email address is already registered";
        result.error_code = error_code::email_taken;
        return result;
    }

    // Validate password policy
    auto password_validation = validation::password_validator::validate(password);
    if (!password_validation.is_valid) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: weak password";
        result.error_message = password_validation.error_message;
        result.error_code = error_code::weak_password;
        return result;
    }

    /*
     * A tenant that nominates no role cannot admit a registration: the
     * account would hold nothing. The policy read refuses this before the
     * form is offered, and the service refuses it again here, because a
     * service must refuse for every caller and not only for the door.
     */
    if (!destination.role_id) {
        ORES_LOG_SEV(lg(), warn) << "Signup rejected: the tenant nominates no default role";
        result.error_message = "This deployment has not nominated a role for new accounts.";
        result.error_code = error_code::no_default_role;
        return result;
    }

    /*
     * The account's state follows the tenant's nominations. A nominated party
     * gives the account somewhere to work, so it is usable at once. No party
     * leaves it pending: the account exists, and an administrator finishes
     * setting it up. The roster finds the waiting accounts by this status.
     */
    const std::string account_status = destination.party_id ? "active" : "pending";

    // Generate account ID
    auto id = uuid_generator_();
    ORES_LOG_SEV(lg(), debug) << "Generated ID for new account: " << id;

    // Hash password
    auto password_hash = crypto::password_hasher::hash(password);

    // Create the account
    // Note: Admin privileges are now managed via RBAC role assignments
    domain::account new_account;
    new_account.version = 0;
    new_account.id = id;
    new_account.username = username;
    new_account.email = email;
    new_account.account_status = account_status;
    new_account.change_reason_code = std::string{reason::codes::new_record};
    // Self-registered: the user's own username records the author.
    new_account.modified_by = username;

    std::vector<domain::account> accounts{new_account};
    account_repo_.write(ctx_, accounts);

    // The password is the account's credential, held in its own row.
    domain::account_credential credential;
    credential.version = 0;
    credential.id = uuid_generator_();
    credential.account_id = id;
    credential.password_hash = password_hash;
    credential.modified_by = username;
    credential.change_reason_code = std::string{reason::codes::new_record};
    credential.change_commentary = "Self-registration credential";

    std::vector<domain::account_credential> credentials{credential};
    credential_repo_.write(ctx_, credentials);

    // Create login tracking entry
    domain::login_info li{.account_id = id,
                          .last_ip = {},
                          .last_attempt_ip = {},
                          .failed_logins = 0,
                          .locked = false,
                          .last_login = std::nullopt,
                          .online = false,
                          .password_reset_required = false};

    std::vector<domain::login_info> login_infos{li};
    login_info_repo_.write(ctx_, login_infos);

    // Grant the role the tenant nominated, which is the account's floor.
    auth_service_->assign_role(id, *destination.role_id, username);
    ORES_LOG_SEV(lg(), info) << "Assigned the registration default role to new account: " << id;

    // Give the account its first association, when the tenant nominated one.
    if (destination.party_id) {
        domain::account_party link;
        link.version = 0;
        link.tenant_id = ctx_.tenant_id().to_string();
        link.account_id = id;
        link.party_id = *destination.party_id;
        link.modified_by = username;
        link.performed_by = username;
        link.change_reason_code = std::string{reason::codes::new_record};
        link.change_commentary = "Self-registration association";
        repository::account_party_repository ap_repo(ctx_);
        ap_repo.write(link);
        ORES_LOG_SEV(lg(), info) << "Associated new account " << id << " with party "
                                 << boost::uuids::to_string(*destination.party_id);
    }

    ORES_LOG_SEV(lg(), info) << "Signup successful for username: " << username
                             << ", account ID: " << id << ", status: " << account_status;

    result.success = true;
    result.account_id = id;
    result.account_status = account_status;
    result.party_id = destination.party_id;
    result.role_id = destination.role_id;
    return result;
}

signup_result signup_service::register_external_user(const std::string& issuer,
                                                     const std::string& subject,
                                                     const boost::uuids::uuid& identity_provider_id,
                                                     const std::string& email,
                                                     const signup_destination& destination,
                                                     const std::string& actor,
                                                     bool signups_enabled,
                                                     bool waits_for_approval,
                                                     const std::string& full_name) {
    ORES_LOG_SEV(lg(), info) << "First sign-in through " << issuer << ", registering an account";

    signup_result result;

    /*
     * The row records who made it, and an account that does not exist yet
     * cannot be its own author. An empty actor is a caller that lost the
     * service's identity on the way here, which is a fault and not a refusal
     * of the person.
     */
    if (actor.empty()) {
        ORES_LOG_SEV(lg(), error) << "Registration through a provider refused: no actor";
        result.error_message = "The account could not be registered: the act names no author.";
        result.error_code = error_code::invalid_request;
        return result;
    }

    /*
     * A pair that already has a link has already registered, so a callback that
     * arrives twice answers the account it names and writes nothing. The read
     * runs inside the caller's transaction, and the pair's own unique index is
     * the backstop two callbacks racing each other leave.
     */
    repository::external_identity_repository links;
    for (const auto& existing : links.read_latest(ctx_)) {
        if (existing.issuer != issuer || existing.subject != subject)
            continue;
        ORES_LOG_SEV(lg(), info) << "The pair is already registered; signing in rather than "
                                    "registering again";
        result.success = true;
        result.account_id = existing.account_id;
        /*
         * The account's own state is the fact this answer can state. Its party
         * and role are not the ones the tenant nominates today: they are the
         * ones it received when it registered, and repeating the nomination
         * here would state today's answer as if it were the account's.
         */
        repository::account_repository accounts;
        const auto rows = accounts.read_latest(ctx_, boost::uuids::to_string(existing.account_id));
        if (!rows.empty()) {
            result.username = rows.front().username;
            result.account_status = rows.front().account_status;
        }
        return result;
    }

    /*
     * The door is the deployment's, and it is the same door the form asks at.
     * The service refuses it again because a service refuses for every caller
     * and not only for the one that opened it.
     */
    if (!signups_enabled) {
        ORES_LOG_SEV(lg(), warn) << "Registration through a provider refused: signups are disabled";
        result.error_message =
            "This deployment does not accept new accounts. Ask an administrator.";
        result.error_code = error_code::signup_disabled;
        return result;
    }

    auto email_validation = validation::email_validator::validate(email);
    if (!email_validation.is_valid) {
        ORES_LOG_SEV(lg(), warn)
            << "Registration through a provider refused: the address is not one: " << email;
        result.error_message = "The provider stated an address that is not one.";
        result.error_code = error_code::invalid_request;
        return result;
    }

    /*
     * The identity is the pair, and the address is not. An address that already
     * has an account here is not that person's account: attaching to it is the
     * act this door forbids, and a second account at that address would collide
     * with the first. The sentence names the way in the person does have.
     */
    const auto held = account_repo_.read_latest_by_email(ctx_, email);
    if (!held.empty()) {
        ORES_LOG_SEV(lg(), warn)
            << "Registration through a provider refused: the address already has an account";
        result.error_message =
            "That address already has an account here. Sign in with it and attach this provider "
            "account from your own settings.";
        result.error_code = error_code::email_taken;
        return result;
    }

    if (!destination.role_id) {
        ORES_LOG_SEV(lg(), warn)
            << "Registration through a provider refused: the tenant nominates no default role";
        result.error_message = "This deployment has not nominated a role for new accounts.";
        result.error_code = error_code::no_default_role;
        return result;
    }

    auto username = derived_username(email);
    for (int suffix = 2; !account_repo_.read_latest_by_username(ctx_, username).empty(); ++suffix)
        username = derived_username(email) + std::to_string(suffix);
    result.username = username;

    /*
     * A deployment that approves accounts by hand does not refuse the person:
     * the account exists and waits, which is a state the screen states and the
     * sign-in refuses with its own code. A tenant that nominates no party leaves
     * the account waiting the same way, because it has nowhere to work.
     */
    const std::string account_status =
        (waits_for_approval || !destination.party_id) ? "pending" : "active";

    const auto id = uuid_generator_();
    const auto now = std::chrono::system_clock::now();

    domain::account new_account;
    new_account.version = 0;
    new_account.id = id;
    new_account.username = username;
    new_account.email = email;
    if (!full_name.empty())
        new_account.full_name = full_name;
    new_account.account_status = account_status;
    new_account.change_reason_code = std::string{reason::codes::new_record};
    new_account.change_commentary = "Registered through " + issuer;
    // The act is the caller's on the person's behalf: the account does not
    // exist yet, so it cannot be the actor that created itself.
    new_account.modified_by = actor;
    new_account.performed_by = actor;

    std::vector<domain::account> accounts{new_account};
    account_repo_.write(ctx_, accounts);

    // No credential row: the provider is this account's way in, and no password
    // is one nobody set.
    domain::login_info tracking{.account_id = id,
                                .last_ip = {},
                                .last_attempt_ip = {},
                                .failed_logins = 0,
                                .locked = false,
                                .last_login = std::nullopt,
                                .online = false,
                                .password_reset_required = false};
    std::vector<domain::login_info> tracks{tracking};
    login_info_repo_.write(ctx_, tracks);

    auth_service_->assign_role(id, *destination.role_id, actor);

    if (destination.party_id) {
        domain::account_party link;
        link.version = 0;
        link.tenant_id = ctx_.tenant_id().to_string();
        link.account_id = id;
        link.party_id = *destination.party_id;
        link.modified_by = actor;
        link.performed_by = actor;
        link.change_reason_code = std::string{reason::codes::new_record};
        link.change_commentary = "Registration through " + issuer;
        repository::account_party_repository parties(ctx_);
        parties.write(link);
    }

    domain::external_identity identity;
    identity.version = 0;
    identity.id = uuid_generator_();
    identity.tenant_id = ctx_.tenant_id();
    identity.issuer = issuer;
    identity.subject = subject;
    identity.account_id = id;
    identity.identity_provider_id = identity_provider_id;
    identity.email = email;
    identity.email_verified = true;
    identity.linked_at = now;
    identity.modified_by = actor;
    identity.performed_by = actor;
    identity.change_reason_code = std::string{reason::codes::new_record};
    identity.change_commentary = "The account registered through the provider";
    links.write(ctx_, identity);

    ORES_LOG_SEV(lg(), info) << "Registered " << username << " through " << issuer << " in state "
                             << account_status;

    result.success = true;
    result.account_id = id;
    result.account_status = account_status;
    result.party_id = destination.party_id;
    result.role_id = destination.role_id;
    return result;
}

bool signup_service::is_signup_enabled() const {
    return system_flags_->is_user_signups_enabled();
}

}
