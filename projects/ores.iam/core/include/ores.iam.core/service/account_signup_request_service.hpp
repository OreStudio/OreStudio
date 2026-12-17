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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_service.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_IAM_CORE_SERVICE_ACCOUNT_SIGNUP_REQUEST_SERVICE_HPP
#define ORES_IAM_CORE_SERVICE_ACCOUNT_SIGNUP_REQUEST_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.iam.api/domain/account_signup_request.hpp"
#include "ores.iam.api/messaging/account_signup_request_protocol.hpp"
#include "ores.iam.core/export.hpp"
#include "ores.iam.core/repository/account_signup_request_repository.hpp"
#include "ores.logging/logger.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::iam::service {

/**
 * @brief Service for managing account sign-up requests.
 *
 * Provides a higher-level interface for account sign-up request operations,
 * wrapping the underlying repository.
 */
class ORES_IAM_CORE_EXPORT account_signup_request_service {
private:
    inline static std::string_view logger_name = "ores.iam.service.account_signup_request_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a account_signup_request_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit account_signup_request_service(const context& ctx);

    /**
     * @brief The protocol operations, one method per subject.
     *
     * A method takes the canonical request and answers its response, so the
     * handler that serves the subject decodes, calls and replies without
     * deciding anything. The result a caller reads -- missing, conflicting,
     * denied -- is filled here, where the storage call that decided it is
     * made, rather than being inferred from an exception.
     */
    /**@{*/
    ::ores::iam::messaging::list_account_signup_requests_response list_account_signup_requests(
        const ::ores::iam::messaging::list_account_signup_requests_request& request);
    ::ores::iam::messaging::get_account_signup_request_response get_account_signup_request(
        const ::ores::iam::messaging::get_account_signup_request_request& request);
    ::ores::iam::messaging::get_many_account_signup_requests_response
    get_many_account_signup_requests(
        const ::ores::iam::messaging::get_many_account_signup_requests_request& request);
    ::ores::iam::messaging::put_account_signup_request_response put_account_signup_request(
        const ::ores::iam::messaging::put_account_signup_request_request& request);
    ::ores::iam::messaging::put_many_account_signup_requests_response
    put_many_account_signup_requests(
        const ::ores::iam::messaging::put_many_account_signup_requests_request& request);
    ::ores::iam::messaging::delete_account_signup_request_response delete_account_signup_request(
        const ::ores::iam::messaging::delete_account_signup_request_request& request);
    ::ores::iam::messaging::delete_many_account_signup_requests_response
    delete_many_account_signup_requests(
        const ::ores::iam::messaging::delete_many_account_signup_requests_request& request);
    ::ores::iam::messaging::list_by_account_id_account_signup_requests_response
    list_by_account_id_account_signup_requests(
        const ::ores::iam::messaging::list_by_account_id_account_signup_requests_request& request);
    ::ores::iam::messaging::list_account_signup_request_versions_response
    list_account_signup_request_versions(
        const ::ores::iam::messaging::list_account_signup_request_versions_request& request);
    ::ores::iam::messaging::get_account_signup_request_version_response
    get_account_signup_request_version(
        const ::ores::iam::messaging::get_account_signup_request_version_request& request);
    /**@}*/

    /**
     * @brief Lists account sign-up requests with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of account sign-up requests for the requested page.
     */
    std::vector<domain::account_signup_request> list_account_signup_requests(std::uint32_t offset,
                                                                             std::uint32_t limit);

    /**
     * @brief Gets the total count of active account sign-up requests.
     *
     * @return Total number of active account sign-up requests.
     */
    std::uint32_t count_account_signup_requests();


    /**
     * @brief Lists account sign-up requests filtered by account_id, with pagination.
     *
     * @param account_id The account_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching account sign-up requests for the requested page.
     */
    std::vector<domain::account_signup_request> list_account_signup_requests_by_account_id(
        const std::string& account_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active account sign-up requests filtered by account_id.
     *
     * @param account_id The account_id to filter by.
     * @return Total number of matching account sign-up requests.
     */
    std::uint32_t count_account_signup_requests_by_account_id(const std::string& account_id);


    /**
     * @brief Retrieves a single account sign-up request as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The account sign-up request at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::account_signup_request>
    get_account_signup_request_at_version(const boost::uuids::uuid& request_id,
                                          std::uint32_t version);

    /**
     * @brief Retrieves a single account sign-up request by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The account sign-up request if found, std::nullopt otherwise.
     */
    std::optional<domain::account_signup_request>
    get_account_signup_request(const boost::uuids::uuid& request_id);

    /**
     * @brief Retrieves a batch of account sign-up requests by primary key.
     */
    std::vector<domain::account_signup_request>
    get_account_signup_requests(const std::vector<std::string>& request_ids);

    /**
     * @brief Saves a account sign-up request (creates or updates).
     *
     * @param account_signup_request The account sign-up request to save.
     * @throws std::exception on failure.
     */
    void save_account_signup_request(const domain::account_signup_request& account_signup_request);

    /**
     * @brief Saves a batch of account sign-up requests.
     *
     * @param account_signup_requests The account sign-up requests to save.
     * @throws std::exception on failure.
     */
    void save_account_signup_requests(
        const std::vector<domain::account_signup_request>& account_signup_requests);

    /**
     * @brief Deletes a account sign-up request by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_account_signup_request(const boost::uuids::uuid& request_id);

    /**
     * @brief Deletes account sign-up requests by their primary keys.
     */
    void delete_account_signup_requests(const std::vector<std::string>& request_ids);

    /**
     * @brief Retrieves all historical versions of a account sign-up request.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::account_signup_request>
    get_account_signup_request_history(const std::string& request_id);

private:
    context ctx_;
    repository::account_signup_request_repository repo_;

    /**
     * @brief Checks one change against the row it names, and stamps it.
     *
     * A single write and a batch state the same claim, so the check, the
     * server-derived provenance and the version the store must match are one
     * decision made in one place. A batch that made the decision per element
     * would eventually make it differently from the single write.
     *
     * The caller reads the current row, so a batch reads every row it names
     * in one query rather than one query per change.
     *
     * @param change The change as the caller stated it.
     * @param intent The reason and commentary the caller gave.
     * @param current The row the change names as it is now, or empty.
     * @param out The stamped domain object, written only when the result is ok.
     * @return ok, or why the change was refused.
     */
    ores::utility::domain::result
    prepare_change(const ::ores::iam::messaging::account_signup_request_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::account_signup_request>& current,
                   domain::account_signup_request& out);
};

}

#endif
