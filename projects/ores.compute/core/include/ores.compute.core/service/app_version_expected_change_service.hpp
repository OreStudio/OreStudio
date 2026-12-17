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
#ifndef ORES_COMPUTE_CORE_SERVICE_APP_VERSION_EXPECTED_CHANGE_SERVICE_HPP
#define ORES_COMPUTE_CORE_SERVICE_APP_VERSION_EXPECTED_CHANGE_SERVICE_HPP

#include "ores.compute.api/domain/app_version_expected_change.hpp"
#include "ores.compute.api/messaging/app_version_expected_change_protocol.hpp"
#include "ores.compute.core/export.hpp"
#include "ores.compute.core/repository/app_version_expected_change_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::compute::service {

/**
 * @brief Service for managing expected changes.
 *
 * Provides a higher-level interface for expected change operations,
 * wrapping the underlying repository.
 */
class ORES_COMPUTE_CORE_EXPORT app_version_expected_change_service {
private:
    inline static std::string_view logger_name =
        "ores.compute.service.app_version_expected_change_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a app_version_expected_change_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit app_version_expected_change_service(const context& ctx);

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
    ::ores::compute::messaging::list_app_version_expected_changes_response
    list_app_version_expected_changes(
        const ::ores::compute::messaging::list_app_version_expected_changes_request& request);
    ::ores::compute::messaging::get_app_version_expected_change_response
    get_app_version_expected_change(
        const ::ores::compute::messaging::get_app_version_expected_change_request& request);
    ::ores::compute::messaging::get_many_app_version_expected_changes_response
    get_many_app_version_expected_changes(
        const ::ores::compute::messaging::get_many_app_version_expected_changes_request& request);
    ::ores::compute::messaging::put_app_version_expected_change_response
    put_app_version_expected_change(
        const ::ores::compute::messaging::put_app_version_expected_change_request& request);
    ::ores::compute::messaging::put_many_app_version_expected_changes_response
    put_many_app_version_expected_changes(
        const ::ores::compute::messaging::put_many_app_version_expected_changes_request& request);
    ::ores::compute::messaging::delete_app_version_expected_change_response
    delete_app_version_expected_change(
        const ::ores::compute::messaging::delete_app_version_expected_change_request& request);
    ::ores::compute::messaging::delete_many_app_version_expected_changes_response
    delete_many_app_version_expected_changes(
        const ::ores::compute::messaging::delete_many_app_version_expected_changes_request&
            request);
    ::ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_response
    list_by_app_version_id_app_version_expected_changes(
        const ::ores::compute::messaging::
            list_by_app_version_id_app_version_expected_changes_request& request);
    ::ores::compute::messaging::list_app_version_expected_change_versions_response
    list_app_version_expected_change_versions(
        const ::ores::compute::messaging::list_app_version_expected_change_versions_request&
            request);
    ::ores::compute::messaging::get_app_version_expected_change_version_response
    get_app_version_expected_change_version(
        const ::ores::compute::messaging::get_app_version_expected_change_version_request& request);
    /**@}*/

    /**
     * @brief Lists expected changes with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of expected changes for the requested page.
     */
    std::vector<domain::app_version_expected_change> list_expected_changes(std::uint32_t offset,
                                                                           std::uint32_t limit);

    /**
     * @brief Gets the total count of active expected changes.
     *
     * @return Total number of active expected changes.
     */
    std::uint32_t count_expected_changes();


    /**
     * @brief Lists expected changes filtered by app_version_id, with pagination.
     *
     * @param app_version_id The app_version_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching expected changes for the requested page.
     */
    std::vector<domain::app_version_expected_change> list_expected_changes_by_app_version_id(
        const std::string& app_version_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active expected changes filtered by app_version_id.
     *
     * @param app_version_id The app_version_id to filter by.
     * @return Total number of matching expected changes.
     */
    std::uint32_t count_expected_changes_by_app_version_id(const std::string& app_version_id);


    /**
     * @brief Retrieves a single expected change as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The expected change at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::app_version_expected_change>
    get_expected_change_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single expected change by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The expected change if found, std::nullopt otherwise.
     */
    std::optional<domain::app_version_expected_change>
    get_expected_change(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of expected changes by primary key.
     */
    std::vector<domain::app_version_expected_change>
    get_expected_changes(const std::vector<std::string>& ids);

    /**
     * @brief Saves a expected change (creates or updates).
     *
     * @param expected_change The expected change to save.
     * @throws std::exception on failure.
     */
    void save_expected_change(const domain::app_version_expected_change& expected_change);

    /**
     * @brief Saves a batch of expected changes.
     *
     * @param expected_changes The expected changes to save.
     * @throws std::exception on failure.
     */
    void
    save_expected_changes(const std::vector<domain::app_version_expected_change>& expected_changes);

    /**
     * @brief Deletes a expected change by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_expected_change(const boost::uuids::uuid& id);

    /**
     * @brief Deletes expected changes by their primary keys.
     */
    void delete_expected_changes(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a expected change.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::app_version_expected_change>
    get_expected_change_history(const std::string& id);

private:
    context ctx_;
    repository::app_version_expected_change_repository repo_;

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
    prepare_change(const ::ores::compute::messaging::app_version_expected_change_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::app_version_expected_change>& current,
                   domain::app_version_expected_change& out);
};

}

#endif
