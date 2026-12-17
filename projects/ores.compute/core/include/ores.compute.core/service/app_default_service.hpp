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
#ifndef ORES_COMPUTE_CORE_SERVICE_APP_DEFAULT_SERVICE_HPP
#define ORES_COMPUTE_CORE_SERVICE_APP_DEFAULT_SERVICE_HPP

#include "ores.compute.api/domain/app_default.hpp"
#include "ores.compute.api/messaging/app_default_protocol.hpp"
#include "ores.compute.core/export.hpp"
#include "ores.compute.core/repository/app_default_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::compute::service {

/**
 * @brief Service for managing app defaults.
 *
 * Provides a higher-level interface for app default operations,
 * wrapping the underlying repository.
 */
class ORES_COMPUTE_CORE_EXPORT app_default_service {
private:
    inline static std::string_view logger_name = "ores.compute.service.app_default_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a app_default_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit app_default_service(const context& ctx);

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
    ::ores::compute::messaging::list_app_defaults_response
    list_app_defaults(const ::ores::compute::messaging::list_app_defaults_request& request);
    ::ores::compute::messaging::get_app_default_response
    get_app_default(const ::ores::compute::messaging::get_app_default_request& request);
    ::ores::compute::messaging::get_many_app_defaults_response
    get_many_app_defaults(const ::ores::compute::messaging::get_many_app_defaults_request& request);
    ::ores::compute::messaging::put_app_default_response
    put_app_default(const ::ores::compute::messaging::put_app_default_request& request);
    ::ores::compute::messaging::put_many_app_defaults_response
    put_many_app_defaults(const ::ores::compute::messaging::put_many_app_defaults_request& request);
    ::ores::compute::messaging::delete_app_default_response
    delete_app_default(const ::ores::compute::messaging::delete_app_default_request& request);
    ::ores::compute::messaging::delete_many_app_defaults_response delete_many_app_defaults(
        const ::ores::compute::messaging::delete_many_app_defaults_request& request);
    ::ores::compute::messaging::list_by_app_id_app_defaults_response list_by_app_id_app_defaults(
        const ::ores::compute::messaging::list_by_app_id_app_defaults_request& request);
    ::ores::compute::messaging::list_app_default_versions_response list_app_default_versions(
        const ::ores::compute::messaging::list_app_default_versions_request& request);
    ::ores::compute::messaging::get_app_default_version_response get_app_default_version(
        const ::ores::compute::messaging::get_app_default_version_request& request);
    /**@}*/

    /**
     * @brief Lists app defaults with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of app defaults for the requested page.
     */
    std::vector<domain::app_default> list_app_defaults(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active app defaults.
     *
     * @return Total number of active app defaults.
     */
    std::uint32_t count_app_defaults();


    /**
     * @brief Lists app defaults filtered by app_id, with pagination.
     *
     * @param app_id The app_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching app defaults for the requested page.
     */
    std::vector<domain::app_default> list_app_defaults_by_app_id(const std::string& app_id,
                                                                 std::uint32_t offset,
                                                                 std::uint32_t limit);

    /**
     * @brief Gets the total count of active app defaults filtered by app_id.
     *
     * @param app_id The app_id to filter by.
     * @return Total number of matching app defaults.
     */
    std::uint32_t count_app_defaults_by_app_id(const std::string& app_id);


    /**
     * @brief Retrieves a single app default as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The app default at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::app_default> get_app_default_at_version(const boost::uuids::uuid& id,
                                                                  std::uint32_t version);

    /**
     * @brief Retrieves a single app default by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The app default if found, std::nullopt otherwise.
     */
    std::optional<domain::app_default> get_app_default(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a single app default by the key the model
     * declares -- the human-readable key a caller holds.
     *
     * This is the counterpart of the uuid overload above: the two keys an
     * entity holds are different keys, and a call site has to say which one it
     * means.
     *
     * @return The app default if found, std::nullopt otherwise.
     */
    std::optional<domain::app_default> get_app_default_by_app_id(const std::string& app_id);

    /**
     * @brief Retrieves a batch of app defaults by primary key.
     */
    std::vector<domain::app_default> get_app_defaults(const std::vector<std::string>& ids);

    /**
     * @brief Saves a app default (creates or updates).
     *
     * @param app_default The app default to save.
     * @throws std::exception on failure.
     */
    void save_app_default(const domain::app_default& app_default);

    /**
     * @brief Saves a batch of app defaults.
     *
     * @param app_defaults The app defaults to save.
     * @throws std::exception on failure.
     */
    void save_app_defaults(const std::vector<domain::app_default>& app_defaults);

    /**
     * @brief Deletes a app default by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_app_default(const boost::uuids::uuid& id);

    /**
     * @brief Deletes app defaults by their primary keys.
     */
    void delete_app_defaults(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a app default.
     *
     * Addressed by the key the model declares, which is the one a caller
     * holds; the storage key is resolved from it here, the same step every
     * other read makes.
     */
    std::vector<domain::app_default> get_app_default_history(const std::string& key);

private:
    context ctx_;
    repository::app_default_repository repo_;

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
    prepare_change(const ::ores::compute::messaging::app_default_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::app_default>& current,
                   domain::app_default& out);
};

}

#endif
