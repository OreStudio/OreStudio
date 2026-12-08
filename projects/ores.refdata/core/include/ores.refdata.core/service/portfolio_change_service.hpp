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
#ifndef ORES_REFDATA_CORE_SERVICE_PORTFOLIO_CHANGE_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_PORTFOLIO_CHANGE_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/portfolio_change.hpp"
#include "ores.refdata.api/messaging/portfolio_change_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/portfolio_change_repository.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing portfolio changes.
 *
 * Provides a higher-level interface for portfolio change operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT portfolio_change_service {
private:
    inline static std::string_view logger_name = "ores.refdata.service.portfolio_change_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a portfolio_change_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit portfolio_change_service(const context& ctx);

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
    ::ores::refdata::messaging::list_portfolio_changes_response list_portfolio_changes(
        const ::ores::refdata::messaging::list_portfolio_changes_request& request);
    ::ores::refdata::messaging::get_portfolio_change_response
    get_portfolio_change(const ::ores::refdata::messaging::get_portfolio_change_request& request);
    ::ores::refdata::messaging::get_many_portfolio_changes_response get_many_portfolio_changes(
        const ::ores::refdata::messaging::get_many_portfolio_changes_request& request);
    ::ores::refdata::messaging::list_by_request_id_portfolio_changes_response
    list_by_request_id_portfolio_changes(
        const ::ores::refdata::messaging::list_by_request_id_portfolio_changes_request& request);
    ::ores::refdata::messaging::list_portfolio_change_versions_response
    list_portfolio_change_versions(
        const ::ores::refdata::messaging::list_portfolio_change_versions_request& request);
    ::ores::refdata::messaging::get_portfolio_change_version_response get_portfolio_change_version(
        const ::ores::refdata::messaging::get_portfolio_change_version_request& request);
    /**@}*/

    /**
     * @brief Lists portfolio changes with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of portfolio changes for the requested page.
     */
    std::vector<domain::portfolio_change> list_portfolio_changes(std::uint32_t offset,
                                                                 std::uint32_t limit);

    /**
     * @brief Gets the total count of active portfolio changes.
     *
     * @return Total number of active portfolio changes.
     */
    std::uint32_t count_portfolio_changes();


    /**
     * @brief Lists portfolio changes filtered by request_id, with pagination.
     *
     * @param request_id The request_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching portfolio changes for the requested page.
     */
    std::vector<domain::portfolio_change> list_portfolio_changes_by_request_id(
        const std::string& request_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active portfolio changes filtered by request_id.
     *
     * @param request_id The request_id to filter by.
     * @return Total number of matching portfolio changes.
     */
    std::uint32_t count_portfolio_changes_by_request_id(const std::string& request_id);


    /**
     * @brief Retrieves a single portfolio change as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The portfolio change at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::portfolio_change>
    get_portfolio_change_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single portfolio change by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The portfolio change if found, std::nullopt otherwise.
     */
    std::optional<domain::portfolio_change> get_portfolio_change(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of portfolio changes by primary key.
     */
    std::vector<domain::portfolio_change>
    get_portfolio_changes(const std::vector<std::string>& ids);

    /**
     * @brief Saves a portfolio change (creates or updates).
     *
     * @param portfolio_change The portfolio change to save.
     * @throws std::exception on failure.
     */
    void save_portfolio_change(const domain::portfolio_change& portfolio_change);

    /**
     * @brief Saves a batch of portfolio changes.
     *
     * @param portfolio_changes The portfolio changes to save.
     * @throws std::exception on failure.
     */
    void save_portfolio_changes(const std::vector<domain::portfolio_change>& portfolio_changes);

    /**
     * @brief Deletes a portfolio change by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_portfolio_change(const boost::uuids::uuid& id);

    /**
     * @brief Deletes portfolio changes by their primary keys.
     */
    void delete_portfolio_changes(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a portfolio change.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::portfolio_change> get_portfolio_change_history(const std::string& id);

private:
    context ctx_;
    repository::portfolio_change_repository repo_;
};

}

#endif
