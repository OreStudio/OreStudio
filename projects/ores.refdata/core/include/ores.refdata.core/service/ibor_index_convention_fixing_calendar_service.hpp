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
#ifndef ORES_REFDATA_CORE_SERVICE_IBOR_INDEX_CONVENTION_FIXING_CALENDAR_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_IBOR_INDEX_CONVENTION_FIXING_CALENDAR_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/ibor_index_convention_fixing_calendar.hpp"
#include "ores.refdata.api/messaging/ibor_index_convention_fixing_calendar_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/ibor_index_convention_fixing_calendar_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing ibor index convention fixing calendars.
 *
 * Provides a higher-level interface for ibor index convention fixing calendar operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT ibor_index_convention_fixing_calendar_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.ibor_index_convention_fixing_calendar_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a ibor_index_convention_fixing_calendar_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit ibor_index_convention_fixing_calendar_service(const context& ctx);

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
    ::ores::refdata::messaging::list_ibor_index_convention_fixing_calendars_response
    list_ibor_index_convention_fixing_calendars(
        const ::ores::refdata::messaging::list_ibor_index_convention_fixing_calendars_request&
            request);
    ::ores::refdata::messaging::get_ibor_index_convention_fixing_calendar_response
    get_ibor_index_convention_fixing_calendar(
        const ::ores::refdata::messaging::get_ibor_index_convention_fixing_calendar_request&
            request);
    ::ores::refdata::messaging::get_many_ibor_index_convention_fixing_calendars_response
    get_many_ibor_index_convention_fixing_calendars(
        const ::ores::refdata::messaging::get_many_ibor_index_convention_fixing_calendars_request&
            request);
    ::ores::refdata::messaging::put_ibor_index_convention_fixing_calendar_response
    put_ibor_index_convention_fixing_calendar(
        const ::ores::refdata::messaging::put_ibor_index_convention_fixing_calendar_request&
            request);
    ::ores::refdata::messaging::put_many_ibor_index_convention_fixing_calendars_response
    put_many_ibor_index_convention_fixing_calendars(
        const ::ores::refdata::messaging::put_many_ibor_index_convention_fixing_calendars_request&
            request);
    ::ores::refdata::messaging::delete_ibor_index_convention_fixing_calendar_response
    delete_ibor_index_convention_fixing_calendar(
        const ::ores::refdata::messaging::delete_ibor_index_convention_fixing_calendar_request&
            request);
    ::ores::refdata::messaging::delete_many_ibor_index_convention_fixing_calendars_response
    delete_many_ibor_index_convention_fixing_calendars(
        const ::ores::refdata::messaging::
            delete_many_ibor_index_convention_fixing_calendars_request& request);
    ::ores::refdata::messaging::list_ibor_index_convention_fixing_calendar_versions_response
    list_ibor_index_convention_fixing_calendar_versions(
        const ::ores::refdata::messaging::
            list_ibor_index_convention_fixing_calendar_versions_request& request);
    ::ores::refdata::messaging::get_ibor_index_convention_fixing_calendar_version_response
    get_ibor_index_convention_fixing_calendar_version(
        const ::ores::refdata::messaging::get_ibor_index_convention_fixing_calendar_version_request&
            request);
    /**@}*/

    /**
     * @brief Lists ibor index convention fixing calendars with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of ibor index convention fixing calendars for the requested page.
     */
    std::vector<domain::ibor_index_convention_fixing_calendar>
    list_ibor_index_convention_fixing_calendars(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active ibor index convention fixing calendars.
     *
     * @return Total number of active ibor index convention fixing calendars.
     */
    std::uint32_t count_ibor_index_convention_fixing_calendars();


    /**
     * @brief Retrieves a single ibor index convention fixing calendar as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The ibor index convention fixing calendar at that version if found, std::nullopt
     * otherwise.
     */
    std::optional<domain::ibor_index_convention_fixing_calendar>
    get_ibor_index_convention_fixing_calendar_at_version(const std::string& id,
                                                         std::uint32_t version);

    /**
     * @brief Retrieves a single ibor index convention fixing calendar by its primary key.
     *
     * @return The ibor index convention fixing calendar if found, std::nullopt otherwise.
     */
    std::optional<domain::ibor_index_convention_fixing_calendar>
    get_ibor_index_convention_fixing_calendar(const std::string& id);

    /**
     * @brief Retrieves a batch of ibor index convention fixing calendars by primary key.
     */
    std::vector<domain::ibor_index_convention_fixing_calendar>
    get_ibor_index_convention_fixing_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Saves a ibor index convention fixing calendar (creates or updates).
     *
     * @param ibor_index_convention_fixing_calendar The ibor index convention fixing calendar to
     * save.
     * @throws std::exception on failure.
     */
    void save_ibor_index_convention_fixing_calendar(
        const domain::ibor_index_convention_fixing_calendar& ibor_index_convention_fixing_calendar);

    /**
     * @brief Saves a batch of ibor index convention fixing calendars.
     *
     * @param ibor_index_convention_fixing_calendars The ibor index convention fixing calendars to
     * save.
     * @throws std::exception on failure.
     */
    void save_ibor_index_convention_fixing_calendars(
        const std::vector<domain::ibor_index_convention_fixing_calendar>&
            ibor_index_convention_fixing_calendars);

    /**
     * @brief Deletes a ibor index convention fixing calendar by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_ibor_index_convention_fixing_calendar(const std::string& id);

    /**
     * @brief Deletes ibor index convention fixing calendars by their primary keys.
     */
    void delete_ibor_index_convention_fixing_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a ibor index convention fixing calendar.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::ibor_index_convention_fixing_calendar>
    get_ibor_index_convention_fixing_calendar_history(const std::string& id);

private:
    context ctx_;
    repository::ibor_index_convention_fixing_calendar_repository repo_;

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
    ores::utility::domain::result prepare_change(
        const ::ores::refdata::messaging::ibor_index_convention_fixing_calendar_change& change,
        const ores::utility::domain::change_intent& intent,
        const std::vector<domain::ibor_index_convention_fixing_calendar>& current,
        domain::ibor_index_convention_fixing_calendar& out);
};

}

#endif
