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
#ifndef ORES_REFDATA_CORE_SERVICE_CROSS_CURRENCY_FIX_FLOAT_CALENDAR_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_CROSS_CURRENCY_FIX_FLOAT_CALENDAR_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_calendar.hpp"
#include "ores.refdata.api/messaging/cross_currency_fix_float_calendar_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/cross_currency_fix_float_calendar_repository.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing cross currency fix float calendars.
 *
 * Provides a higher-level interface for cross currency fix float calendar operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT cross_currency_fix_float_calendar_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.cross_currency_fix_float_calendar_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a cross_currency_fix_float_calendar_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit cross_currency_fix_float_calendar_service(const context& ctx);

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
    ::ores::refdata::messaging::list_cross_currency_fix_float_calendars_response
    list_cross_currency_fix_float_calendars(
        const ::ores::refdata::messaging::list_cross_currency_fix_float_calendars_request& request);
    ::ores::refdata::messaging::get_cross_currency_fix_float_calendar_response
    get_cross_currency_fix_float_calendar(
        const ::ores::refdata::messaging::get_cross_currency_fix_float_calendar_request& request);
    ::ores::refdata::messaging::get_many_cross_currency_fix_float_calendars_response
    get_many_cross_currency_fix_float_calendars(
        const ::ores::refdata::messaging::get_many_cross_currency_fix_float_calendars_request&
            request);
    ::ores::refdata::messaging::put_cross_currency_fix_float_calendar_response
    put_cross_currency_fix_float_calendar(
        const ::ores::refdata::messaging::put_cross_currency_fix_float_calendar_request& request);
    ::ores::refdata::messaging::put_many_cross_currency_fix_float_calendars_response
    put_many_cross_currency_fix_float_calendars(
        const ::ores::refdata::messaging::put_many_cross_currency_fix_float_calendars_request&
            request);
    ::ores::refdata::messaging::delete_cross_currency_fix_float_calendar_response
    delete_cross_currency_fix_float_calendar(
        const ::ores::refdata::messaging::delete_cross_currency_fix_float_calendar_request&
            request);
    ::ores::refdata::messaging::delete_many_cross_currency_fix_float_calendars_response
    delete_many_cross_currency_fix_float_calendars(
        const ::ores::refdata::messaging::delete_many_cross_currency_fix_float_calendars_request&
            request);
    ::ores::refdata::messaging::list_by_convention_id_cross_currency_fix_float_calendars_response
    list_by_convention_id_cross_currency_fix_float_calendars(
        const ::ores::refdata::messaging::
            list_by_convention_id_cross_currency_fix_float_calendars_request& request);
    ::ores::refdata::messaging::list_cross_currency_fix_float_calendar_versions_response
    list_cross_currency_fix_float_calendar_versions(
        const ::ores::refdata::messaging::list_cross_currency_fix_float_calendar_versions_request&
            request);
    ::ores::refdata::messaging::get_cross_currency_fix_float_calendar_version_response
    get_cross_currency_fix_float_calendar_version(
        const ::ores::refdata::messaging::get_cross_currency_fix_float_calendar_version_request&
            request);
    /**@}*/

    /**
     * @brief Lists cross currency fix float calendars with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of cross currency fix float calendars for the requested page.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    list_cross_currency_fix_float_calendars(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active cross currency fix float calendars.
     *
     * @return Total number of active cross currency fix float calendars.
     */
    std::uint32_t count_cross_currency_fix_float_calendars();


    /**
     * @brief Lists cross currency fix float calendars filtered by convention_id, with pagination.
     *
     * @param convention_id The convention_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching cross currency fix float calendars for the requested page.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    list_cross_currency_fix_float_calendars_by_convention_id(const std::string& convention_id,
                                                             std::uint32_t offset,
                                                             std::uint32_t limit);

    /**
     * @brief Gets the total count of active cross currency fix float calendars filtered by
     * convention_id.
     *
     * @param convention_id The convention_id to filter by.
     * @return Total number of matching cross currency fix float calendars.
     */
    std::uint32_t
    count_cross_currency_fix_float_calendars_by_convention_id(const std::string& convention_id);

    /**
     * @brief Lists cross currency fix float calendars filtered by convention_id, with pagination.
     *
     * @param convention_id The convention_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching cross currency fix float calendars for the requested page.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    list_cross_currency_fix_float_calendars_by_convention_id(
        const boost::uuids::uuid& convention_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active cross currency fix float calendars filtered by
     * convention_id.
     *
     * @param convention_id The convention_id to filter by.
     * @return Total number of matching cross currency fix float calendars.
     */
    std::uint32_t count_cross_currency_fix_float_calendars_by_convention_id(
        const boost::uuids::uuid& convention_id);


    /**
     * @brief Lists cross currency fix float calendars filtered by convention_id that were live at
     * any point during a parent version's own [valid_from, valid_to) window.
     * See the "Temporal composite entity versioning" architecture doc.
     *
     * @param convention_id The convention_id to filter by.
     * @param valid_from_bound The parent version's own valid_from.
     * @param valid_to_bound The parent version's own valid_to.
     * @return Vector of matching cross currency fix float calendars.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    list_cross_currency_fix_float_calendars_by_convention_id_as_of(
        const std::string& convention_id,
        std::chrono::system_clock::time_point valid_from_bound,
        std::chrono::system_clock::time_point valid_to_bound);

    /**
     * @brief Retrieves a single cross currency fix float calendar as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The cross currency fix float calendar at that version if found, std::nullopt
     * otherwise.
     */
    std::optional<domain::cross_currency_fix_float_calendar>
    get_cross_currency_fix_float_calendar_at_version(const boost::uuids::uuid& id,
                                                     std::uint32_t version);

    /**
     * @brief Retrieves a single cross currency fix float calendar by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The cross currency fix float calendar if found, std::nullopt otherwise.
     */
    std::optional<domain::cross_currency_fix_float_calendar>
    get_cross_currency_fix_float_calendar(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of cross currency fix float calendars by primary key.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    get_cross_currency_fix_float_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Saves a cross currency fix float calendar (creates or updates).
     *
     * @param cross_currency_fix_float_calendar The cross currency fix float calendar to save.
     * @throws std::exception on failure.
     */
    void save_cross_currency_fix_float_calendar(
        const domain::cross_currency_fix_float_calendar& cross_currency_fix_float_calendar);

    /**
     * @brief Saves a batch of cross currency fix float calendars.
     *
     * @param cross_currency_fix_float_calendars The cross currency fix float calendars to save.
     * @throws std::exception on failure.
     */
    void save_cross_currency_fix_float_calendars(
        const std::vector<domain::cross_currency_fix_float_calendar>&
            cross_currency_fix_float_calendars);

    /**
     * @brief Deletes a cross currency fix float calendar by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_cross_currency_fix_float_calendar(const boost::uuids::uuid& id);

    /**
     * @brief Deletes cross currency fix float calendars by their primary keys.
     */
    void delete_cross_currency_fix_float_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a cross currency fix float calendar.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::cross_currency_fix_float_calendar>
    get_cross_currency_fix_float_calendar_history(const std::string& id);

private:
    context ctx_;
    repository::cross_currency_fix_float_calendar_repository repo_;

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
        const ::ores::refdata::messaging::cross_currency_fix_float_calendar_change& change,
        const ores::utility::domain::change_intent& intent,
        const std::vector<domain::cross_currency_fix_float_calendar>& current,
        domain::cross_currency_fix_float_calendar& out);
};

}

#endif
