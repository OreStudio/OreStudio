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
#ifndef ORES_REFDATA_CORE_SERVICE_SWAP_CONVENTION_FIXED_CALENDAR_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_SWAP_CONVENTION_FIXED_CALENDAR_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/swap_convention_fixed_calendar.hpp"
#include "ores.refdata.api/messaging/swap_convention_fixed_calendar_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/swap_convention_fixed_calendar_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing swap convention fixed calendars.
 *
 * Provides a higher-level interface for swap convention fixed calendar operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT swap_convention_fixed_calendar_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.swap_convention_fixed_calendar_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a swap_convention_fixed_calendar_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit swap_convention_fixed_calendar_service(const context& ctx);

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
    ::ores::refdata::messaging::list_swap_convention_fixed_calendars_response
    list_swap_convention_fixed_calendars(
        const ::ores::refdata::messaging::list_swap_convention_fixed_calendars_request& request);
    ::ores::refdata::messaging::get_swap_convention_fixed_calendar_response
    get_swap_convention_fixed_calendar(
        const ::ores::refdata::messaging::get_swap_convention_fixed_calendar_request& request);
    ::ores::refdata::messaging::get_many_swap_convention_fixed_calendars_response
    get_many_swap_convention_fixed_calendars(
        const ::ores::refdata::messaging::get_many_swap_convention_fixed_calendars_request&
            request);
    ::ores::refdata::messaging::put_swap_convention_fixed_calendar_response
    put_swap_convention_fixed_calendar(
        const ::ores::refdata::messaging::put_swap_convention_fixed_calendar_request& request);
    ::ores::refdata::messaging::put_many_swap_convention_fixed_calendars_response
    put_many_swap_convention_fixed_calendars(
        const ::ores::refdata::messaging::put_many_swap_convention_fixed_calendars_request&
            request);
    ::ores::refdata::messaging::delete_swap_convention_fixed_calendar_response
    delete_swap_convention_fixed_calendar(
        const ::ores::refdata::messaging::delete_swap_convention_fixed_calendar_request& request);
    ::ores::refdata::messaging::delete_many_swap_convention_fixed_calendars_response
    delete_many_swap_convention_fixed_calendars(
        const ::ores::refdata::messaging::delete_many_swap_convention_fixed_calendars_request&
            request);
    ::ores::refdata::messaging::list_swap_convention_fixed_calendar_versions_response
    list_swap_convention_fixed_calendar_versions(
        const ::ores::refdata::messaging::list_swap_convention_fixed_calendar_versions_request&
            request);
    ::ores::refdata::messaging::get_swap_convention_fixed_calendar_version_response
    get_swap_convention_fixed_calendar_version(
        const ::ores::refdata::messaging::get_swap_convention_fixed_calendar_version_request&
            request);
    /**@}*/

    /**
     * @brief Lists swap convention fixed calendars with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of swap convention fixed calendars for the requested page.
     */
    std::vector<domain::swap_convention_fixed_calendar>
    list_swap_convention_fixed_calendars(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active swap convention fixed calendars.
     *
     * @return Total number of active swap convention fixed calendars.
     */
    std::uint32_t count_swap_convention_fixed_calendars();


    /**
     * @brief Retrieves a single swap convention fixed calendar as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The swap convention fixed calendar at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::swap_convention_fixed_calendar>
    get_swap_convention_fixed_calendar_at_version(const std::string& id, std::uint32_t version);

    /**
     * @brief Retrieves a single swap convention fixed calendar by its primary key.
     *
     * @return The swap convention fixed calendar if found, std::nullopt otherwise.
     */
    std::optional<domain::swap_convention_fixed_calendar>
    get_swap_convention_fixed_calendar(const std::string& id);

    /**
     * @brief Retrieves a batch of swap convention fixed calendars by primary key.
     */
    std::vector<domain::swap_convention_fixed_calendar>
    get_swap_convention_fixed_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Saves a swap convention fixed calendar (creates or updates).
     *
     * @param swap_convention_fixed_calendar The swap convention fixed calendar to save.
     * @throws std::exception on failure.
     */
    void save_swap_convention_fixed_calendar(
        const domain::swap_convention_fixed_calendar& swap_convention_fixed_calendar);

    /**
     * @brief Saves a batch of swap convention fixed calendars.
     *
     * @param swap_convention_fixed_calendars The swap convention fixed calendars to save.
     * @throws std::exception on failure.
     */
    void save_swap_convention_fixed_calendars(
        const std::vector<domain::swap_convention_fixed_calendar>& swap_convention_fixed_calendars);

    /**
     * @brief Deletes a swap convention fixed calendar by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_swap_convention_fixed_calendar(const std::string& id);

    /**
     * @brief Deletes swap convention fixed calendars by their primary keys.
     */
    void delete_swap_convention_fixed_calendars(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a swap convention fixed calendar.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::swap_convention_fixed_calendar>
    get_swap_convention_fixed_calendar_history(const std::string& id);

private:
    context ctx_;
    repository::swap_convention_fixed_calendar_repository repo_;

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
    prepare_change(const ::ores::refdata::messaging::swap_convention_fixed_calendar_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::swap_convention_fixed_calendar>& current,
                   domain::swap_convention_fixed_calendar& out);
};

}

#endif
