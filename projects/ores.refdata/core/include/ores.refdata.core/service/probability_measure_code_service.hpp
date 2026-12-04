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
#ifndef ORES_REFDATA_CORE_SERVICE_PROBABILITY_MEASURE_CODE_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_PROBABILITY_MEASURE_CODE_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/probability_measure_code.hpp"
#include "ores.refdata.api/messaging/probability_measure_code_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/probability_measure_code_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing probability measure codes.
 *
 * Provides a higher-level interface for probability measure code operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT probability_measure_code_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.probability_measure_code_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a probability_measure_code_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit probability_measure_code_service(const context& ctx);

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
    ::ores::refdata::messaging::list_probability_measure_codes_response
    list_probability_measure_codes(
        const ::ores::refdata::messaging::list_probability_measure_codes_request& request);
    ::ores::refdata::messaging::get_probability_measure_code_response get_probability_measure_code(
        const ::ores::refdata::messaging::get_probability_measure_code_request& request);
    ::ores::refdata::messaging::get_many_probability_measure_codes_response
    get_many_probability_measure_codes(
        const ::ores::refdata::messaging::get_many_probability_measure_codes_request& request);
    ::ores::refdata::messaging::put_probability_measure_code_response put_probability_measure_code(
        const ::ores::refdata::messaging::put_probability_measure_code_request& request);
    ::ores::refdata::messaging::put_many_probability_measure_codes_response
    put_many_probability_measure_codes(
        const ::ores::refdata::messaging::put_many_probability_measure_codes_request& request);
    ::ores::refdata::messaging::delete_probability_measure_code_response
    delete_probability_measure_code(
        const ::ores::refdata::messaging::delete_probability_measure_code_request& request);
    ::ores::refdata::messaging::delete_many_probability_measure_codes_response
    delete_many_probability_measure_codes(
        const ::ores::refdata::messaging::delete_many_probability_measure_codes_request& request);
    ::ores::refdata::messaging::list_probability_measure_code_versions_response
    list_probability_measure_code_versions(
        const ::ores::refdata::messaging::list_probability_measure_code_versions_request& request);
    ::ores::refdata::messaging::get_probability_measure_code_version_response
    get_probability_measure_code_version(
        const ::ores::refdata::messaging::get_probability_measure_code_version_request& request);
    /**@}*/

    /**
     * @brief Lists probability measure codes with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of probability measure codes for the requested page.
     */
    std::vector<domain::probability_measure_code> list_probability_measures(std::uint32_t offset,
                                                                            std::uint32_t limit);

    /**
     * @brief Gets the total count of active probability measure codes.
     *
     * @return Total number of active probability measure codes.
     */
    std::uint32_t count_probability_measures();


    /**
     * @brief Retrieves a single probability measure code as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The probability measure code at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::probability_measure_code>
    get_probability_measure_at_version(const std::string& code, std::uint32_t version);

    /**
     * @brief Retrieves a single probability measure code by its primary key.
     *
     * @return The probability measure code if found, std::nullopt otherwise.
     */
    std::optional<domain::probability_measure_code>
    get_probability_measure(const std::string& code);

    /**
     * @brief Retrieves a batch of probability measure codes by primary key.
     */
    std::vector<domain::probability_measure_code>
    get_probability_measures(const std::vector<std::string>& codes);

    /**
     * @brief Saves a probability measure code (creates or updates).
     *
     * @param probability_measure The probability measure code to save.
     * @throws std::exception on failure.
     */
    void save_probability_measure(const domain::probability_measure_code& probability_measure);

    /**
     * @brief Saves a batch of probability measure codes.
     *
     * @param probability_measures The probability measure codes to save.
     * @throws std::exception on failure.
     */
    void save_probability_measures(
        const std::vector<domain::probability_measure_code>& probability_measures);

    /**
     * @brief Deletes a probability measure code by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_probability_measure(const std::string& code);

    /**
     * @brief Deletes probability measure codes by their primary keys.
     */
    void delete_probability_measures(const std::vector<std::string>& codes);

    /**
     * @brief Retrieves all historical versions of a probability measure code.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::probability_measure_code>
    get_probability_measure_history(const std::string& code);

private:
    context ctx_;
    repository::probability_measure_code_repository repo_;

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
    prepare_change(const ::ores::refdata::messaging::probability_measure_code_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::probability_measure_code>& current,
                   domain::probability_measure_code& out);
};

}

#endif
