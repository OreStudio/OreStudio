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
#ifndef ORES_REPORTING_CORE_SERVICE_COMPARISON_SIGNOFF_SERVICE_HPP
#define ORES_REPORTING_CORE_SERVICE_COMPARISON_SIGNOFF_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.reporting.api/domain/comparison_signoff.hpp"
#include "ores.reporting.api/messaging/comparison_signoff_protocol.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.reporting.core/repository/comparison_signoff_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief Service for managing comparison signoffs.
 *
 * Provides a higher-level interface for comparison signoff operations,
 * wrapping the underlying repository.
 */
class ORES_REPORTING_CORE_EXPORT comparison_signoff_service {
private:
    inline static std::string_view logger_name =
        "ores.reporting.service.comparison_signoff_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a comparison_signoff_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit comparison_signoff_service(const context& ctx);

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
    ::ores::reporting::messaging::list_comparison_signoffs_response list_comparison_signoffs(
        const ::ores::reporting::messaging::list_comparison_signoffs_request& request);
    ::ores::reporting::messaging::get_comparison_signoff_response get_comparison_signoff(
        const ::ores::reporting::messaging::get_comparison_signoff_request& request);
    ::ores::reporting::messaging::get_many_comparison_signoffs_response
    get_many_comparison_signoffs(
        const ::ores::reporting::messaging::get_many_comparison_signoffs_request& request);
    ::ores::reporting::messaging::list_by_request_id_comparison_signoffs_response
    list_by_request_id_comparison_signoffs(
        const ::ores::reporting::messaging::list_by_request_id_comparison_signoffs_request&
            request);
    ::ores::reporting::messaging::list_comparison_signoff_versions_response
    list_comparison_signoff_versions(
        const ::ores::reporting::messaging::list_comparison_signoff_versions_request& request);
    ::ores::reporting::messaging::get_comparison_signoff_version_response
    get_comparison_signoff_version(
        const ::ores::reporting::messaging::get_comparison_signoff_version_request& request);
    /**@}*/

    /**
     * @brief Lists comparison signoffs with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of comparison signoffs for the requested page.
     */
    std::vector<domain::comparison_signoff> list_signoffs(std::uint32_t offset,
                                                          std::uint32_t limit);

    /**
     * @brief Gets the total count of active comparison signoffs.
     *
     * @return Total number of active comparison signoffs.
     */
    std::uint32_t count_signoffs();


    /**
     * @brief Lists comparison signoffs filtered by request_id, with pagination.
     *
     * @param request_id The request_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching comparison signoffs for the requested page.
     */
    std::vector<domain::comparison_signoff> list_signoffs_by_request_id(
        const std::string& request_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active comparison signoffs filtered by request_id.
     *
     * @param request_id The request_id to filter by.
     * @return Total number of matching comparison signoffs.
     */
    std::uint32_t count_signoffs_by_request_id(const std::string& request_id);


    /**
     * @brief Retrieves a single comparison signoff as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The comparison signoff at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::comparison_signoff> get_signoff_at_version(const boost::uuids::uuid& id,
                                                                     std::uint32_t version);

    /**
     * @brief Retrieves a single comparison signoff by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The comparison signoff if found, std::nullopt otherwise.
     */
    std::optional<domain::comparison_signoff> get_signoff(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of comparison signoffs by primary key.
     */
    std::vector<domain::comparison_signoff> get_signoffs(const std::vector<std::string>& ids);

    /**
     * @brief Saves a comparison signoff (creates or updates).
     *
     * @param signoff The comparison signoff to save.
     * @throws std::exception on failure.
     */
    void save_signoff(const domain::comparison_signoff& signoff);

    /**
     * @brief Saves a batch of comparison signoffs.
     *
     * @param signoffs The comparison signoffs to save.
     * @throws std::exception on failure.
     */
    void save_signoffs(const std::vector<domain::comparison_signoff>& signoffs);

    /**
     * @brief Deletes a comparison signoff by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_signoff(const boost::uuids::uuid& id);

    /**
     * @brief Deletes comparison signoffs by their primary keys.
     */
    void delete_signoffs(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a comparison signoff.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::comparison_signoff> get_signoff_history(const std::string& id);

private:
    context ctx_;
    repository::comparison_signoff_repository repo_;
};

}

#endif
