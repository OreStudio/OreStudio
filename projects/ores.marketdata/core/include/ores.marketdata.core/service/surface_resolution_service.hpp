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
#ifndef ORES_MARKETDATA_CORE_SERVICE_SURFACE_RESOLUTION_SERVICE_HPP
#define ORES_MARKETDATA_CORE_SERVICE_SURFACE_RESOLUTION_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/surface_resolution.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_protocol.hpp"
#include "ores.marketdata.core/export.hpp"
#include "ores.marketdata.core/repository/surface_resolution_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief Service for managing surface resolutions.
 *
 * Provides a higher-level interface for surface resolution operations,
 * wrapping the underlying repository.
 */
class ORES_MARKETDATA_CORE_EXPORT surface_resolution_service {
private:
    inline static std::string_view logger_name =
        "ores.marketdata.service.surface_resolution_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a surface_resolution_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit surface_resolution_service(const context& ctx);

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
    ::ores::marketdata::messaging::list_surface_resolutions_response list_surface_resolutions(
        const ::ores::marketdata::messaging::list_surface_resolutions_request& request);
    ::ores::marketdata::messaging::get_surface_resolution_response get_surface_resolution(
        const ::ores::marketdata::messaging::get_surface_resolution_request& request);
    ::ores::marketdata::messaging::get_many_surface_resolutions_response
    get_many_surface_resolutions(
        const ::ores::marketdata::messaging::get_many_surface_resolutions_request& request);
    ::ores::marketdata::messaging::list_surface_resolution_versions_response
    list_surface_resolution_versions(
        const ::ores::marketdata::messaging::list_surface_resolution_versions_request& request);
    ::ores::marketdata::messaging::get_surface_resolution_version_response
    get_surface_resolution_version(
        const ::ores::marketdata::messaging::get_surface_resolution_version_request& request);
    /**@}*/

    /**
     * @brief Lists surface resolutions with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of surface resolutions for the requested page.
     */
    std::vector<domain::surface_resolution> list_resolutions(std::uint32_t offset,
                                                             std::uint32_t limit);

    /**
     * @brief Gets the total count of active surface resolutions.
     *
     * @return Total number of active surface resolutions.
     */
    std::uint32_t count_resolutions();


    /**
     * @brief Retrieves a single surface resolution as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The surface resolution at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::surface_resolution>
    get_resolution_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single surface resolution by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The surface resolution if found, std::nullopt otherwise.
     */
    std::optional<domain::surface_resolution> get_resolution(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of surface resolutions by primary key.
     */
    std::vector<domain::surface_resolution> get_resolutions(const std::vector<std::string>& ids);

    /**
     * @brief Saves a surface resolution (creates or updates).
     *
     * @param resolution The surface resolution to save.
     * @throws std::exception on failure.
     */
    void save_resolution(const domain::surface_resolution& resolution);

    /**
     * @brief Saves a batch of surface resolutions.
     *
     * @param resolutions The surface resolutions to save.
     * @throws std::exception on failure.
     */
    void save_resolutions(const std::vector<domain::surface_resolution>& resolutions);

    /**
     * @brief Deletes a surface resolution by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_resolution(const boost::uuids::uuid& id);

    /**
     * @brief Deletes surface resolutions by their primary keys.
     */
    void delete_resolutions(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a surface resolution.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::surface_resolution> get_resolution_history(const std::string& id);

private:
    context ctx_;
    repository::surface_resolution_repository repo_;
};

}

#endif
