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
#ifndef ORES_SYNTHETIC_CORE_SERVICE_CAP_FLOOR_VOL_SURFACE_FEED_SERVICE_HPP
#define ORES_SYNTHETIC_CORE_SERVICE_CAP_FLOOR_VOL_SURFACE_FEED_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.synthetic.api/domain/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/messaging/cap_floor_vol_surface_feed_protocol.hpp"
#include "ores.synthetic.core/export.hpp"
#include "ores.synthetic.core/repository/cap_floor_vol_surface_feed_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::synthetic::service {

/**
 * @brief Service for managing cap and floor volatility surface feeds.
 *
 * Provides a higher-level interface for cap and floor volatility surface feed operations,
 * wrapping the underlying repository.
 */
class ORES_SYNTHETIC_CORE_EXPORT cap_floor_vol_surface_feed_service {
private:
    inline static std::string_view logger_name =
        "ores.synthetic.service.cap_floor_vol_surface_feed_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a cap_floor_vol_surface_feed_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit cap_floor_vol_surface_feed_service(const context& ctx);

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
    ::ores::synthetic::messaging::list_cap_floor_vol_surface_feeds_response
    list_cap_floor_vol_surface_feeds(
        const ::ores::synthetic::messaging::list_cap_floor_vol_surface_feeds_request& request);
    ::ores::synthetic::messaging::get_cap_floor_vol_surface_feed_response
    get_cap_floor_vol_surface_feed(
        const ::ores::synthetic::messaging::get_cap_floor_vol_surface_feed_request& request);
    ::ores::synthetic::messaging::get_many_cap_floor_vol_surface_feeds_response
    get_many_cap_floor_vol_surface_feeds(
        const ::ores::synthetic::messaging::get_many_cap_floor_vol_surface_feeds_request& request);
    ::ores::synthetic::messaging::put_cap_floor_vol_surface_feed_response
    put_cap_floor_vol_surface_feed(
        const ::ores::synthetic::messaging::put_cap_floor_vol_surface_feed_request& request);
    ::ores::synthetic::messaging::put_many_cap_floor_vol_surface_feeds_response
    put_many_cap_floor_vol_surface_feeds(
        const ::ores::synthetic::messaging::put_many_cap_floor_vol_surface_feeds_request& request);
    ::ores::synthetic::messaging::delete_cap_floor_vol_surface_feed_response
    delete_cap_floor_vol_surface_feed(
        const ::ores::synthetic::messaging::delete_cap_floor_vol_surface_feed_request& request);
    ::ores::synthetic::messaging::delete_many_cap_floor_vol_surface_feeds_response
    delete_many_cap_floor_vol_surface_feeds(
        const ::ores::synthetic::messaging::delete_many_cap_floor_vol_surface_feeds_request&
            request);
    ::ores::synthetic::messaging::list_cap_floor_vol_surface_feed_versions_response
    list_cap_floor_vol_surface_feed_versions(
        const ::ores::synthetic::messaging::list_cap_floor_vol_surface_feed_versions_request&
            request);
    ::ores::synthetic::messaging::get_cap_floor_vol_surface_feed_version_response
    get_cap_floor_vol_surface_feed_version(
        const ::ores::synthetic::messaging::get_cap_floor_vol_surface_feed_version_request&
            request);
    /**@}*/

    /**
     * @brief Lists cap and floor volatility surface feeds with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of cap and floor volatility surface feeds for the requested page.
     */
    std::vector<domain::cap_floor_vol_surface_feed>
    list_cap_floor_vol_surface_feeds(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active cap and floor volatility surface feeds.
     *
     * @return Total number of active cap and floor volatility surface feeds.
     */
    std::uint32_t count_cap_floor_vol_surface_feeds();


    /**
     * @brief Retrieves a single cap and floor volatility surface feed as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The cap and floor volatility surface feed at that version if found, std::nullopt
     * otherwise.
     */
    std::optional<domain::cap_floor_vol_surface_feed>
    get_cap_floor_vol_surface_feed_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single cap and floor volatility surface feed by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The cap and floor volatility surface feed if found, std::nullopt otherwise.
     */
    std::optional<domain::cap_floor_vol_surface_feed>
    get_cap_floor_vol_surface_feed(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of cap and floor volatility surface feeds by primary key.
     */
    std::vector<domain::cap_floor_vol_surface_feed>
    get_cap_floor_vol_surface_feeds(const std::vector<std::string>& ids);

    /**
     * @brief Saves a cap and floor volatility surface feed (creates or updates).
     *
     * @param cap_floor_vol_surface_feed The cap and floor volatility surface feed to save.
     * @throws std::exception on failure.
     */
    void save_cap_floor_vol_surface_feed(
        const domain::cap_floor_vol_surface_feed& cap_floor_vol_surface_feed);

    /**
     * @brief Saves a batch of cap and floor volatility surface feeds.
     *
     * @param cap_floor_vol_surface_feeds The cap and floor volatility surface feeds to save.
     * @throws std::exception on failure.
     */
    void save_cap_floor_vol_surface_feeds(
        const std::vector<domain::cap_floor_vol_surface_feed>& cap_floor_vol_surface_feeds);

    /**
     * @brief Deletes a cap and floor volatility surface feed by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_cap_floor_vol_surface_feed(const boost::uuids::uuid& id);

    /**
     * @brief Deletes cap and floor volatility surface feeds by their primary keys.
     */
    void delete_cap_floor_vol_surface_feeds(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a cap and floor volatility surface feed.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::cap_floor_vol_surface_feed>
    get_cap_floor_vol_surface_feed_history(const std::string& id);

private:
    context ctx_;
    repository::cap_floor_vol_surface_feed_repository repo_;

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
    prepare_change(const ::ores::synthetic::messaging::cap_floor_vol_surface_feed_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::cap_floor_vol_surface_feed>& current,
                   domain::cap_floor_vol_surface_feed& out);
};

}

#endif
