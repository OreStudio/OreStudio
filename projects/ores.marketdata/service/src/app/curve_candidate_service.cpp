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
#include "ores.marketdata.service/app/curve_candidate_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/ir_curve_candidate_repository.hpp"
#include "ores.marketdata.service/app/curve_republish_service.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <cstdint>
#include <stdexcept>
#include <string>

namespace ores::marketdata::service::app {

boost::uuids::uuid curve_candidate_id_of(const boost::uuids::uuid& bootstrap_config_id,
                                         std::chrono::system_clock::time_point as_of) {
    static const auto candidate_namespace =
        boost::uuids::string_generator{}("9b1f6c2e-4d7a-4e3b-8c5f-2a6d0e9b7c13");
    const auto micros =
        std::chrono::duration_cast<std::chrono::microseconds>(as_of.time_since_epoch()).count();
    return boost::uuids::name_generator_sha1(candidate_namespace)(
        boost::uuids::to_string(bootstrap_config_id) + "@" + std::to_string(micros));
}

std::optional<domain::ir_curve_candidate>
curve_candidate_service::read(const context& ctx,
                              const boost::uuids::uuid& bootstrap_config_id,
                              std::chrono::system_clock::time_point as_of) {
    const auto rows = repository::ir_curve_candidate_repository{}.read_latest(
        ctx, boost::uuids::to_string(curve_candidate_id_of(bootstrap_config_id, as_of)));
    if (rows.empty())
        return std::nullopt;
    return rows.front();
}

std::optional<domain::ir_curve_candidate>
curve_candidate_service::store_in(const context& tx, const prepared_curve& built) {
    if (built.state == prepared_state::deferred)
        return std::nullopt;

    const bool solved = built.state == prepared_state::solved;
    domain::ir_curve_candidate record;
    record.tenant_id = tx.tenant_id();
    record.id = curve_candidate_id_of(built.config.id, built.as_of);
    record.bootstrap_config_id = built.config.id;
    record.as_of = built.as_of;
    record.party_id = built.config.party_id;
    record.bootstrap_config_version = built.config.version;
    record.failure_reason =
        solved ? std::string() :
                 (built.reason.empty() ? "the bootstrap broke and stated no reason" : built.reason);
    const auto pillars = solved ? built.health_pillars : std::vector<curve_pillar>{};
    record.health_pillars = ores::utility::codec::json::write(pillars);

    // The health pillars carry every discount factor, so a stored candidate that
    // states the same pillars for the same configuration version holds the same
    // points: writing them again would add a version that says nothing new. The
    // store rewrites the text of the pillars, so they are compared as values.
    if (const auto stored = read(tx, built.config.id, built.as_of);
        stored && stored->bootstrap_config_version == record.bootstrap_config_version &&
        stored->failure_reason == record.failure_reason &&
        ores::utility::codec::json::read<std::vector<curve_pillar>>(stored->health_pillars) ==
            pillars)
        return stored;

    // The points of a published set are what its readers read, so a compute that
    // finds other numbers at that as-of is refused rather than written under them.
    ores::marketdata::messaging::curve_publishes_filter of_this_curve;
    of_this_curve.bootstrap_config_id = built.config.id;
    constexpr std::uint32_t page_size = 1000;
    for (std::uint32_t offset = 0;; offset += page_size) {
        const auto page = repository::curve_publish_repository{}.read_latest(
            tx, offset, page_size, {}, of_this_curve);
        for (const auto& publish : page) {
            if (publish.published_at &&
                std::chrono::floor<std::chrono::microseconds>(publish.as_of) ==
                    std::chrono::floor<std::chrono::microseconds>(built.as_of))
                throw std::invalid_argument(
                    "The curve " + built.config.name + " as of " +
                    ores::platform::time::datetime::to_iso8601_utc(built.as_of) +
                    " is already published, and a compute found other numbers. Compute it at a "
                    "new as-of.");
        }
        if (page.size() < page_size)
            break;
    }

    record.modified_by = ores::service::messaging::delegated_actor(tx);
    record.performed_by = tx.service_account();
    record.change_reason_code = "system.curve_bootstrap";
    record.change_commentary = "Interest rate curve bootstrap of " + built.config.name + " as of " +
                               ores::platform::time::datetime::to_iso8601_utc(built.as_of);

    if (solved)
        curve_republish_service::write_points(
            tx, built.config, built.points, built.source_series_ids, built.as_of);
    repository::ir_curve_candidate_repository{}.write(tx, record);
    return read(tx, built.config.id, built.as_of);
}

std::optional<domain::ir_curve_candidate>
curve_candidate_service::store(const context& ctx, const prepared_curve& built) {
    if (built.state == prepared_state::deferred)
        return std::nullopt;
    ores::database::repository::unit_of_work uow(ctx);
    auto stored = store_in(uow.ctx(), built);
    uow.commit();
    return stored;
}

prepared_curve curve_candidate_service::compute(const context& ctx,
                                                const boost::uuids::uuid& bootstrap_config_id,
                                                std::chrono::system_clock::time_point as_of) {
    auto built = curve_republish_service::prepare(ctx, bootstrap_config_id, as_of);
    store(ctx, built);
    return built;
}

}
