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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_HISTORY_RECORDER_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_HISTORY_RECORDER_HPP

#include "generator_fleet.hpp"
#include "latent_market_handler.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/asio/error.hpp>
#include <boost/asio/steady_timer.hpp>
#include <boost/asio/this_coro.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/system/system_error.hpp>
#include <algorithm>
#include <chrono>
#include <exception>
#include <set>
#include <span>
#include <string>
#include <utility>

namespace ores::synthetic::service {

/// Whether the history keeps an object: one the generator holds no sample of has nothing to keep.
[[nodiscard]] inline bool
latent_history_keeps(const ores::synthetic::messaging::latent_object& object) {
    return object.health != "none";
}

/**
 * @brief The rows of the latent history at one instant, as one JSON array.
 *
 * Each element is a latent object as the wire states it, so a row keeps the grade, the values
 * and the checks a reader saw on the screen. An object the generator holds no sample of has
 * nothing to keep and is left out.
 */
[[nodiscard]] inline std::string
latent_history_rows(std::span<const ores::synthetic::messaging::latent_object> objects) {
    using traits = ores::utility::codec::wire_traits<ores::synthetic::messaging::latent_object>;
    std::string out = "[";
    for (const auto& object : objects) {
        if (!latent_history_keeps(object))
            continue;
        if (out.size() > 1)
            out += ',';
        out += traits::write_json(object);
    }
    out += ']';
    return out;
}

/**
 * @brief Writes a sample of every latent object to the latent history, once an interval.
 *
 * The recorder reads what the latent watch already holds, so recording adds no work to a feed.
 * One statement writes the rows of an instant, kept at its minute, so two writers in one minute
 * keep one row for each object. A failed write is logged and the next interval
 * writes again: the watch grades whether or not the store accepts a row. The store is bounded
 * by the housekeeping sweep, under the policy the retained store catalogue derives for it.
 */
class latent_history_recorder final {
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.latent_history_recorder");
        return instance;
    }

public:
    latent_history_recorder(ores::database::context ctx,
                            generator_fleet& generators,
                            std::chrono::seconds every = std::chrono::minutes{1})
        : ctx_(std::move(ctx))
        , generators_(&generators)
        , every_(every) {}

    /// Records the latent market at an instant, and answers how many objects it wrote.
    std::size_t record(std::chrono::system_clock::time_point now) {
        const auto names = generators_->running_source_names();
        const std::set<std::string> running(names.begin(), names.end());
        const auto objects =
            latent_objects_of(generators_->latent()->readings(now, running), running, "", now);
        const auto written =
            static_cast<std::size_t>(std::ranges::count_if(objects, latent_history_keeps));
        if (written == 0)
            return 0;
        ores::database::query_builder::execute_parameterized_command(
            ctx_,
            "insert into ores_synthetic_latent_samples_tbl"
            " (sampled_at, object_name, kind, health, observed_at, latent_values, checks)"
            " select date_trunc('minute', $1::timestamptz), r.name, r.kind, r.health,"
            " r.observed_at,"
            " coalesce(r.\"values\", '[]'::jsonb), coalesce(r.checks, '[]'::jsonb)"
            " from jsonb_to_recordset($2::jsonb) as r(name text, kind text, health text,"
            " observed_at timestamptz, \"values\" jsonb, checks jsonb)"
            " on conflict do nothing",
            {ores::platform::time::datetime::to_iso8601_utc(now), latent_history_rows(objects)},
            lg(),
            "Recording the latent market");
        return written;
    }

    boost::asio::awaitable<void> run() {
        auto executor = co_await boost::asio::this_coro::executor;
        boost::asio::steady_timer timer(executor);
        try {
            for (;;) {
                timer.expires_after(every_);
                co_await timer.async_wait(boost::asio::use_awaitable);
                try {
                    record(std::chrono::system_clock::now());
                } catch (const std::exception& e) {
                    ORES_LOG_SEV(lg(), ores::logging::warn)
                        << "The latent market was not recorded: " << e.what();
                }
            }
        } catch (const boost::system::system_error& e) {
            if (e.code() != boost::asio::error::operation_aborted)
                ORES_LOG_SEV(lg(), ores::logging::warn)
                    << "The latent history timer failed: " << e.what();
        }
    }

private:
    ores::database::context ctx_;
    generator_fleet* generators_;
    std::chrono::seconds every_;
};

}

#endif
