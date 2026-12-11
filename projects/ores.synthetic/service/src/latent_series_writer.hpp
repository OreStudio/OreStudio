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
// compass:except-file(entity_writes/cpp_writer) expires=2027-06-09 approver=marco reason=the latent round writer: one set-based insert per table with on conflict do nothing, all in one transaction, as the tick writer does, which the repositories cannot express
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_SERIES_WRITER_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_SERIES_WRITER_HPP

#include "generator_fleet.hpp"
#include "latent_round.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/domain/context_transact.hpp"
#include "ores.database/pq/text.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/asio/error.hpp>
#include <boost/asio/steady_timer.hpp>
#include <boost/asio/this_coro.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/system/system_error.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <exception>
#include <format>
#include <optional>
#include <set>
#include <string>
#include <type_traits>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/// A PostgreSQL array literal of the elements, each quoted, so a label with a space stays whole.
[[nodiscard]] inline std::string latent_pg_array(const std::vector<std::string>& elements) {
    std::string out = "{";
    for (const auto& element : elements) {
        if (out.size() > 1)
            out += ',';
        out += '"';
        for (const char c : element) {
            if (c == '"' || c == '\\')
                out += '\\';
            out += c;
        }
        out += '"';
    }
    out += '}';
    return out;
}

/// One column of a round's rows, as the array literal of a statement's parameter.
template <typename Row, typename Field>
[[nodiscard]] std::string latent_column(const std::vector<Row>& rows, Field field) {
    std::vector<std::string> elements;
    elements.reserve(rows.size());
    for (const auto& row : rows) {
        const auto& value = field(row);
        using value_type = std::decay_t<decltype(value)>;
        if constexpr (std::is_same_v<value_type, std::string>)
            elements.push_back(value);
        else if constexpr (std::is_same_v<value_type, boost::uuids::uuid>)
            elements.push_back(boost::uuids::to_string(value));
        else if constexpr (std::is_same_v<value_type, std::chrono::system_clock::time_point>)
            elements.push_back(ores::platform::time::datetime::to_iso8601_utc(value));
        else
            elements.push_back(std::format("{}", value));
    }
    return latent_pg_array(elements);
}

/**
 * @brief Writes the rows of a round, each table with one statement, all in one transaction.
 *
 * The coordinates are inserted with no conflict clause, so a number a second writer gave first
 * refuses the round under the unique keys, and the writer loads what the store holds again.
 */
inline void write_latent_round(const ores::database::context& ctx, const latent_round& round) {
    using ores::database::pq::text_param;
    ores::database::transact(ctx, [&](ores::database::pq::transaction& tx) {
        const auto run = [&](std::string_view sql, std::vector<ores::database::pq::param> params) {
            const ores::database::pq::fixed_statement statement({}, sql);
            tx.run(statement, params);
        };
        if (!round.names.empty())
            run("insert into ores_synthetic_latent_names_tbl (object_id, name, kind)"
                " select * from unnest($1::uuid[], $2::text[], $3::text[])"
                " on conflict do nothing",
                {text_param(latent_column(round.names, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.names, [](auto& r) { return r.name; })),
                 text_param(latent_column(round.names, [](auto& r) { return r.kind; }))});
        if (!round.coords.empty())
            run("insert into ores_synthetic_latent_coords_tbl (object_id, coord, label)"
                " select * from unnest($1::uuid[], $2::smallint[], $3::text[])",
                {text_param(latent_column(round.coords, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.coords, [](auto& r) { return r.coord; })),
                 text_param(latent_column(round.coords, [](auto& r) { return r.label; }))});
        if (!round.values.empty())
            run("insert into ores_synthetic_latent_values_tbl (object_id, coord, ts, value)"
                " select * from unnest($1::uuid[], $2::smallint[], $3::timestamptz[],"
                " $4::double precision[])"
                " on conflict do nothing",
                {text_param(latent_column(round.values, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.values, [](auto& r) { return r.coord; })),
                 text_param(latent_column(round.values, [](auto& r) { return r.ts; })),
                 text_param(latent_column(round.values, [](auto& r) { return r.value; }))});
        if (!round.grades.empty())
            run("insert into ores_synthetic_latent_grades_tbl"
                " (object_id, check_code, ts, grade, reason)"
                " select * from unnest($1::uuid[], $2::text[], $3::timestamptz[],"
                " $4::smallint[], $5::text[])"
                " on conflict do nothing",
                {text_param(latent_column(round.grades, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.grades, [](auto& r) { return r.check_code; })),
                 text_param(latent_column(round.grades, [](auto& r) { return r.ts; })),
                 text_param(latent_column(round.grades, [](auto& r) { return r.grade; })),
                 text_param(latent_column(round.grades, [](auto& r) { return r.reason; }))});
        if (!round.faults.empty())
            run("insert into ores_synthetic_latent_faults_tbl (object_id, check_code, ts, cell)"
                " select * from unnest($1::uuid[], $2::text[], $3::timestamptz[], $4::text[])"
                " on conflict do nothing",
                {text_param(latent_column(round.faults, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.faults, [](auto& r) { return r.check_code; })),
                 text_param(latent_column(round.faults, [](auto& r) { return r.ts; })),
                 text_param(latent_column(round.faults, [](auto& r) { return r.cell; }))});
        if (!round.views.empty())
            run("insert into ores_synthetic_latent_views_tbl"
                " (object_id, view_name, ts, expected, delivered, repeated, distance, allowed,"
                " noise, wing_widening, expiry_widening, quote_step, missing_probability,"
                " stale_probability, outlier_probability, outlier_size, bias)"
                " select * from unnest($1::uuid[], $2::text[], $3::timestamptz[],"
                " $4::integer[], $5::integer[], $6::integer[], $7::double precision[],"
                " $8::double precision[], $9::double precision[], $10::double precision[],"
                " $11::double precision[], $12::double precision[], $13::double precision[],"
                " $14::double precision[], $15::double precision[], $16::double precision[],"
                " $17::double precision[])"
                " on conflict do nothing",
                {text_param(latent_column(round.views, [](auto& r) { return r.object_id; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.view_name; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.ts; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.expected; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.delivered; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.repeated; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.distance; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.allowed; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.profile.noise; })),
                 text_param(
                     latent_column(round.views, [](auto& r) { return r.profile.wing_widening; })),
                 text_param(
                     latent_column(round.views, [](auto& r) { return r.profile.expiry_widening; })),
                 text_param(
                     latent_column(round.views, [](auto& r) { return r.profile.quote_step; })),
                 text_param(latent_column(round.views,
                                          [](auto& r) { return r.profile.missing_probability; })),
                 text_param(latent_column(round.views,
                                          [](auto& r) { return r.profile.stale_probability; })),
                 text_param(latent_column(round.views,
                                          [](auto& r) { return r.profile.outlier_probability; })),
                 text_param(
                     latent_column(round.views, [](auto& r) { return r.profile.outlier_size; })),
                 text_param(latent_column(round.views, [](auto& r) { return r.profile.bias; }))});
    });
}

/**
 * @brief Writes a round of the latent market to its time series, once an interval.
 *
 * The writer reads what the latent watch already holds, so recording adds no work to a feed. The
 * statements of a round run in one transaction, so a reader sees a round whole or not at all. A
 * failed round is logged, and the writer forgets what it knew of the store, so the next round
 * loads it again and writes the names and coordinates the failed round did not. The tables are
 * bounded by the housekeeping sweep, under the policies the retained store catalogue derives.
 */
class latent_series_writer final {
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.latent_series_writer");
        return instance;
    }

public:
    latent_series_writer(ores::database::context ctx,
                         generator_fleet& generators,
                         std::chrono::seconds every = std::chrono::seconds{10})
        : ctx_(std::move(ctx))
        , generators_(&generators)
        , every_(every) {}

    /// Writes the round of an instant, and answers the rows it stated for each table.
    latent_round record(std::chrono::system_clock::time_point now) {
        const auto names = generators_->running_source_names();
        const std::set<std::string> running(names.begin(), names.end());
        const auto readings = generators_->latent()->readings(now, running);
        if (!known_)
            known_ = load();
        auto round = latent_round_of(readings, now, *known_);
        try {
            write_latent_round(ctx_, round);
        } catch (...) {
            known_.reset();
            throw;
        }
        return round;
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
                    << "The latent record timer failed: " << e.what();
        }
    }

private:
    [[nodiscard]] latent_known load() {
        latent_known known;
        const boost::uuids::string_generator parse;
        for (const auto& row :
             ores::database::query_builder::execute_parameterized_multi_column_query(
                 ctx_,
                 "select object_id::text from ores_synthetic_latent_names_tbl",
                 {},
                 lg(),
                 "Reading the named latent objects")) {
            if (!row.empty() && row[0])
                known.named.insert(parse(*row[0]));
        }
        for (const auto& row :
             ores::database::query_builder::execute_parameterized_multi_column_query(
                 ctx_,
                 "select object_id::text, coord::text, label from ores_synthetic_latent_coords_tbl",
                 {},
                 lg(),
                 "Reading the coordinates of the latent objects")) {
            if (row.size() < 3 || !row[0] || !row[1] || !row[2])
                continue;
            known.coords[parse(*row[0])].emplace(*row[2],
                                                 static_cast<std::int16_t>(std::stoi(*row[1])));
        }
        return known;
    }

    ores::database::context ctx_;
    generator_fleet* generators_;
    std::chrono::seconds every_;
    std::optional<latent_known> known_;
};

}

#endif
