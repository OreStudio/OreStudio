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
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_RECORD_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_RECORD_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include <algorithm>
#include <array>
#include <chrono>
#include <cstdint>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::service {

/// One change of the grade of a check of a latent object, with the grade it had before.
struct latent_change final {
    std::chrono::system_clock::time_point at;
    feed::latent_check check;
    feed::latent_grade from{feed::latent_grade::green};
};

/**
 * @brief One latent object as its record states it: its latest grading, the changes of the
 * hour, and its latest values and views.
 */
struct latent_record final {
    std::string name;
    std::string kind;
    std::chrono::system_clock::time_point graded_at;
    /// The checks of the latest grading, each with the cells where it fails.
    std::vector<feed::latent_check> checks;
    /// The changes of the checks over the last hour, the oldest first.
    std::vector<latent_change> changes;
    /// The instant of the latest values, or of the latest views when the object states none.
    std::chrono::system_clock::time_point observed_at;
    std::vector<feed::latent_value> values;
    std::vector<feed::latent_view> views;
};

/// One value of a point of a latent object, at the instant of its sample.
struct latent_point final {
    std::chrono::system_clock::time_point at;
    double value{};
};

/// How one point of a latent object moved, the oldest value first.
struct latent_path final {
    std::string label;
    std::vector<latent_point> points;
};

/**
 * @brief The last grading of a latent object where every check was green, against the first
 * after it where one was not.
 */
struct latent_turn final {
    std::chrono::system_clock::time_point last_good_at;
    std::chrono::system_clock::time_point first_bad_at;
    std::vector<feed::latent_value> last_good;
    std::vector<feed::latent_value> first_bad;
    /// The checks that were not green at the first bad instant, each with its failing cells.
    std::vector<feed::latent_check> failed;
};

/// One latent object over its last hour, and the last time it turned from green.
struct latent_trace final {
    std::vector<latent_path> paths;
    std::optional<latent_turn> turn;
};

/// The place of a check in the order the watch grades them, so a record reads as the watch did.
[[nodiscard]] inline std::size_t latent_check_rank(std::string_view code) {
    static constexpr std::array<std::string_view, 7> order{
        "inputs", "range", "motion", "calendar", "butterfly", "views", "view_distance"};
    return static_cast<std::size_t>(std::ranges::find(order, code) - order.begin());
}

/**
 * @brief Reads the latent market from its time series.
 *
 * An object is read when it was graded within the last minute, which is six rounds: the
 * watch grades every object it holds every round, a silent one included, so an object the
 * watch holds and the record lacks is a gap of the record, not a silent feed. Every read is
 * of one table, through its index, and bounded by time.
 */
class latent_record_reader final {
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.latent_record_reader");
        return instance;
    }

    using rows = std::vector<std::vector<std::optional<std::string>>>;

    [[nodiscard]] static const std::string& text(const std::vector<std::optional<std::string>>& row,
                                                 std::size_t at) {
        if (row.size() <= at || !row[at])
            throw std::runtime_error("A row of the latent record is short");
        return *row[at];
    }

    [[nodiscard]] static std::chrono::system_clock::time_point
    instant(const std::vector<std::optional<std::string>>& row, std::size_t at) {
        return std::chrono::system_clock::time_point(
            std::chrono::microseconds(std::stoll(text(row, at))));
    }

    /// The cells of a fault, which the reads join with the unit separator.
    [[nodiscard]] static std::vector<std::string> cells_of(const std::string& cells) {
        std::vector<std::string> out;
        for (std::size_t from = 0; !cells.empty() && from <= cells.size();) {
            const auto to = std::min(cells.find('\x1f', from), cells.size());
            out.push_back(cells.substr(from, to - from));
            from = to + 1;
        }
        return out;
    }

    [[nodiscard]] static feed::latent_grade grade_of(const std::string& text) {
        return static_cast<feed::latent_grade>(std::stoi(text));
    }

public:
    explicit latent_record_reader(ores::database::context ctx)
        : ctx_(std::move(ctx)) {}

    /// The objects graded within the minute before an instant, in the order of their names.
    [[nodiscard]] std::vector<latent_record> read(std::chrono::system_clock::time_point now) {
        const auto at = ores::platform::time::datetime::to_iso8601_utc(now);
        std::map<std::string, latent_record> by_name;

        for (const auto& row : query(
                 R"(with latest as (
                        select object_id, max(ts) as ts from ores_synthetic_latent_grades_tbl
                        where ts > $1::timestamptz - interval '1 minute' and ts <= $1::timestamptz
                        group by object_id)
                    select n.name, n.kind, (extract(epoch from g.ts) * 1000000)::bigint::text,
                           g.check_code, g.grade::text, g.reason,
                           coalesce((select array_to_string(array_agg(f.cell order by f.cell),
                                                            chr(31))
                                     from ores_synthetic_latent_faults_tbl f
                                     where f.object_id = g.object_id
                                       and f.check_code = g.check_code and f.ts = g.ts), '')
                    from latest l
                    join ores_synthetic_latent_grades_tbl g
                      on g.object_id = l.object_id and g.ts = l.ts
                    join ores_synthetic_latent_names_tbl n on n.object_id = l.object_id)",
                 at,
                 "Reading the latest grading of each latent object")) {
            auto& record = by_name[text(row, 0)];
            record.name = text(row, 0);
            record.kind = text(row, 1);
            record.graded_at = instant(row, 2);
            record.checks.push_back({.code = text(row, 3),
                                     .grade = grade_of(text(row, 4)),
                                     .reason = text(row, 5),
                                     .where = cells_of(text(row, 6))});
        }

        // A change has one side that is not green, so only the checks that were not green in
        // the hour, or in the minute before it, are read whole. The minute before gives the
        // first grade of the hour the grade it changed from.
        for (const auto& row : query(
                 R"(with window_of as (
                        select $1::timestamptz - interval '61 minutes' as since),
                    turning as (
                        select distinct object_id, check_code
                        from ores_synthetic_latent_grades_tbl, window_of
                        where grade > 0 and ts > since and ts <= $1::timestamptz),
                    graded as (
                        select g.object_id, g.check_code, g.ts, g.grade, g.reason,
                               lag(g.grade) over (partition by g.object_id, g.check_code
                                                  order by g.ts) as before
                        from ores_synthetic_latent_grades_tbl g
                        join turning t using (object_id, check_code), window_of
                        where g.ts > since and g.ts <= $1::timestamptz)
                    select n.name, (extract(epoch from g.ts) * 1000000)::bigint::text,
                           g.check_code, g.grade::text, g.reason,
                           coalesce(g.before, 0::smallint)::text
                    from graded g
                    join ores_synthetic_latent_names_tbl n using (object_id)
                    where g.ts > $1::timestamptz - interval '1 hour'
                      and g.grade <> coalesce(g.before, 0::smallint)
                    order by g.ts)",
                 at,
                 "Reading the changes of the latent grades of the hour")) {
            const auto found = by_name.find(text(row, 0));
            if (found == by_name.end())
                continue;
            found->second.changes.push_back({.at = instant(row, 1),
                                             .check = {.code = text(row, 2),
                                                       .grade = grade_of(text(row, 3)),
                                                       .reason = text(row, 4)},
                                             .from = grade_of(text(row, 5))});
        }

        // The latest point of each coordinate, kept where it belongs to the latest sample of its
        // object. Each point is one probe of the index, so the read does not grow with time.
        for (const auto& row : query(
                 R"(with last_point as (
                        select c.object_id, c.coord, c.label, v.ts, v.value
                        from ores_synthetic_latent_coords_tbl c
                        cross join lateral (
                            select ts, value from ores_synthetic_latent_values_tbl v
                            where v.object_id = c.object_id and v.coord = c.coord
                              and v.ts > $1::timestamptz - interval '1 day'
                              and v.ts <= $1::timestamptz
                            order by ts desc limit 1) v),
                    latest as (
                        select *, max(ts) over (partition by object_id) as last_ts from last_point)
                    select n.name, (extract(epoch from l.ts) * 1000000)::bigint::text, l.label,
                           l.value::text
                    from latest l
                    join ores_synthetic_latent_names_tbl n using (object_id)
                    where l.ts = l.last_ts
                    order by n.name, l.coord)",
                 at,
                 "Reading the latest latent values")) {
            const auto found = by_name.find(text(row, 0));
            if (found == by_name.end())
                continue;
            found->second.observed_at = instant(row, 1);
            found->second.values.push_back(
                {.label = text(row, 2), .value = std::stod(text(row, 3))});
        }

        for (const auto& row : query(
                 R"(with latest as (
                        select object_id, max(ts) as ts from ores_synthetic_latent_views_tbl
                        where ts > $1::timestamptz - interval '1 day' and ts <= $1::timestamptz
                        group by object_id)
                    select n.name, (extract(epoch from v.ts) * 1000000)::bigint::text,
                           v.view_name, v.expected::text, v.delivered::text, v.repeated::text,
                           v.distance::text, v.allowed::text, v.noise::text,
                           v.wing_widening::text, v.expiry_widening::text, v.quote_step::text,
                           v.missing_probability::text, v.stale_probability::text,
                           v.outlier_probability::text, v.outlier_size::text, v.bias::text
                    from latest l
                    join ores_synthetic_latent_views_tbl v using (object_id, ts)
                    join ores_synthetic_latent_names_tbl n using (object_id)
                    order by n.name, v.view_name)",
                 at,
                 "Reading the latest latent views")) {
            const auto found = by_name.find(text(row, 0));
            if (found == by_name.end())
                continue;
            if (found->second.values.empty())
                found->second.observed_at = instant(row, 1);
            found->second.views.push_back(
                {.name = text(row, 2),
                 .expected = std::stoul(text(row, 3)),
                 .delivered = std::stoul(text(row, 4)),
                 .stale = std::stoul(text(row, 5)),
                 .distance = std::stod(text(row, 6)),
                 .allowed = std::stod(text(row, 7)),
                 .profile = {.noise = std::stod(text(row, 8)),
                             .wing_widening = std::stod(text(row, 9)),
                             .expiry_widening = std::stod(text(row, 10)),
                             .quote_step = std::stod(text(row, 11)),
                             .missing_probability = std::stod(text(row, 12)),
                             .stale_probability = std::stod(text(row, 13)),
                             .outlier_probability = std::stod(text(row, 14)),
                             .outlier_size = std::stod(text(row, 15)),
                             .bias = std::stod(text(row, 16))}});
        }

        std::vector<latent_record> out;
        out.reserve(by_name.size());
        for (auto& [_, record] : by_name) {
            std::ranges::stable_sort(record.checks, {}, [](const feed::latent_check& c) {
                return latent_check_rank(c.code);
            });
            out.push_back(std::move(record));
        }
        return out;
    }

    /**
     * @brief One object over the hour before an instant, and the last time it turned from green.
     *
     * The turn is sought over the record's whole day, so a turn older than the hour is found.
     */
    [[nodiscard]] latent_trace trace(const std::string& name,
                                     std::chrono::system_clock::time_point now) {
        const auto at = ores::platform::time::datetime::to_iso8601_utc(now);
        latent_trace out;
        for (
            const auto& row : query(
                R"(select c.label, (extract(epoch from v.ts) * 1000000)::bigint::text, v.value::text
                    from ores_synthetic_latent_coords_tbl c
                    join ores_synthetic_latent_values_tbl v
                      on v.object_id = c.object_id and v.coord = c.coord
                    where c.object_id = (select object_id from ores_synthetic_latent_names_tbl
                                         where name = $2)
                      and v.ts > $1::timestamptz - interval '1 hour' and v.ts <= $1::timestamptz
                    order by c.coord, v.ts)",
                {at, name},
                "Reading the latent values of the hour of one object")) {
            if (out.paths.empty() || out.paths.back().label != text(row, 0))
                out.paths.push_back({.label = text(row, 0)});
            out.paths.back().points.push_back(
                {.at = instant(row, 1), .value = std::stod(text(row, 2))});
        }

        const auto turns = query(
            R"(with gradings as (
                   select ts, max(grade) as worst from ores_synthetic_latent_grades_tbl
                   where object_id = (select object_id from ores_synthetic_latent_names_tbl
                                      where name = $2)
                     and ts > $1::timestamptz - interval '1 day' and ts <= $1::timestamptz
                   group by ts),
               turns as (
                   select lag(ts) over w as good_at, ts as bad_at, worst, lag(worst) over w as before
                   from gradings window w as (order by ts))
               select (extract(epoch from good_at) * 1000000)::bigint::text,
                      (extract(epoch from bad_at) * 1000000)::bigint::text
               from turns where worst > 0 and before = 0
               order by bad_at desc limit 1)",
            {at, name},
            "Reading the last turn of one latent object from green");
        if (turns.empty())
            return out;

        latent_turn turn{.last_good_at = instant(turns[0], 0),
                         .first_bad_at = instant(turns[0], 1)};
        turn.last_good = values_at(name, turn.last_good_at);
        turn.first_bad = values_at(name, turn.first_bad_at);
        for (const auto& row : query(
                 R"(select g.check_code, g.grade::text, g.reason,
                           coalesce((select array_to_string(array_agg(f.cell order by f.cell),
                                                            chr(31))
                                     from ores_synthetic_latent_faults_tbl f
                                     where f.object_id = g.object_id
                                       and f.check_code = g.check_code and f.ts = g.ts), '')
                    from ores_synthetic_latent_grades_tbl g
                    where g.object_id = (select object_id from ores_synthetic_latent_names_tbl
                                         where name = $2)
                      and g.ts = $1::timestamptz and g.grade > 0)",
                 {ores::platform::time::datetime::to_iso8601_utc(turn.first_bad_at), name},
                 "Reading the checks one latent object failed as it turned from green")) {
            turn.failed.push_back({.code = text(row, 0),
                                   .grade = grade_of(text(row, 1)),
                                   .reason = text(row, 2),
                                   .where = cells_of(text(row, 3))});
        }
        std::ranges::stable_sort(
            turn.failed, {}, [](const feed::latent_check& c) { return latent_check_rank(c.code); });
        out.turn = std::move(turn);
        return out;
    }

private:
    [[nodiscard]] rows
    query(const char* sql, std::vector<std::optional<std::string>> params, const char* what) {
        return ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx_, sql, params, lg(), what);
    }

    [[nodiscard]] rows query(const char* sql, const std::string& at, const char* what) {
        return query(sql, std::vector<std::optional<std::string>>{at}, what);
    }

    /**
     * @brief The values of the latest sample of an object at an instant, in the order of its
     * points.
     *
     * The writer stamps every value of a sample with the sample's instant, so the values at the
     * latest instant are that sample whole; a point the sample no longer states is left out.
     */
    [[nodiscard]] std::vector<feed::latent_value>
    values_at(const std::string& name, std::chrono::system_clock::time_point instant) {
        std::vector<feed::latent_value> out;
        for (const auto& row : query(
                 R"(with object as (
                        select object_id from ores_synthetic_latent_names_tbl where name = $2),
                    last_point as (
                        select c.coord, c.label, v.ts, v.value
                        from ores_synthetic_latent_coords_tbl c
                        join object o using (object_id)
                        cross join lateral (
                            select ts, value from ores_synthetic_latent_values_tbl v
                            where v.object_id = c.object_id and v.coord = c.coord
                              and v.ts > $1::timestamptz - interval '1 day'
                              and v.ts <= $1::timestamptz
                            order by ts desc limit 1) v)
                    select label, value::text from (
                        select *, max(ts) over () as last_ts from last_point) l
                    where ts = last_ts
                    order by coord)",
                 {ores::platform::time::datetime::to_iso8601_utc(instant), name},
                 "Reading the latent values of one object at an instant")) {
            out.push_back({.label = text(row, 0), .value = std::stod(text(row, 1))});
        }
        return out;
    }

    ores::database::context ctx_;
};

}

#endif
