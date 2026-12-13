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
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <format>
#include <utility>

namespace ores::synthetic::feed {

namespace {

/// A word with its first letter in upper case, to open a sentence with.
std::string capitalised(std::string_view word) {
    std::string out(word);
    if (!out.empty())
        out.front() = static_cast<char>(std::toupper(static_cast<unsigned char>(out.front())));
    return out;
}

latent_check green(std::string_view code) {
    return {.code = std::string(code), .grade = latent_grade::green, .reason = {}, .where = {}};
}

/// The names of a list, the first three spelled and the rest counted.
std::string named(std::span<const std::string> items) {
    std::string out;
    std::size_t spelled = 0;
    for (const auto& item : items) {
        if (spelled == 3)
            break;
        if (spelled > 0)
            out += ", ";
        out += item;
        ++spelled;
    }
    if (items.size() > spelled)
        out += std::format(" and {} more", items.size() - spelled);
    return out;
}

}

std::string_view to_string(latent_grade grade) {
    switch (grade) {
        case latent_grade::green:
            return "green";
        case latent_grade::amber:
            return "amber";
        case latent_grade::red:
            return "red";
    }
    return "red";
}

latent_check inputs_check(std::string_view refusal,
                          std::span<const std::string> left_out,
                          double age_seconds,
                          double stale_after_seconds) {
    constexpr std::string_view code = "inputs";
    if (!refusal.empty())
        return {.code = std::string(code),
                .grade = latent_grade::red,
                .reason = std::format("It produced nothing: {}", refusal),
                .where = {}};
    if (!left_out.empty())
        return {.code = std::string(code),
                .grade = latent_grade::amber,
                .reason = std::format("It left out {}: {}", left_out.size(), named(left_out)),
                .where = {}};
    if (age_seconds > stale_after_seconds)
        return {.code = std::string(code),
                .grade = latent_grade::amber,
                .reason = std::format("It stated nothing for {:.0f} s; the limit is {:.0f} s",
                                      age_seconds,
                                      stale_after_seconds),
                .where = {}};
    return green(code);
}

latent_check shape_check(std::string_view kind, std::span<const latent_shape_fault> faults) {
    std::vector<std::string> where;
    for (const auto& fault : faults)
        if (fault.kind == kind)
            where.push_back(fault.where);
    if (where.empty())
        return green(kind);
    return {.code = std::string(kind),
            .grade = latent_grade::red,
            .reason = std::format("{} arbitrage at {}", capitalised(kind), named(where)),
            .where = where};
}

latent_check range_check(std::span<const latent_value> values, double low, double high) {
    constexpr std::string_view code = "range";
    std::vector<std::string> beyond;
    std::vector<std::string> labels;
    for (const auto& one : values) {
        const bool within = std::isfinite(one.value) && one.value >= low && one.value <= high;
        if (!within) {
            beyond.push_back(std::format("{} = {}", one.label, one.value));
            labels.push_back(one.label);
        }
    }
    if (beyond.empty())
        return green(code);
    return {.code = std::string(code),
            .grade = latent_grade::red,
            .reason = std::format("Out of the range {} to {}: {}", low, high, named(beyond)),
            .where = std::move(labels)};
}

latent_check motion_check(std::span<const double> levels, std::size_t fewest) {
    constexpr std::string_view code = "motion";
    if (levels.size() < fewest)
        return green(code);
    const bool moved =
        std::ranges::any_of(levels, [&](double level) { return level != levels.front(); });
    if (moved)
        return green(code);
    return {.code = std::string(code),
            .grade = latent_grade::amber,
            .reason = std::format("It did not move over its last {} samples", levels.size()),
            .where = {}};
}

latent_check views_check(std::span<const latent_view> views) {
    constexpr std::string_view code = "views";
    std::vector<std::string> silent;
    std::vector<std::string> repeating;
    for (const auto& view : views) {
        if (view.expected == 0)
            continue;
        if (view.delivered == 0)
            silent.push_back(view.name);
        else if (view.stale == view.delivered)
            repeating.push_back(view.name);
    }
    if (!silent.empty())
        return {.code = std::string(code),
                .grade = latent_grade::red,
                .reason = std::format("No point from {}", named(silent)),
                .where = silent};
    if (!repeating.empty())
        return {.code = std::string(code),
                .grade = latent_grade::amber,
                .reason = std::format("Every point repeats from {}", named(repeating)),
                .where = repeating};
    return green(code);
}

latent_check distance_check(std::span<const latent_view> views) {
    constexpr std::string_view code = "view_distance";
    std::vector<std::string> far;
    std::vector<std::string> names;
    for (const auto& view : views) {
        const bool within = std::isfinite(view.distance) && view.distance <= view.allowed;
        if (!within) {
            far.push_back(std::format(
                "{} at {:.4f}, allowed {:.4f}", view.name, view.distance, view.allowed));
            names.push_back(view.name);
        }
    }
    if (far.empty())
        return green(code);
    return {.code = std::string(code),
            .grade = latent_grade::amber,
            .reason = std::format("Farther from the clean values than its profile allows: {}",
                                  named(far)),
            .where = std::move(names)};
}

double latent_stale_after_seconds(double ticks_per_hour) {
    constexpr double least = 120.0;
    if (!(ticks_per_hour > 0.0))
        return least;
    return std::max(least, 5.0 * 3600.0 / ticks_per_hour);
}

std::vector<latent_check>
latent_checks_of(const latent_sample& sample, std::span<const double> levels, double age_seconds) {
    std::vector<latent_check> checks;
    checks.push_back(
        inputs_check(sample.refusal, sample.left_out, age_seconds, sample.stale_after_seconds));
    checks.push_back(range_check(sample.values, sample.low, sample.high));
    const bool derived =
        sample.kind == latent_derived_fx_kind || sample.kind == latent_derived_ir_kind;
    if (!derived)
        checks.push_back(motion_check(levels));
    // A swaption tenor's expiries are options on different forward swaps, so no calendar bound
    // links them.
    if (sample.kind == latent_surface_kind)
        checks.push_back(shape_check("calendar", sample.shape_faults));
    if (sample.kind == latent_surface_kind || sample.kind == latent_swaption_surface_kind ||
        sample.kind == latent_cap_floor_surface_kind) {
        checks.push_back(shape_check("butterfly", sample.shape_faults));
        checks.push_back(views_check(sample.views));
        checks.push_back(distance_check(sample.views));
    }
    return checks;
}

latent_grade worst_of(std::span<const latent_check> checks) {
    latent_grade worst = latent_grade::green;
    for (const auto& check : checks)
        worst = std::max(worst, check.grade);
    return worst;
}

}
