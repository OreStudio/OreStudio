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
#ifndef ORES_SYNTHETIC_API_FEEDS_LATENT_CHECKS_HPP
#define ORES_SYNTHETIC_API_FEEDS_LATENT_CHECKS_HPP

#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include <chrono>
#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::feed {

/// The kind of a latent object: a spot feed, a curve feed, a latent FX, swaption or cap and floor
/// surface or a derived volatility source.
inline constexpr std::string_view latent_spot_kind = "fx_spot";
inline constexpr std::string_view latent_curve_kind = "ir_curve";
inline constexpr std::string_view latent_surface_kind = "fx_vol_surface";
inline constexpr std::string_view latent_swaption_surface_kind = "swaption_vol_surface";
inline constexpr std::string_view latent_cap_floor_surface_kind = "cap_floor_vol_surface";
inline constexpr std::string_view latent_derived_fx_kind = "derived_fx_vol";
inline constexpr std::string_view latent_derived_ir_kind = "derived_ir_vol";

/**
 * @brief How far a person can trust one check of a latent object.
 *
 * The order is the order of concern, so the worst of two grades is the greater.
 */
enum class latent_grade { green, amber, red };

/// The word a grade is stated with: green, amber or red.
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::string_view to_string(latent_grade grade);

/**
 * @brief One check of a latent object, with its grade and why it has it.
 *
 * The reason of a green check is empty. Where a check fails on parts of the
 * object, it names them: the labels of the values out of range, the expiries
 * of an arbitrage, the views that do not deliver or that are too far.
 */
struct latent_check final {
    std::string code;
    latent_grade grade{latent_grade::green};
    std::string reason;
    std::vector<std::string> where;

    friend bool operator==(const latent_check&, const latent_check&) = default;
};

/// One value a latent object states now, such as the rate of a pillar.
struct latent_value final {
    std::string label;
    double value{};
};

/**
 * @brief One vendor view of a latent object, as its last step left it.
 *
 * A view is what one contributor quotes of the object, named by the identifier
 * of the contributor. A view departs from the clean values by design: its
 * profile gives it a bias, a noise and outliers. The worst point is the fresh
 * point that departs the most beyond what the profile allows it. A point that
 * repeats the value before is not fresh, and has no part in the distance.
 */
struct latent_view final {
    std::string name;
    /// The points the view quotes each step.
    std::size_t expected{};
    /// The points it stated a value for in the last step.
    std::size_t delivered{};
    /// The points among those that repeat the value before.
    std::size_t stale{};
    /// The distance of its worst fresh point from the clean value of that point.
    double distance{};
    /// The most the profile of the view lets that point depart from its clean value.
    double allowed{};
    /// The noise profile the view applies, so a reader sees it beside what the view did.
    ores::analytics::quant::service::contributor_noise_profile profile;
};

/// A fault of the shape of a latent surface: the kind of arbitrage and where.
struct latent_shape_fault final {
    /// `calendar` or `butterfly`.
    std::string kind;
    std::string where;
};

/**
 * @brief What a latent object states of itself at one instant.
 *
 * A feed gathers a sample on the thread that ticks it. A sample with a refusal
 * states why the object produced nothing, and holds no value.
 */
struct latent_sample final {
    std::string object;
    std::string kind;
    std::chrono::system_clock::time_point at;
    /// Why the object produced nothing at this instant, or empty when it produced.
    std::string refusal;
    /// Inputs the object left out and still produced, each with its reason.
    std::vector<std::string> left_out;
    std::vector<latent_value> values;
    /// The lowest and the highest a value may be.
    double low{};
    double high{};
    std::vector<latent_shape_fault> shape_faults;
    std::vector<latent_view> views;
    /// The longest the object may go with no sample before it is stale, in seconds.
    double stale_after_seconds = 120.0;
    /// How the object's law read its underlying's state, for an object that follows one.
    std::optional<messaging::latent_law> law;
    /// The law's numbers to keep over time, under labels that begin with law_value_prefix. They
    /// are kept with the values and graded by no range.
    std::vector<latent_value> law_values;
};

/// The start of the label of a value that states the law rather than the object's output.
inline constexpr std::string_view law_value_prefix = "law ";

/// Whether a value states the law rather than the object's output: a reader of the object's
/// output leaves it out, and the trace keeps it.
[[nodiscard]] inline bool is_law_value(std::string_view label) noexcept {
    return label.starts_with(law_value_prefix);
}

/**
 * @brief Whether the inputs of an object are present and fresh.
 *
 * An object that produced nothing for the lack of an input is red, with the
 * reason it stated. An object that left an input out and still produced is
 * amber. An object whose last sample is older than its limit is amber: its
 * inputs are present and nothing arrives.
 *
 * @param age_seconds The time since the last sample of the object.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check
inputs_check(std::string_view refusal,
             std::span<const std::string> left_out,
             double age_seconds,
             double stale_after_seconds);

/**
 * @brief Whether the shape of a surface is free of one kind of arbitrage.
 *
 * An arbitrage is a fault of the surface and grades red. The check is named
 * `calendar` or `butterfly`, as the kind is.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check
shape_check(std::string_view kind, std::span<const latent_shape_fault> faults);

/**
 * @brief Whether every value is a finite number within its range.
 *
 * A value out of range is a fault and grades red. An object with no value
 * states nothing to check and is green.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check
range_check(std::span<const latent_value> values, double low, double high);

/**
 * @brief Whether an object moved over its last samples.
 *
 * The levels are one number for each sample, the oldest first. An object whose
 * every level is one number did not move, and grades amber. Fewer levels than
 * the fewest cannot show that, and are green.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check motion_check(std::span<const double> levels,
                                                                  std::size_t fewest = 5);

/**
 * @brief Whether every vendor view of an object delivers.
 *
 * A view that stated no point in the last step grades red. A view whose every
 * point repeats the value before grades amber.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check
views_check(std::span<const latent_view> views);

/**
 * @brief Whether every vendor view stays as near the clean values as its profile allows.
 *
 * A view with a point farther from its clean value than the profile allows
 * grades amber: the view states a market the latent object does not hold.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_check
distance_check(std::span<const latent_view> views);

/**
 * @brief The longest an object that ticks at a rate may go with no sample, in seconds.
 *
 * Five mean intervals between ticks, and no less than two minutes: an object
 * that ticks once a minute is not stale after one late tick.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT double latent_stale_after_seconds(double ticks_per_hour);

/**
 * @brief Every check that applies to the kind of a sample.
 *
 * Every kind states its inputs and its range. A kind that ticks states its
 * motion. A surface also states its shape and its views.
 *
 * @param levels One number for each of the last samples of the object, the
 *        oldest first, with the level of this sample last.
 * @param age_seconds The time since the sample.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::vector<latent_check>
latent_checks_of(const latent_sample& sample, std::span<const double> levels, double age_seconds);

/// The worst grade among checks, and green when there is none.
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT latent_grade worst_of(std::span<const latent_check> checks);

/**
 * @brief Where a feed states its latent values as it ticks.
 *
 * A sample costs a feed some copies, so a feed asks whether one is due before
 * it gathers it. Both calls are made on the thread that ticks the feed.
 */
class latent_watch {
public:
    virtual ~latent_watch() = default;

    /// Whether a sample of the object is wanted at this instant.
    [[nodiscard]] virtual bool due(const std::string& object,
                                   std::chrono::system_clock::time_point at) = 0;

    virtual void observe(latent_sample sample) = 0;
};

}

#endif
