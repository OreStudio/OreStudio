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
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_SYNTHETIC_API_MESSAGING_LATENT_MARKET_PROTOCOL_HPP
#define ORES_SYNTHETIC_API_MESSAGING_LATENT_MARKET_PROTOCOL_HPP

#include "ores.synthetic.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::synthetic::messaging {

/**
 * @brief One check of a latent object, with its grade and why it has it.
 */
struct latent_check_state {
    /** @brief The name of the check: inputs, range, motion, calendar, butterfly, views or
     * view_distance. */
    std::string code;
    /** @brief `green`, `amber` or `red`. */
    std::string grade;
    /** @brief Why the check is not green; empty for a green check. */
    std::string reason;
    /** @brief The parts of the object the check fails on: labels of values, expiries or views; none
     * when the check names no part. */
    std::vector<std::string> where;

    friend bool operator==(const latent_check_state&, const latent_check_state&) = default;
};

/**
 * @brief One value a latent object states now.
 */
struct latent_value_point {
    /** @brief What the value is of, such as the tenor of a pillar. */
    std::string label;
    /** @brief The value. */
    double value = 0.0;

    friend bool operator==(const latent_value_point&, const latent_value_point&) = default;
};

/**
 * @brief One vendor view of a latent object, as its last step left it.
 */
struct latent_view_state {
    /** @brief The identifier of the contributor the view is of. */
    std::string name;
    /** @brief The points the view quotes each step. */
    std::uint32_t expected = 0;
    /** @brief The points it stated a value for in the last step. */
    std::uint32_t delivered = 0;
    /** @brief The points among those that repeat the value before. */
    std::uint32_t stale = 0;
    /** @brief The distance of its worst fresh point from the clean value of that point. */
    double distance = 0.0;
    /** @brief The most the profile of the view lets that point depart from its clean value. */
    double allowed = 0.0;
    /** @brief The view's noise profile: the standard deviation of its noise at an ATM point of one
     * year, in the volatility its surface quotes. */
    double noise = 0.0;
    /** @brief The view's noise profile: how much larger its noise is on a wing. */
    double wing_widening = 0.0;
    /** @brief The view's noise profile: how much larger its noise is for each year past one. */
    double expiry_widening = 0.0;
    /** @brief The view's noise profile: the step it rounds its quotes to; zero for none. */
    double quote_step = 0.0;
    /** @brief The view's noise profile: the chance a point is not published at a step. */
    double missing_probability = 0.0;
    /** @brief The view's noise profile: the chance a point repeats its last value. */
    double stale_probability = 0.0;
    /** @brief The view's noise profile: the chance a point is off by the outlier size. */
    double outlier_probability = 0.0;
    /** @brief The view's noise profile: how far an outlier is off, in volatility. */
    double outlier_size = 0.0;
    /** @brief The view's noise profile: its persistent offset of every point, in volatility. */
    double bias = 0.0;

    friend bool operator==(const latent_view_state&, const latent_view_state&) = default;
};

/**
 * @brief One change of the grade of a check, within the last hour.
 */
struct latent_check_change {
    /** @brief When the grade changed. */
    std::chrono::system_clock::time_point at;
    /** @brief The check that changed. */
    std::string code;
    /** @brief The grade it changed to. */
    std::string grade;
    /** @brief Why, as the check stated it then. */
    std::string reason;
    /** @brief The grade the check had before the change. */
    std::string from;

    friend bool operator==(const latent_check_change&, const latent_check_change&) = default;
};

/**
 * @brief One variance factor of the state a surface's law read.
 */
struct latent_law_factor {
    /** @brief The variance the factor contributes now, a year; below zero for a deviation under its
     * mean. */
    double variance = 0.0;
    /** @brief The variance the factor reverts to, a year. */
    double long_run_variance = 0.0;
    /** @brief How fast the factor reverts, a year; zero for none. */
    double reversion = 0.0;
    /** @brief How much the factor's forward variances move, a year. */
    double volatility_of_variance = 0.0;
    /** @brief The correlation of the factor's moves with the underlying's. */
    double correlation = 0.0;

    friend bool operator==(const latent_law_factor&, const latent_law_factor&) = default;
};

/**
 * @brief One eSSVI slice: its ATM total variance, its correlation and its curvature.
 */
struct latent_law_slice {
    /** @brief The ATM total variance. */
    double theta = 0.0;
    /** @brief The correlation, which sets the skew. */
    double rho = 0.0;
    /** @brief The curvature, the slice's width in total variance. */
    double psi = 0.0;

    friend bool operator==(const latent_law_slice&, const latent_law_slice&) = default;
};

/**
 * @brief How a surface's law reads one expiry: the smile, its parts, the slices and the bounds that
 * held them.
 */
struct latent_law_expiry {
    /** @brief The expiry, as the surface names it. */
    std::string expiry_id;
    /** @brief The expiry in years. */
    double years = 0.0;
    /** @brief The ATM volatility the state forecasts to the expiry. */
    double atm_volatility = 0.0;
    /** @brief The law's skew of the implied volatility in log-moneyness at the money. */
    double skew = 0.0;
    /** @brief The law's curvature of the implied volatility in log-moneyness at the money. */
    double curvature = 0.0;
    /** @brief The forward variance expansion's part of the skew; the rest is the independent
     * part's. */
    double expansion_skew = 0.0;
    /** @brief The forward variance expansion's part of the curvature; the rest is the independent
     * part's. */
    double expansion_curvature = 0.0;
    /** @brief The independent part's skewness over the expiry's days, as held. */
    double skewness = 0.0;
    /** @brief The independent part's excess kurtosis over the expiry's days, as held. */
    double excess_kurtosis = 0.0;
    /** @brief The eSSVI slice matched to the law's ATM variance, skew and curvature, before any
     * bound. */
    latent_law_slice matched;
    /** @brief The slice after the bounds: the target the surface follows. */
    latent_law_slice held;
    /** @brief The bounds that shaped the reading: gram_charlier, curvature_floor, rho_bound,
     * psi_floor, butterfly, calendar. */
    std::vector<std::string> held_by;
    /** @brief The slice the surface quotes now. */
    latent_law_slice quoted;

    friend bool operator==(const latent_law_expiry&, const latent_law_expiry&) = default;
};

/**
 * @brief A setting a surface's law reads, with its value, where it is set and whether it acted.
 */
struct latent_law_setting {
    /** @brief A stable name a reader labels. */
    std::string name;
    /** @brief The setting's value. */
    double value = 0.0;
    /** @brief The source file that fixes the value: every setting is fixed in code today. */
    std::string set_in;
    /** @brief The bound the setting acts through, or empty for a setting that bounds nothing. */
    std::string bound;
    /** @brief Whether the bound acted on some expiry at the last reading. */
    bool acted = false;

    friend bool operator==(const latent_law_setting&, const latent_law_setting&) = default;
};

/**
 * @brief The state a surface's law read at its last sample and how the law read each expiry.
 */
struct latent_law {
    /** @brief The source name of the series whose state the law read. */
    std::string underlying;
    /** @brief The state's variance factors. */
    std::vector<latent_law_factor> factors;
    /** @brief The correlation of the factors' moves with one another. */
    double factor_correlation = 0.0;
    /** @brief The independent part's daily skewness. */
    double skewness = 0.0;
    /** @brief The independent part's daily excess kurtosis. */
    double excess_kurtosis = 0.0;
    /** @brief How the law read each expiry, in expiry order. */
    std::vector<latent_law_expiry> expiries;
    /** @brief Every setting the law reads. */
    std::vector<latent_law_setting> settings;

    friend bool operator==(const latent_law&, const latent_law&) = default;
};

/**
 * @brief One latent object of the generator, with its state, its values now and its checks.
 */
struct latent_object {
    /** @brief The source name of the object, which is its own. */
    std::string name;
    /** @brief `fx_spot`, `ir_curve`, `fx_vol_surface`, `swaption_vol_surface`,
     * `cap_floor_vol_surface`, `derived_fx_vol` or `derived_ir_vol`. */
    std::string kind;
    /** @brief `running` when the generator runs the object now, and `stopped` otherwise. An object
     * with no sample states the state of its node, which is also `starved` or `failing`. */
    std::string state;
    /** @brief The worst grade among the checks: `green`, `amber` or `red`; `none` when the
     * generator holds no sample. */
    std::string health;
    /** @brief Why the generator holds no sample of the object; empty when it holds one. */
    std::string reason;
    /** @brief The instant of the last sample the object stated. */
    std::chrono::system_clock::time_point observed_at;
    /** @brief The instant of the first sample the generator holds of the object; the checks are
     * known from then. */
    std::chrono::system_clock::time_point watched_since;
    /** @brief The values of the last sample; none when the object produced nothing. */
    std::vector<latent_value_point> values;
    /** @brief The vendor views of a surface; none for another kind. */
    std::vector<latent_view_state> views;
    /** @brief The checks that apply to the object, each with its grade now. */
    std::vector<latent_check_state> checks;
    /** @brief The changes of the checks over the last hour, the oldest first. */
    std::vector<latent_check_change> changes;
    /** @brief How a surface's law read its underlying's state at the last sample; none for an
     * object that follows no law. */
    std::optional<latent_law> law;

    friend bool operator==(const latent_object&, const latent_object&) = default;
};

/**
 * @brief Request every latent object of the generator, or those of one kind.
 */
struct get_latent_market_request {
    using response_type = struct get_latent_market_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.ops.get_latent_market";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The kind wanted; empty for every kind. */
    std::string kind;

    friend bool operator==(const get_latent_market_request&,
                           const get_latent_market_request&) = default;
};

/**
 * @brief The latent objects asked for, and why there are none when the read was refused.
 */
struct get_latent_market_response {
    /** @brief Whether the read was answered. */
    bool success = false;
    /** @brief Why the read was refused; empty otherwise. */
    std::string message;
    /** @brief The instant the checks were graded at. */
    std::chrono::system_clock::time_point as_of;
    /** @brief The latent objects, in the order of their names. */
    std::vector<latent_object> objects;

    friend bool operator==(const get_latent_market_response&,
                           const get_latent_market_response&) = default;
};

/**
 * @brief One value of a point of a latent object, at the instant of its sample.
 */
struct latent_point_at {
    /** @brief The instant of the sample. */
    std::chrono::system_clock::time_point at;
    /** @brief The value. */
    double value = 0.0;

    friend bool operator==(const latent_point_at&, const latent_point_at&) = default;
};

/**
 * @brief How one point of a latent object moved over the last hour.
 */
struct latent_point_path {
    /** @brief What the point is of, such as the tenor of a pillar. */
    std::string label;
    /** @brief Its values over the hour, the oldest first. */
    std::vector<latent_point_at> points;

    friend bool operator==(const latent_point_path&, const latent_point_path&) = default;
};

/**
 * @brief The last grading of a latent object where every check was green, against the first
 * after it where one was not.
 */
struct latent_turn {
    /** @brief The instant of the last grading where every check was green. */
    std::chrono::system_clock::time_point last_good_at;
    /** @brief The instant of the first grading after it where a check was not green. */
    std::chrono::system_clock::time_point first_bad_at;
    /** @brief The values of the sample graded at the last good instant. */
    std::vector<latent_value_point> last_good;
    /** @brief The values of the sample graded at the first bad instant. */
    std::vector<latent_value_point> first_bad;
    /** @brief The checks that were not green at the first bad instant, with where each failed. */
    std::vector<latent_check_state> failed;

    friend bool operator==(const latent_turn&, const latent_turn&) = default;
};

/**
 * @brief Request the trace of one latent object over its last hour.
 */
struct get_latent_trace_request {
    using response_type = struct get_latent_trace_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.ops.get_latent_trace";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The source name of the object. */
    std::string name;

    friend bool operator==(const get_latent_trace_request&,
                           const get_latent_trace_request&) = default;
};

/**
 * @brief The trace of one latent object, and why there is none when the read was refused.
 */
struct get_latent_trace_response {
    /** @brief Whether the read was answered. */
    bool success = false;
    /** @brief Why the read was refused; empty otherwise. */
    std::string message;
    /** @brief The instant the hour ends at. */
    std::chrono::system_clock::time_point as_of;
    /** @brief How each point of the object moved over the hour, in the order of its points; none
     * when the record holds no value of the hour. */
    std::vector<latent_point_path> paths;
    /** @brief The last good grading against the first bad one, within the record's day; absent when
     * no grading turned from green. */
    std::optional<latent_turn> turn;

    friend bool operator==(const get_latent_trace_response&,
                           const get_latent_trace_response&) = default;
};

/**
 * @brief The members of latent_check_state, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_check_state>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"code", &latent_check_state::code},
        ::ores::utility::codec::field{"grade", &latent_check_state::grade},
        ::ores::utility::codec::field{"reason", &latent_check_state::reason},
        ::ores::utility::codec::field{"where", &latent_check_state::where},
    };
}

/**
 * @brief The members of latent_value_point, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_value_point>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"label", &latent_value_point::label},
        ::ores::utility::codec::field{"value", &latent_value_point::value},
    };
}

/**
 * @brief The members of latent_view_state, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_view_state>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &latent_view_state::name},
        ::ores::utility::codec::field{"expected", &latent_view_state::expected},
        ::ores::utility::codec::field{"delivered", &latent_view_state::delivered},
        ::ores::utility::codec::field{"stale", &latent_view_state::stale},
        ::ores::utility::codec::field{"distance", &latent_view_state::distance},
        ::ores::utility::codec::field{"allowed", &latent_view_state::allowed},
        ::ores::utility::codec::field{"noise", &latent_view_state::noise},
        ::ores::utility::codec::field{"wing_widening", &latent_view_state::wing_widening},
        ::ores::utility::codec::field{"expiry_widening", &latent_view_state::expiry_widening},
        ::ores::utility::codec::field{"quote_step", &latent_view_state::quote_step},
        ::ores::utility::codec::field{"missing_probability",
                                      &latent_view_state::missing_probability},
        ::ores::utility::codec::field{"stale_probability", &latent_view_state::stale_probability},
        ::ores::utility::codec::field{"outlier_probability",
                                      &latent_view_state::outlier_probability},
        ::ores::utility::codec::field{"outlier_size", &latent_view_state::outlier_size},
        ::ores::utility::codec::field{"bias", &latent_view_state::bias},
    };
}

/**
 * @brief The members of latent_check_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_check_change>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"at", &latent_check_change::at},
        ::ores::utility::codec::field{"code", &latent_check_change::code},
        ::ores::utility::codec::field{"grade", &latent_check_change::grade},
        ::ores::utility::codec::field{"reason", &latent_check_change::reason},
        ::ores::utility::codec::field{"from", &latent_check_change::from},
    };
}

/**
 * @brief The members of latent_law_factor, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_law_factor>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"variance", &latent_law_factor::variance},
        ::ores::utility::codec::field{"long_run_variance", &latent_law_factor::long_run_variance},
        ::ores::utility::codec::field{"reversion", &latent_law_factor::reversion},
        ::ores::utility::codec::field{"volatility_of_variance",
                                      &latent_law_factor::volatility_of_variance},
        ::ores::utility::codec::field{"correlation", &latent_law_factor::correlation},
    };
}

/**
 * @brief The members of latent_law_slice, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_law_slice>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"theta", &latent_law_slice::theta},
        ::ores::utility::codec::field{"rho", &latent_law_slice::rho},
        ::ores::utility::codec::field{"psi", &latent_law_slice::psi},
    };
}

/**
 * @brief The members of latent_law_expiry, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_law_expiry>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry_id", &latent_law_expiry::expiry_id},
        ::ores::utility::codec::field{"years", &latent_law_expiry::years},
        ::ores::utility::codec::field{"atm_volatility", &latent_law_expiry::atm_volatility},
        ::ores::utility::codec::field{"skew", &latent_law_expiry::skew},
        ::ores::utility::codec::field{"curvature", &latent_law_expiry::curvature},
        ::ores::utility::codec::field{"expansion_skew", &latent_law_expiry::expansion_skew},
        ::ores::utility::codec::field{"expansion_curvature",
                                      &latent_law_expiry::expansion_curvature},
        ::ores::utility::codec::field{"skewness", &latent_law_expiry::skewness},
        ::ores::utility::codec::field{"excess_kurtosis", &latent_law_expiry::excess_kurtosis},
        ::ores::utility::codec::field{"matched", &latent_law_expiry::matched},
        ::ores::utility::codec::field{"held", &latent_law_expiry::held},
        ::ores::utility::codec::field{"held_by", &latent_law_expiry::held_by},
        ::ores::utility::codec::field{"quoted", &latent_law_expiry::quoted},
    };
}

/**
 * @brief The members of latent_law_setting, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_law_setting>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &latent_law_setting::name},
        ::ores::utility::codec::field{"value", &latent_law_setting::value},
        ::ores::utility::codec::field{"set_in", &latent_law_setting::set_in},
        ::ores::utility::codec::field{"bound", &latent_law_setting::bound},
        ::ores::utility::codec::field{"acted", &latent_law_setting::acted},
    };
}

/**
 * @brief The members of latent_law, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_law>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"underlying", &latent_law::underlying},
        ::ores::utility::codec::field{"factors", &latent_law::factors},
        ::ores::utility::codec::field{"factor_correlation", &latent_law::factor_correlation},
        ::ores::utility::codec::field{"skewness", &latent_law::skewness},
        ::ores::utility::codec::field{"excess_kurtosis", &latent_law::excess_kurtosis},
        ::ores::utility::codec::field{"expiries", &latent_law::expiries},
        ::ores::utility::codec::field{"settings", &latent_law::settings},
    };
}

/**
 * @brief The members of latent_object, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_object>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &latent_object::name},
        ::ores::utility::codec::field{"kind", &latent_object::kind},
        ::ores::utility::codec::field{"state", &latent_object::state},
        ::ores::utility::codec::field{"health", &latent_object::health},
        ::ores::utility::codec::field{"reason", &latent_object::reason},
        ::ores::utility::codec::field{"observed_at", &latent_object::observed_at},
        ::ores::utility::codec::field{"watched_since", &latent_object::watched_since},
        ::ores::utility::codec::field{"values", &latent_object::values},
        ::ores::utility::codec::field{"views", &latent_object::views},
        ::ores::utility::codec::field{"checks", &latent_object::checks},
        ::ores::utility::codec::field{"changes", &latent_object::changes},
        ::ores::utility::codec::field{"law", &latent_object::law},
    };
}

/**
 * @brief The members of get_latent_market_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_latent_market_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &get_latent_market_request::kind},
    };
}

/**
 * @brief The members of get_latent_market_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_latent_market_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_latent_market_response::success},
        ::ores::utility::codec::field{"message", &get_latent_market_response::message},
        ::ores::utility::codec::field{"as_of", &get_latent_market_response::as_of},
        ::ores::utility::codec::field{"objects", &get_latent_market_response::objects},
    };
}

/**
 * @brief The members of latent_point_at, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_point_at>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"at", &latent_point_at::at},
        ::ores::utility::codec::field{"value", &latent_point_at::value},
    };
}

/**
 * @brief The members of latent_point_path, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_point_path>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"label", &latent_point_path::label},
        ::ores::utility::codec::field{"points", &latent_point_path::points},
    };
}

/**
 * @brief The members of latent_turn, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<latent_turn>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"last_good_at", &latent_turn::last_good_at},
        ::ores::utility::codec::field{"first_bad_at", &latent_turn::first_bad_at},
        ::ores::utility::codec::field{"last_good", &latent_turn::last_good},
        ::ores::utility::codec::field{"first_bad", &latent_turn::first_bad},
        ::ores::utility::codec::field{"failed", &latent_turn::failed},
    };
}

/**
 * @brief The members of get_latent_trace_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_latent_trace_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &get_latent_trace_request::name},
    };
}

/**
 * @brief The members of get_latent_trace_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_latent_trace_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_latent_trace_response::success},
        ::ores::utility::codec::field{"message", &get_latent_trace_response::message},
        ::ores::utility::codec::field{"as_of", &get_latent_trace_response::as_of},
        ::ores::utility::codec::field{"paths", &get_latent_trace_response::paths},
        ::ores::utility::codec::field{"turn", &get_latent_trace_response::turn},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_check_state> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_check_state& v);
    static ores::synthetic::messaging::latent_check_state read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_check_state& v);
    static ores::synthetic::messaging::latent_check_state
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_value_point> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_value_point& v);
    static ores::synthetic::messaging::latent_value_point read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_value_point& v);
    static ores::synthetic::messaging::latent_value_point
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_view_state> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_view_state& v);
    static ores::synthetic::messaging::latent_view_state read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_view_state& v);
    static ores::synthetic::messaging::latent_view_state
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_check_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_check_change& v);
    static ores::synthetic::messaging::latent_check_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_check_change& v);
    static ores::synthetic::messaging::latent_check_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_law_factor> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_law_factor& v);
    static ores::synthetic::messaging::latent_law_factor read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_law_factor& v);
    static ores::synthetic::messaging::latent_law_factor
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_law_slice> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_law_slice& v);
    static ores::synthetic::messaging::latent_law_slice read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_law_slice& v);
    static ores::synthetic::messaging::latent_law_slice
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_law_expiry> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_law_expiry& v);
    static ores::synthetic::messaging::latent_law_expiry read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_law_expiry& v);
    static ores::synthetic::messaging::latent_law_expiry
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_law_setting> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_law_setting& v);
    static ores::synthetic::messaging::latent_law_setting read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_law_setting& v);
    static ores::synthetic::messaging::latent_law_setting
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_law> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_law& v);
    static ores::synthetic::messaging::latent_law read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_law& v);
    static ores::synthetic::messaging::latent_law read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_object> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_object& v);
    static ores::synthetic::messaging::latent_object read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_object& v);
    static ores::synthetic::messaging::latent_object read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_latent_market_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::get_latent_market_request& v);
    static ores::synthetic::messaging::get_latent_market_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_latent_market_request& v);
    static ores::synthetic::messaging::get_latent_market_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_latent_market_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::get_latent_market_response& v);
    static ores::synthetic::messaging::get_latent_market_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_latent_market_response& v);
    static ores::synthetic::messaging::get_latent_market_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_point_at> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_point_at& v);
    static ores::synthetic::messaging::latent_point_at read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_point_at& v);
    static ores::synthetic::messaging::latent_point_at
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_point_path> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_point_path& v);
    static ores::synthetic::messaging::latent_point_path read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_point_path& v);
    static ores::synthetic::messaging::latent_point_path
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::latent_turn> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::latent_turn& v);
    static ores::synthetic::messaging::latent_turn read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::latent_turn& v);
    static ores::synthetic::messaging::latent_turn read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::get_latent_trace_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::get_latent_trace_request& v);
    static ores::synthetic::messaging::get_latent_trace_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::get_latent_trace_request& v);
    static ores::synthetic::messaging::get_latent_trace_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_latent_trace_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::get_latent_trace_response& v);
    static ores::synthetic::messaging::get_latent_trace_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_latent_trace_response& v);
    static ores::synthetic::messaging::get_latent_trace_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
