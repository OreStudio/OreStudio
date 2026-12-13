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
#ifndef ORES_MARKETDATA_API_MESSAGING_FX_VOL_SURFACE_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_FX_VOL_SURFACE_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::marketdata::messaging {

/**
 * @brief How far one quoted pillar is from the calibrated surface.
 */
struct fx_vol_pillar_fit {
    std::string point;
    std::string expiry;
    std::string label;
    double quoted = 0.0;
    double fitted = 0.0;
    double error = 0.0;
    bool beyond_tolerance = false;
    /**
     * @brief The source quote of the pillar farthest from the fitted value, as an exclusion names
     * it: series=<series id>&point=1Y/25RR. A pillar mixes the quotes of its sources, so an outlier
     * of one source pulls the mix, and this names the quote to exclude.
     */
    std::string worst_quote;

    friend bool operator==(const fx_vol_pillar_fit&, const fx_vol_pillar_fit&) = default;
};

/**
 * @brief The eSSVI slice one expiry was fitted to: its ATM total variance theta, its skew rho
 * and its curvature psi.
 */
struct fx_vol_expiry_fit {
    std::string expiry;
    double theta = 0.0;
    double rho = 0.0;
    double psi = 0.0;

    friend bool operator==(const fx_vol_expiry_fit&, const fx_vol_expiry_fit&) = default;
};

/**
 * @brief One point of the candidate's grid, as written to the output series.
 */
struct fx_vol_grid_point {
    std::string expiry;
    std::string strike;
    double log_moneyness = 0.0;
    double volatility = 0.0;

    friend bool operator==(const fx_vol_grid_point&, const fx_vol_grid_point&) = default;
};

/**
 * @brief One arbitrage condition the calibrated surface breaks.
 */
struct fx_vol_violation {
    std::string kind;
    std::string expiry;
    std::string description;

    friend bool operator==(const fx_vol_violation&, const fx_vol_violation&) = default;
};

/**
 * @brief A pillar no contributor quoted at the as-of, with the series it read.
 */
struct fx_vol_missing_pillar {
    std::string point;
    std::vector<std::string> series_ids;

    friend bool operator==(const fx_vol_missing_pillar&, const fx_vol_missing_pillar&) = default;
};

/**
 * @brief Calibrates one FX volatility surface blueprint of the caller's party at an as-of and
 * writes the candidate. The recipe is checked before any quote is read. A refusal names what
 * failed, and writes nothing.
 */
struct calibrate_fx_vol_surface_request {
    using response_type = struct calibrate_fx_vol_surface_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.calibrate_fx_vol_surface";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The blueprint to calibrate.
     */
    std::string blueprint_id;
    /**
     * @brief The instant the calibration reads its quotes and forwards at.
     */
    std::chrono::system_clock::time_point as_of;

    friend bool operator==(const calibrate_fx_vol_surface_request&,
                           const calibrate_fx_vol_surface_request&) = default;
};

/**
 * @brief The candidate the calibration wrote, or why it refused.
 */
struct calibrate_fx_vol_surface_response {
    bool success = false;
    std::string message;
    std::string calibration_id;
    std::string blueprint_name;
    int blueprint_version = 0;
    std::chrono::system_clock::time_point as_of;
    std::string forward_publish_id;
    std::vector<fx_vol_expiry_fit> expiries;
    bool converged = false;
    double max_abs_error = 0.0;
    std::vector<fx_vol_pillar_fit> pillars;
    std::vector<fx_vol_grid_point> grid;
    std::vector<fx_vol_violation> violations;
    std::vector<fx_vol_missing_pillar> missing;
    /**
     * @brief The as-of of the published surface the candidate writes again, when a party's roll
     * forward stands for the blueprint and the as-of. Empty for a fitted candidate.
     *
     * A rolled candidate fits nothing: its expiries, pillars and errors are the published
     * calibration's, so the checker reads the quality of the surface it is asked to publish again.
     */
    std::optional<std::chrono::system_clock::time_point> rolled_forward_from;

    friend bool operator==(const calibrate_fx_vol_surface_response&,
                           const calibrate_fx_vol_surface_response&) = default;
};

/**
 * @brief Raises, or applies, the publish of a calibrated surface of the caller's party. A call that
 * names no approved request raises a marketdata.fx_vol_surface_publish request for the calibration
 * of the blueprint at the as-of, and records its checks for the decider. A call that names the
 * approved request publishes that calibration and ends the set it replaces. A blueprint with no
 * calibration at the as-of is refused, and nothing is written.
 */
struct publish_fx_vol_surface_request {
    using response_type = struct publish_fx_vol_surface_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.publish_fx_vol_surface";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string blueprint_id;
    std::chrono::system_clock::time_point as_of;
    /**
     * @brief The approved request this call applies, or empty to raise one.
     */
    std::string approval_request_id = "";
    /**
     * @brief Why the surface should be published, for the decider to read.
     */
    std::string reason = "";

    friend bool operator==(const publish_fx_vol_surface_request&,
                           const publish_fx_vol_surface_request&) = default;
};

/**
 * @brief What the call did: raised a request, published a surface, or refused and why.
 */
struct publish_fx_vol_surface_response {
    bool success = false;
    std::string message;
    std::string approval_request_id;
    std::string state_code;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::string published_by;

    friend bool operator==(const publish_fx_vol_surface_response&,
                           const publish_fx_vol_surface_response&) = default;
};

/**
 * @brief Reads the subject of a surface publish request: the candidate it authorises, the checks
 * the raise recorded, and what has happened to it since.
 */
struct get_fx_vol_surface_publish_subject_request {
    using response_type = struct get_fx_vol_surface_publish_subject_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.get_fx_vol_surface_publish_subject";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string approval_request_id;

    friend bool operator==(const get_fx_vol_surface_publish_subject_request&,
                           const get_fx_vol_surface_publish_subject_request&) = default;
};

/**
 * @brief The subject of a surface publish request, or why it cannot be read.
 */
struct get_fx_vol_surface_publish_subject_response {
    bool success = false;
    std::string message;
    std::string approval_request_id;
    std::string state_code;
    std::string blueprint_name;
    std::string party_id;
    std::chrono::system_clock::time_point as_of;
    std::string calibration_id;
    int calibration_version = 0;
    bool converged = false;
    double max_abs_error = 0.0;
    int pillars_beyond_tolerance = 0;
    int violation_count = 0;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::string published_by;
    std::optional<std::chrono::system_clock::time_point> superseded_at;
    std::string superseded_by_request_id;

    friend bool operator==(const get_fx_vol_surface_publish_subject_response&,
                           const get_fx_vol_surface_publish_subject_response&) = default;
};

/**
 * @brief One point of a published surface: its expiry, its strike and its volatility.
 */
struct fx_vol_surface_point {
    std::string expiry;
    std::string strike;
    double volatility = 0.0;

    friend bool operator==(const fx_vol_surface_point&, const fx_vol_surface_point&) = default;
};

/**
 * @brief The state of the publish record the answer was read from.
 */
struct surface_state {
    /**
     * @brief The publish record the surface was read from.
     */
    std::string publish_id;
    /**
     * @brief `published`, `withdrawn` or `superseded`.
     *
     * The state is read from the record's own facts rather than stored beside them,
     * so the two cannot disagree. A withdrawn set is still the set the as-of
     * resolves, which is why the grid is answered and the state says it left use.
     */
    std::string state_code;
    /**
     * @brief The instant the set left use, or nothing while it is in use.
     */
    std::optional<std::chrono::system_clock::time_point> ended_at;
    /**
     * @brief The account that took the set out of use, or empty while it is in use.
     *
     * A supersession is written by the successor's publish and not by a person, so
     * the account is stated for a withdrawal and left empty for a supersession.
     */
    std::string ended_by = "";

    friend bool operator==(const surface_state&, const surface_state&) = default;
};

/**
 * @brief The expiries, the strikes and the points of one published surface.
 */
struct surface_grid {
    /**
     * @brief The expiries the answer holds, shortest first.
     */
    std::vector<std::string> expiries;
    /**
     * @brief The strikes the answer holds, in the blueprint's order.
     */
    std::vector<std::string> strikes;
    /**
     * @brief The points, expiry by expiry, each expiry's strikes in order.
     */
    std::vector<fx_vol_surface_point> points;

    friend bool operator==(const surface_grid&, const surface_grid&) = default;
};

/**
 * @brief Reads the published surface of a blueprint of the caller's party: the newest published set
 * at or before the as-of, exactly as it was published. Naming an expiry reads that expiry across
 * the strikes; naming a strike reads that strike across the expiries. A candidate is never read.
 */
struct get_published_fx_vol_surface_request {
    using response_type = struct get_published_fx_vol_surface_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.get_published_fx_vol_surface";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string blueprint_id;
    std::chrono::system_clock::time_point as_of;
    /**
     * @brief The expiry to slice at, such as 3M, or empty for every expiry.
     */
    std::string expiry = "";
    /**
     * @brief The strike to slice at, such as ATM or DEL/Spot/Put/25, or empty for every strike.
     */
    std::string strike = "";

    friend bool operator==(const get_published_fx_vol_surface_request&,
                           const get_published_fx_vol_surface_request&) = default;
};

/**
 * @brief The published surface, or the slice of it asked for, and the publish it answers from.
 */
struct get_published_fx_vol_surface_response {
    bool success = false;
    std::string message;
    std::string blueprint_name;
    /**
     * @brief The smile model the surface was calibrated with, such as ssvi.
     */
    std::string model;
    /**
     * @brief What a strike column means: `delta` when the strikes are delta codes,
     * `absolute` when they are levels.
     */
    std::string strike_convention;
    /**
     * @brief The delta convention the strikes were quoted under, such as spot or
     * forward, and whether they are premium-adjusted. Empty when the strikes are
     * levels.
     */
    std::string delta_type;
    /**
     * @brief The server's verdict on the publish's age, not a threshold for a
     * client to apply.
     */
    bool stale = false;
    std::string publish_request_id;
    std::chrono::system_clock::time_point as_of;
    /**
     * @brief The series the surface is published into.
     *
     * Every publish of a blueprint writes this series, so it names the surface a
     * slice belongs to rather than the publish the answer answers from.
     */
    std::string series_id;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::string published_by;
    std::optional<std::chrono::system_clock::time_point> superseded_at;
    /**
     * @brief The record the grid was read from, and whether it is still in use.
     *
     * The grid answers from one record and the record is what a screen names when
     * it takes the set out of use, so the record's own id and its state travel
     * together and not as four loose members.
     */
    surface_state state;
    /**
     * @brief The expiries, the strikes and the fitted volatility at each.
     */
    surface_grid grid;

    friend bool operator==(const get_published_fx_vol_surface_response&,
                           const get_published_fx_vol_surface_response&) = default;
};

/**
 * @brief One published surface as the list draws it: what it was fitted to, when
 * it was published, by whom, and the state it is in.
 *
 * The state is read from the record's own facts and is not stored: a surface
 * ends by being superseded, so an instant with the request that replaced it is
 * what says a set is no longer the one in use.
 */
struct published_fx_vol_surface {
    std::string publish_id;
    /**
     * @brief The approval request whose subject this surface is.
     */
    std::string request_id;
    /**
     * @brief The act of publishing the set belongs to, or empty for a set published
     * before an act was recorded.
     */
    std::string publication_id = "";
    std::string party_id;
    /**
     * @brief The party's short code, so a row names its party rather than its id.
     */
    std::string party;
    std::string blueprint_id;
    std::string blueprint_name;
    std::string base_currency_code;
    std::string quote_currency_code;
    std::string smile_model;
    std::string output_series_id;
    /**
     * @brief The series the surface was published into, which is the key its points
     * are read back under.
     */
    std::string series_uri;
    std::string calibration_id;
    std::uint32_t calibration_version = 0;
    bool converged = false;
    /**
     * @brief The largest absolute error of the fit, so a row states how well the
     * surface fits the quotes it was built from.
     */
    double max_abs_error = 0.0;
    std::uint32_t pillars_beyond_tolerance = 0;
    std::uint32_t violation_count = 0;
    std::chrono::system_clock::time_point as_of;
    std::string published_by;
    std::chrono::system_clock::time_point published_at;
    /**
     * @brief `published` while the set is the one in use, `superseded` once a later
     * set of the same series replaced it.
     */
    std::string state_code;
    std::optional<std::chrono::system_clock::time_point> superseded_at;
    std::string superseded_by_request_id = "";
    std::optional<std::chrono::system_clock::time_point> superseded_as_of;

    friend bool operator==(const published_fx_vol_surface&,
                           const published_fx_vol_surface&) = default;
};

/**
 * @brief The shape of one published set, for the small plot of its line in the
 * list: the at the money
 * volatility of each expiry, in the order of the expiries.
 *
 * It travels beside the rows and not in them: a set whose points do not read
 * has no shape, and its row is whole without one.
 */
struct published_fx_vol_surface_shape {
    std::string publish_id;
    std::vector<double> values;

    friend bool operator==(const published_fx_vol_surface_shape&,
                           const published_fx_vol_surface_shape&) = default;
};

/**
 * @brief The published surfaces the filters select, newest first.
 *
 * The total is the size of the whole filtered set and not of the page, so a
 * screen can page without a second read.
 */
struct list_published_fx_vol_surfaces_request {
    using response_type = struct list_published_fx_vol_surfaces_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.list_published_fx_vol_surfaces";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The party whose surfaces are wanted. Empty asks across the parties the
     * caller can see.
     */
    std::string party_id = "";
    /**
     * @brief Text the blueprint's name must hold, matched without case. Empty
     * matches every surface.
     */
    std::string search = "";
    /**
     * @brief Whether a superseded surface is drawn beside the one in use.
     */
    bool include_ended = false;
    /**
     * @brief The act of publishing whose surfaces are wanted. Empty asks for the
     * surfaces of every act, so an act page reads the surface sets it moved in one
     * call.
     */
    std::string publication_id = "";
    /**
     * @brief The surfaces wanted, by their own ids, so a screen that holds the produced
     * objects of one health reads their surfaces in one call. Empty asks for every surface.
     */
    std::vector<std::string> publish_id_one_of;
    std::uint32_t offset = 0;
    std::uint32_t limit = 50;

    friend bool operator==(const list_published_fx_vol_surfaces_request&,
                           const list_published_fx_vol_surfaces_request&) = default;
};

/**
 * @brief The rows of the published surface list, the one in use first and
 * newest published instant first within each state.
 */
struct list_published_fx_vol_surfaces_response {
    std::vector<published_fx_vol_surface> surfaces;
    /**
     * @brief The shape of each row of the page that has one, by its publish id.
     */
    std::vector<published_fx_vol_surface_shape> shapes;
    std::uint32_t total = 0;
    bool success = false;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_published_fx_vol_surfaces_response&,
                           const list_published_fx_vol_surfaces_response&) = default;
};

/**
 * @brief The members of fx_vol_pillar_fit, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_pillar_fit>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"point", &fx_vol_pillar_fit::point},
        ::ores::utility::codec::field{"expiry", &fx_vol_pillar_fit::expiry},
        ::ores::utility::codec::field{"label", &fx_vol_pillar_fit::label},
        ::ores::utility::codec::field{"quoted", &fx_vol_pillar_fit::quoted},
        ::ores::utility::codec::field{"fitted", &fx_vol_pillar_fit::fitted},
        ::ores::utility::codec::field{"error", &fx_vol_pillar_fit::error},
        ::ores::utility::codec::field{"beyond_tolerance", &fx_vol_pillar_fit::beyond_tolerance},
        ::ores::utility::codec::field{"worst_quote", &fx_vol_pillar_fit::worst_quote},
    };
}

/**
 * @brief The members of fx_vol_expiry_fit, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_expiry_fit>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &fx_vol_expiry_fit::expiry},
        ::ores::utility::codec::field{"theta", &fx_vol_expiry_fit::theta},
        ::ores::utility::codec::field{"rho", &fx_vol_expiry_fit::rho},
        ::ores::utility::codec::field{"psi", &fx_vol_expiry_fit::psi},
    };
}

/**
 * @brief The members of fx_vol_grid_point, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_grid_point>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &fx_vol_grid_point::expiry},
        ::ores::utility::codec::field{"strike", &fx_vol_grid_point::strike},
        ::ores::utility::codec::field{"log_moneyness", &fx_vol_grid_point::log_moneyness},
        ::ores::utility::codec::field{"volatility", &fx_vol_grid_point::volatility},
    };
}

/**
 * @brief The members of fx_vol_violation, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_violation>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &fx_vol_violation::kind},
        ::ores::utility::codec::field{"expiry", &fx_vol_violation::expiry},
        ::ores::utility::codec::field{"description", &fx_vol_violation::description},
    };
}

/**
 * @brief The members of fx_vol_missing_pillar, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_missing_pillar>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"point", &fx_vol_missing_pillar::point},
        ::ores::utility::codec::field{"series_ids", &fx_vol_missing_pillar::series_ids},
    };
}

/**
 * @brief The members of calibrate_fx_vol_surface_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calibrate_fx_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &calibrate_fx_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &calibrate_fx_vol_surface_request::as_of},
    };
}

/**
 * @brief The members of calibrate_fx_vol_surface_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calibrate_fx_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &calibrate_fx_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &calibrate_fx_vol_surface_response::message},
        ::ores::utility::codec::field{"calibration_id",
                                      &calibrate_fx_vol_surface_response::calibration_id},
        ::ores::utility::codec::field{"blueprint_name",
                                      &calibrate_fx_vol_surface_response::blueprint_name},
        ::ores::utility::codec::field{"blueprint_version",
                                      &calibrate_fx_vol_surface_response::blueprint_version},
        ::ores::utility::codec::field{"as_of", &calibrate_fx_vol_surface_response::as_of},
        ::ores::utility::codec::field{"forward_publish_id",
                                      &calibrate_fx_vol_surface_response::forward_publish_id},
        ::ores::utility::codec::field{"expiries", &calibrate_fx_vol_surface_response::expiries},
        ::ores::utility::codec::field{"converged", &calibrate_fx_vol_surface_response::converged},
        ::ores::utility::codec::field{"max_abs_error",
                                      &calibrate_fx_vol_surface_response::max_abs_error},
        ::ores::utility::codec::field{"pillars", &calibrate_fx_vol_surface_response::pillars},
        ::ores::utility::codec::field{"grid", &calibrate_fx_vol_surface_response::grid},
        ::ores::utility::codec::field{"violations", &calibrate_fx_vol_surface_response::violations},
        ::ores::utility::codec::field{"missing", &calibrate_fx_vol_surface_response::missing},
        ::ores::utility::codec::field{"rolled_forward_from",
                                      &calibrate_fx_vol_surface_response::rolled_forward_from},
    };
}

/**
 * @brief The members of publish_fx_vol_surface_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_fx_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &publish_fx_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &publish_fx_vol_surface_request::as_of},
        ::ores::utility::codec::field{"approval_request_id",
                                      &publish_fx_vol_surface_request::approval_request_id},
        ::ores::utility::codec::field{"reason", &publish_fx_vol_surface_request::reason},
    };
}

/**
 * @brief The members of publish_fx_vol_surface_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_fx_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &publish_fx_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &publish_fx_vol_surface_response::message},
        ::ores::utility::codec::field{"approval_request_id",
                                      &publish_fx_vol_surface_response::approval_request_id},
        ::ores::utility::codec::field{"state_code", &publish_fx_vol_surface_response::state_code},
        ::ores::utility::codec::field{"published_at",
                                      &publish_fx_vol_surface_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &publish_fx_vol_surface_response::published_by},
    };
}

/**
 * @brief The members of get_fx_vol_surface_publish_subject_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_fx_vol_surface_publish_subject_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{
            "approval_request_id",
            &get_fx_vol_surface_publish_subject_request::approval_request_id},
    };
}

/**
 * @brief The members of get_fx_vol_surface_publish_subject_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_fx_vol_surface_publish_subject_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success",
                                      &get_fx_vol_surface_publish_subject_response::success},
        ::ores::utility::codec::field{"message",
                                      &get_fx_vol_surface_publish_subject_response::message},
        ::ores::utility::codec::field{
            "approval_request_id",
            &get_fx_vol_surface_publish_subject_response::approval_request_id},
        ::ores::utility::codec::field{"state_code",
                                      &get_fx_vol_surface_publish_subject_response::state_code},
        ::ores::utility::codec::field{"blueprint_name",
                                      &get_fx_vol_surface_publish_subject_response::blueprint_name},
        ::ores::utility::codec::field{"party_id",
                                      &get_fx_vol_surface_publish_subject_response::party_id},
        ::ores::utility::codec::field{"as_of", &get_fx_vol_surface_publish_subject_response::as_of},
        ::ores::utility::codec::field{"calibration_id",
                                      &get_fx_vol_surface_publish_subject_response::calibration_id},
        ::ores::utility::codec::field{
            "calibration_version",
            &get_fx_vol_surface_publish_subject_response::calibration_version},
        ::ores::utility::codec::field{"converged",
                                      &get_fx_vol_surface_publish_subject_response::converged},
        ::ores::utility::codec::field{"max_abs_error",
                                      &get_fx_vol_surface_publish_subject_response::max_abs_error},
        ::ores::utility::codec::field{
            "pillars_beyond_tolerance",
            &get_fx_vol_surface_publish_subject_response::pillars_beyond_tolerance},
        ::ores::utility::codec::field{
            "violation_count", &get_fx_vol_surface_publish_subject_response::violation_count},
        ::ores::utility::codec::field{"published_at",
                                      &get_fx_vol_surface_publish_subject_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &get_fx_vol_surface_publish_subject_response::published_by},
        ::ores::utility::codec::field{"superseded_at",
                                      &get_fx_vol_surface_publish_subject_response::superseded_at},
        ::ores::utility::codec::field{
            "superseded_by_request_id",
            &get_fx_vol_surface_publish_subject_response::superseded_by_request_id},
    };
}

/**
 * @brief The members of fx_vol_surface_point, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fx_vol_surface_point>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &fx_vol_surface_point::expiry},
        ::ores::utility::codec::field{"strike", &fx_vol_surface_point::strike},
        ::ores::utility::codec::field{"volatility", &fx_vol_surface_point::volatility},
    };
}

/**
 * @brief The members of surface_state, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_state>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &surface_state::publish_id},
        ::ores::utility::codec::field{"state_code", &surface_state::state_code},
        ::ores::utility::codec::field{"ended_at", &surface_state::ended_at},
        ::ores::utility::codec::field{"ended_by", &surface_state::ended_by},
    };
}

/**
 * @brief The members of surface_grid, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_grid>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiries", &surface_grid::expiries},
        ::ores::utility::codec::field{"strikes", &surface_grid::strikes},
        ::ores::utility::codec::field{"points", &surface_grid::points},
    };
}

/**
 * @brief The members of get_published_fx_vol_surface_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_published_fx_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &get_published_fx_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &get_published_fx_vol_surface_request::as_of},
        ::ores::utility::codec::field{"expiry", &get_published_fx_vol_surface_request::expiry},
        ::ores::utility::codec::field{"strike", &get_published_fx_vol_surface_request::strike},
    };
}

/**
 * @brief The members of get_published_fx_vol_surface_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_published_fx_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_published_fx_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &get_published_fx_vol_surface_response::message},
        ::ores::utility::codec::field{"blueprint_name",
                                      &get_published_fx_vol_surface_response::blueprint_name},
        ::ores::utility::codec::field{"model", &get_published_fx_vol_surface_response::model},
        ::ores::utility::codec::field{"strike_convention",
                                      &get_published_fx_vol_surface_response::strike_convention},
        ::ores::utility::codec::field{"delta_type",
                                      &get_published_fx_vol_surface_response::delta_type},
        ::ores::utility::codec::field{"stale", &get_published_fx_vol_surface_response::stale},
        ::ores::utility::codec::field{"publish_request_id",
                                      &get_published_fx_vol_surface_response::publish_request_id},
        ::ores::utility::codec::field{"as_of", &get_published_fx_vol_surface_response::as_of},
        ::ores::utility::codec::field{"series_id",
                                      &get_published_fx_vol_surface_response::series_id},
        ::ores::utility::codec::field{"published_at",
                                      &get_published_fx_vol_surface_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &get_published_fx_vol_surface_response::published_by},
        ::ores::utility::codec::field{"superseded_at",
                                      &get_published_fx_vol_surface_response::superseded_at},
        ::ores::utility::codec::field{"state", &get_published_fx_vol_surface_response::state},
        ::ores::utility::codec::field{"grid", &get_published_fx_vol_surface_response::grid},
    };
}

/**
 * @brief The members of published_fx_vol_surface, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_fx_vol_surface>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &published_fx_vol_surface::publish_id},
        ::ores::utility::codec::field{"request_id", &published_fx_vol_surface::request_id},
        ::ores::utility::codec::field{"publication_id", &published_fx_vol_surface::publication_id},
        ::ores::utility::codec::field{"party_id", &published_fx_vol_surface::party_id},
        ::ores::utility::codec::field{"party", &published_fx_vol_surface::party},
        ::ores::utility::codec::field{"blueprint_id", &published_fx_vol_surface::blueprint_id},
        ::ores::utility::codec::field{"blueprint_name", &published_fx_vol_surface::blueprint_name},
        ::ores::utility::codec::field{"base_currency_code",
                                      &published_fx_vol_surface::base_currency_code},
        ::ores::utility::codec::field{"quote_currency_code",
                                      &published_fx_vol_surface::quote_currency_code},
        ::ores::utility::codec::field{"smile_model", &published_fx_vol_surface::smile_model},
        ::ores::utility::codec::field{"output_series_id",
                                      &published_fx_vol_surface::output_series_id},
        ::ores::utility::codec::field{"series_uri", &published_fx_vol_surface::series_uri},
        ::ores::utility::codec::field{"calibration_id", &published_fx_vol_surface::calibration_id},
        ::ores::utility::codec::field{"calibration_version",
                                      &published_fx_vol_surface::calibration_version},
        ::ores::utility::codec::field{"converged", &published_fx_vol_surface::converged},
        ::ores::utility::codec::field{"max_abs_error", &published_fx_vol_surface::max_abs_error},
        ::ores::utility::codec::field{"pillars_beyond_tolerance",
                                      &published_fx_vol_surface::pillars_beyond_tolerance},
        ::ores::utility::codec::field{"violation_count",
                                      &published_fx_vol_surface::violation_count},
        ::ores::utility::codec::field{"as_of", &published_fx_vol_surface::as_of},
        ::ores::utility::codec::field{"published_by", &published_fx_vol_surface::published_by},
        ::ores::utility::codec::field{"published_at", &published_fx_vol_surface::published_at},
        ::ores::utility::codec::field{"state_code", &published_fx_vol_surface::state_code},
        ::ores::utility::codec::field{"superseded_at", &published_fx_vol_surface::superseded_at},
        ::ores::utility::codec::field{"superseded_by_request_id",
                                      &published_fx_vol_surface::superseded_by_request_id},
        ::ores::utility::codec::field{"superseded_as_of",
                                      &published_fx_vol_surface::superseded_as_of},
    };
}

/**
 * @brief The members of published_fx_vol_surface_shape, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_fx_vol_surface_shape>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &published_fx_vol_surface_shape::publish_id},
        ::ores::utility::codec::field{"values", &published_fx_vol_surface_shape::values},
    };
}

/**
 * @brief The members of list_published_fx_vol_surfaces_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_published_fx_vol_surfaces_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id",
                                      &list_published_fx_vol_surfaces_request::party_id},
        ::ores::utility::codec::field{"search", &list_published_fx_vol_surfaces_request::search},
        ::ores::utility::codec::field{"include_ended",
                                      &list_published_fx_vol_surfaces_request::include_ended},
        ::ores::utility::codec::field{"publication_id",
                                      &list_published_fx_vol_surfaces_request::publication_id},
        ::ores::utility::codec::field{"publish_id_one_of",
                                      &list_published_fx_vol_surfaces_request::publish_id_one_of},
        ::ores::utility::codec::field{"offset", &list_published_fx_vol_surfaces_request::offset},
        ::ores::utility::codec::field{"limit", &list_published_fx_vol_surfaces_request::limit},
    };
}

/**
 * @brief The members of list_published_fx_vol_surfaces_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_published_fx_vol_surfaces_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"surfaces",
                                      &list_published_fx_vol_surfaces_response::surfaces},
        ::ores::utility::codec::field{"shapes", &list_published_fx_vol_surfaces_response::shapes},
        ::ores::utility::codec::field{"total", &list_published_fx_vol_surfaces_response::total},
        ::ores::utility::codec::field{"success", &list_published_fx_vol_surfaces_response::success},
        ::ores::utility::codec::field{"message", &list_published_fx_vol_surfaces_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_pillar_fit> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_pillar_fit& v);
    static ores::marketdata::messaging::fx_vol_pillar_fit read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_pillar_fit& v);
    static ores::marketdata::messaging::fx_vol_pillar_fit
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_expiry_fit> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_expiry_fit& v);
    static ores::marketdata::messaging::fx_vol_expiry_fit read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_expiry_fit& v);
    static ores::marketdata::messaging::fx_vol_expiry_fit
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_grid_point> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_grid_point& v);
    static ores::marketdata::messaging::fx_vol_grid_point read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_grid_point& v);
    static ores::marketdata::messaging::fx_vol_grid_point
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_violation> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_violation& v);
    static ores::marketdata::messaging::fx_vol_violation read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_violation& v);
    static ores::marketdata::messaging::fx_vol_violation
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_missing_pillar> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_missing_pillar& v);
    static ores::marketdata::messaging::fx_vol_missing_pillar read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_missing_pillar& v);
    static ores::marketdata::messaging::fx_vol_missing_pillar
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::calibrate_fx_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::calibrate_fx_vol_surface_request& v);
    static ores::marketdata::messaging::calibrate_fx_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::calibrate_fx_vol_surface_request& v);
    static ores::marketdata::messaging::calibrate_fx_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::calibrate_fx_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::calibrate_fx_vol_surface_response& v);
    static ores::marketdata::messaging::calibrate_fx_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::calibrate_fx_vol_surface_response& v);
    static ores::marketdata::messaging::calibrate_fx_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publish_fx_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::publish_fx_vol_surface_request& v);
    static ores::marketdata::messaging::publish_fx_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::publish_fx_vol_surface_request& v);
    static ores::marketdata::messaging::publish_fx_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publish_fx_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::publish_fx_vol_surface_response& v);
    static ores::marketdata::messaging::publish_fx_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::publish_fx_vol_surface_response& v);
    static ores::marketdata::messaging::publish_fx_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request& v);
    static ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request& v);
    static ores::marketdata::messaging::get_fx_vol_surface_publish_subject_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response& v);
    static ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response& v);
    static ores::marketdata::messaging::get_fx_vol_surface_publish_subject_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fx_vol_surface_point> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fx_vol_surface_point& v);
    static ores::marketdata::messaging::fx_vol_surface_point read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fx_vol_surface_point& v);
    static ores::marketdata::messaging::fx_vol_surface_point
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::surface_state> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_state& v);
    static ores::marketdata::messaging::surface_state read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::surface_state& v);
    static ores::marketdata::messaging::surface_state read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::surface_grid> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_grid& v);
    static ores::marketdata::messaging::surface_grid read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::surface_grid& v);
    static ores::marketdata::messaging::surface_grid read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_published_fx_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_published_fx_vol_surface_request& v);
    static ores::marketdata::messaging::get_published_fx_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_published_fx_vol_surface_request& v);
    static ores::marketdata::messaging::get_published_fx_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_published_fx_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_published_fx_vol_surface_response& v);
    static ores::marketdata::messaging::get_published_fx_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_published_fx_vol_surface_response& v);
    static ores::marketdata::messaging::get_published_fx_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::published_fx_vol_surface> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::published_fx_vol_surface& v);
    static ores::marketdata::messaging::published_fx_vol_surface read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::published_fx_vol_surface& v);
    static ores::marketdata::messaging::published_fx_vol_surface
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::published_fx_vol_surface_shape> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::published_fx_vol_surface_shape& v);
    static ores::marketdata::messaging::published_fx_vol_surface_shape
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::published_fx_vol_surface_shape& v);
    static ores::marketdata::messaging::published_fx_vol_surface_shape
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_published_fx_vol_surfaces_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_published_fx_vol_surfaces_request& v);
    static ores::marketdata::messaging::list_published_fx_vol_surfaces_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_published_fx_vol_surfaces_request& v);
    static ores::marketdata::messaging::list_published_fx_vol_surfaces_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_published_fx_vol_surfaces_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_published_fx_vol_surfaces_response& v);
    static ores::marketdata::messaging::list_published_fx_vol_surfaces_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_published_fx_vol_surfaces_response& v);
    static ores::marketdata::messaging::list_published_fx_vol_surfaces_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
