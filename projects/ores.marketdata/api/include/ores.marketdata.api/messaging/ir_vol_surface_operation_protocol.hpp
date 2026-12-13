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
#ifndef ORES_MARKETDATA_API_MESSAGING_IR_VOL_SURFACE_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_IR_VOL_SURFACE_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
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

namespace ores::marketdata::messaging {

/**
 * @brief The smile fitted to one cell's quotes, an eSSVI slice: its level at the money, its rho
 * and its psi, and how far its quotes are from it.
 */
struct ir_vol_cell_fit {
    std::string expiry;
    std::string term;
    /**
     * @brief The normal volatility at the money, which is the cell's smile at a distance of zero.
     */
    double at_money = 0.0;
    /**
     * @brief The slice's rho, the sign and share of its skew, in (-1, 1).
     */
    double rho = 0.0;
    /**
     * @brief The slice's psi, theta times its curvature phi, in total normal variance per unit of
     * money.
     */
    double psi = 0.0;
    /**
     * @brief The largest absolute error of a quote of this cell, in volatility.
     */
    double max_error = 0.0;
    bool beyond_tolerance = false;
    /**
     * @brief How many of the cell's strike levels were quoted and fitted.
     */
    int quotes = 0;
    /**
     * @brief The address of the quote the smile misses most, the one max_error is measured at.
     *
     * A cell beyond tolerance is usually one outlier, and this is the quote a party excludes to
     * resolve it.
     */
    std::string worst_quote;

    friend bool operator==(const ir_vol_cell_fit&, const ir_vol_cell_fit&) = default;
};

/**
 * @brief One point of the calibrated surface: a cell's volatility at a strike level of the
 * blueprint's output grid.
 */
struct ir_vol_surface_point {
    std::string expiry;
    std::string term;
    std::string strike_level;
    double volatility = 0.0;

    friend bool operator==(const ir_vol_surface_point&, const ir_vol_surface_point&) = default;
};

/**
 * @brief One arbitrage condition the calibrated surface breaks.
 */
struct ir_vol_violation {
    /**
     * @brief The condition broken, such as calendar or wing.
     */
    std::string kind;
    std::string expiry;
    std::string term;
    std::string strike_level;
    std::string description;

    friend bool operator==(const ir_vol_violation&, const ir_vol_violation&) = default;
};

/**
 * @brief A cell no contributor quoted, and the strike levels its series lacks.
 */
struct ir_vol_missing_cell {
    std::string expiry;
    std::string term;
    std::vector<std::string> missing_levels;

    friend bool operator==(const ir_vol_missing_cell&, const ir_vol_missing_cell&) = default;
};

/**
 * @brief Fits the party's interest rate volatility surface blueprint at an as-of, writes the
 * candidate grid and its checks, and answers what the record holds.
 */
struct calibrate_ir_vol_surface_request {
    using response_type = struct calibrate_ir_vol_surface_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.calibrate_ir_vol_surface";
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
     * @brief The instant the calibration reads its quotes at.
     */
    std::chrono::system_clock::time_point as_of;

    friend bool operator==(const calibrate_ir_vol_surface_request&,
                           const calibrate_ir_vol_surface_request&) = default;
};

/**
 * @brief The candidate the calibration wrote, or why it refused.
 */
struct calibrate_ir_vol_surface_response {
    bool success = false;
    std::string message;
    std::string calibration_id;
    std::string blueprint_name;
    int blueprint_version = 0;
    std::chrono::system_clock::time_point as_of;
    double max_cell_error = 0.0;
    int cells_beyond_tolerance = 0;
    /**
     * @brief Each fitted cell, shortest expiry first and, within an expiry, shortest term first.
     */
    std::vector<ir_vol_cell_fit> cells;
    /**
     * @brief The surface's points, in the order of the cells and, within a cell, from the lowest
     * strike level to the highest.
     */
    std::vector<ir_vol_surface_point> grid;
    std::vector<ir_vol_violation> violations;
    std::vector<ir_vol_missing_cell> missing;
    /**
     * @brief The addresses of the source quotes the fit left out, because a party's resolution
     * that stands for the blueprint and the as-of excludes them.
     */
    std::vector<std::string> excluded_quotes;
    /**
     * @brief The addresses of the surface points that carry a party's mark in place of what the fit
     * states, because an override that stands for the blueprint and the as-of names them.
     */
    std::vector<std::string> overridden_points;
    /**
     * @brief The cells and parameters the fit kept at a party's value, as
     * expiry=10Y&term=2Y&parameter=rho, because a pin that stands for the blueprint and the as-of
     * names them.
     */
    std::vector<std::string> pinned_parameters;
    /**
     * @brief The oresmd address of the series the surface is written to. A point of the surface is
     * this address with the point's expiry, term and strike level, which an override names.
     */
    std::string output_series;
    /**
     * @brief The id of the series the fit read its quotes from: the blueprint's source, or the
     * series a source switch that stands for the blueprint and the as-of chose.
     */
    std::string source_series_id;
    /**
     * @brief The as-of of the published surface the candidate writes again, when a party's roll
     * forward stands for the blueprint and the as-of. Empty for a fitted candidate.
     *
     * A rolled candidate fits no cell, so its cells, its cell error and its count of cells beyond
     * tolerance are empty or zero: they say nothing about the copied surface's quality.
     */
    std::optional<std::chrono::system_clock::time_point> rolled_forward_from;

    friend bool operator==(const calibrate_ir_vol_surface_response&,
                           const calibrate_ir_vol_surface_response&) = default;
};

/**
 * @brief Raises, or applies, the publish of a calibrated surface of the caller's party. A call that
 * names no approved request raises a marketdata.ir_vol_surface_publish request for the calibration
 * of the blueprint at the as-of, and records its checks for the decider. A call that names the
 * approved request publishes that calibration and ends the set it replaces. A blueprint with no
 * calibration at the as-of is refused, and nothing is written.
 */
struct publish_ir_vol_surface_request {
    using response_type = struct publish_ir_vol_surface_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.publish_ir_vol_surface";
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

    friend bool operator==(const publish_ir_vol_surface_request&,
                           const publish_ir_vol_surface_request&) = default;
};

/**
 * @brief What the call did: raised a request, published a surface, or refused and why.
 */
struct publish_ir_vol_surface_response {
    bool success = false;
    std::string message;
    std::string approval_request_id;
    std::string state_code;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::string published_by;

    friend bool operator==(const publish_ir_vol_surface_response&,
                           const publish_ir_vol_surface_response&) = default;
};

/**
 * @brief Reads the subject of a surface publish request: the candidate it authorises, the checks
 * the raise recorded, and what has happened to it since.
 */
struct get_ir_vol_surface_publish_subject_request {
    using response_type = struct get_ir_vol_surface_publish_subject_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.get_ir_vol_surface_publish_subject";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string approval_request_id;

    friend bool operator==(const get_ir_vol_surface_publish_subject_request&,
                           const get_ir_vol_surface_publish_subject_request&) = default;
};

/**
 * @brief The subject of a surface publish request, or why it cannot be read.
 */
struct get_ir_vol_surface_publish_subject_response {
    bool success = false;
    std::string message;
    std::string approval_request_id;
    std::string state_code;
    std::string blueprint_name;
    std::string party_id;
    std::chrono::system_clock::time_point as_of;
    std::string calibration_id;
    int calibration_version = 0;
    double max_cell_error = 0.0;
    int cells_beyond_tolerance = 0;
    int violation_count = 0;
    int missing_cell_count = 0;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::string published_by;
    std::optional<std::chrono::system_clock::time_point> superseded_at;
    std::string superseded_by_request_id;

    friend bool operator==(const get_ir_vol_surface_publish_subject_response&,
                           const get_ir_vol_surface_publish_subject_response&) = default;
};

/**
 * @brief One point of a published surface: its expiry, its term, its strike level and its
 * volatility.
 */
struct ir_vol_published_point {
    std::string expiry;
    std::string term;
    std::string strike_level;
    double volatility = 0.0;

    friend bool operator==(const ir_vol_published_point&, const ir_vol_published_point&) = default;
};

/**
 * @brief Reads the published surface of a blueprint of the caller's party: the newest published set
 * at or before the as-of, exactly as it was published. Naming an expiry or a term reads that slice
 * of it. A candidate is never read.
 */
struct get_published_ir_vol_surface_request {
    using response_type = struct get_published_ir_vol_surface_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.get_published_ir_vol_surface";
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
     * @brief The swap term to slice at, such as 5Y, or empty for every term.
     */
    std::string term = "";

    friend bool operator==(const get_published_ir_vol_surface_request&,
                           const get_published_ir_vol_surface_request&) = default;
};

/**
 * @brief The published surface, or the slice of it asked for, and the publish it answers from.
 */
struct get_published_ir_vol_surface_response {
    bool success = false;
    std::string message;
    std::string blueprint_name;
    /**
     * @brief The smile model the surface was calibrated with, such as normal_essvi.
     */
    std::string model;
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
     * @brief The expiries the answer holds, shortest first.
     */
    std::vector<std::string> expiries;
    /**
     * @brief The terms the answer holds, shortest first.
     */
    std::vector<std::string> terms;
    /**
     * @brief The strike levels the answer holds, in the blueprint's order.
     */
    std::vector<std::string> strike_levels;
    /**
     * @brief The points, expiry by expiry, each expiry's terms in order and each term's strike
     * levels from the lowest to the highest.
     */
    std::vector<ir_vol_published_point> points;

    friend bool operator==(const get_published_ir_vol_surface_response&,
                           const get_published_ir_vol_surface_response&) = default;
};

/**
 * @brief One published interest rate surface as the list draws it: what it was
 * fitted to, when it was published, by whom, and the state it is in.
 *
 * The state is read from the record's own facts and is not stored: a surface ends
 * by being superseded, so an instant with the request that replaced it is what
 * says a set is no longer the one in use.
 */
struct published_ir_vol_surface {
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
    /**
     * @brief The currency the surface is a ladder of, which is what its rows are
     * read by.
     */
    std::string currency_code;
    std::string volatility_type;
    std::string smile_model;
    std::string output_series_id;
    /**
     * @brief The series the surface was published into, which is the key its points
     * are read back under.
     */
    std::string series_uri;
    std::string calibration_id;
    int calibration_version = 0;
    /**
     * @brief The largest absolute error of the fit, so a row states how well the
     * surface fits the quotes it was built from.
     */
    double max_cell_error = 0.0;
    std::uint32_t cells_beyond_tolerance = 0;
    std::uint32_t violation_count = 0;
    std::uint32_t missing_cell_count = 0;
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

    friend bool operator==(const published_ir_vol_surface&,
                           const published_ir_vol_surface&) = default;
};

/**
 * @brief The shape of one published set, for the small plot of its line in the
 * list: the at the money
 * volatility of each expiry at the middle term, in the order of the expiries.
 *
 * It travels beside the rows and not in them: a set whose points do not read
 * has no shape, and its row is whole without one.
 */
struct published_ir_vol_surface_shape {
    std::string publish_id;
    std::vector<double> values;

    friend bool operator==(const published_ir_vol_surface_shape&,
                           const published_ir_vol_surface_shape&) = default;
};

/**
 * @brief The published interest rate surfaces the filters select, the one in use
 * first and newest published instant first within each state.
 *
 * The total is the size of the whole filtered set and not of the page, so a screen
 * can page without a second read.
 */
struct list_published_ir_vol_surfaces_request {
    using response_type = struct list_published_ir_vol_surfaces_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.list_published_ir_vol_surfaces";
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
     * @brief Text the blueprint's name or its currency must hold, matched without
     * case. Empty matches every surface.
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

    friend bool operator==(const list_published_ir_vol_surfaces_request&,
                           const list_published_ir_vol_surfaces_request&) = default;
};

/**
 * @brief The rows of the published interest rate surface list, the one in use
 * first and newest published instant first within each state.
 */
struct list_published_ir_vol_surfaces_response {
    std::vector<published_ir_vol_surface> surfaces;
    /**
     * @brief The shape of each row of the page that has one, by its publish id.
     */
    std::vector<published_ir_vol_surface_shape> shapes;
    std::uint32_t total = 0;
    bool success = false;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_published_ir_vol_surfaces_response&,
                           const list_published_ir_vol_surfaces_response&) = default;
};

/**
 * @brief The members of ir_vol_cell_fit, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_cell_fit>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &ir_vol_cell_fit::expiry},
        ::ores::utility::codec::field{"term", &ir_vol_cell_fit::term},
        ::ores::utility::codec::field{"at_money", &ir_vol_cell_fit::at_money},
        ::ores::utility::codec::field{"rho", &ir_vol_cell_fit::rho},
        ::ores::utility::codec::field{"psi", &ir_vol_cell_fit::psi},
        ::ores::utility::codec::field{"max_error", &ir_vol_cell_fit::max_error},
        ::ores::utility::codec::field{"beyond_tolerance", &ir_vol_cell_fit::beyond_tolerance},
        ::ores::utility::codec::field{"quotes", &ir_vol_cell_fit::quotes},
        ::ores::utility::codec::field{"worst_quote", &ir_vol_cell_fit::worst_quote},
    };
}

/**
 * @brief The members of ir_vol_surface_point, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_surface_point>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &ir_vol_surface_point::expiry},
        ::ores::utility::codec::field{"term", &ir_vol_surface_point::term},
        ::ores::utility::codec::field{"strike_level", &ir_vol_surface_point::strike_level},
        ::ores::utility::codec::field{"volatility", &ir_vol_surface_point::volatility},
    };
}

/**
 * @brief The members of ir_vol_violation, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_violation>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &ir_vol_violation::kind},
        ::ores::utility::codec::field{"expiry", &ir_vol_violation::expiry},
        ::ores::utility::codec::field{"term", &ir_vol_violation::term},
        ::ores::utility::codec::field{"strike_level", &ir_vol_violation::strike_level},
        ::ores::utility::codec::field{"description", &ir_vol_violation::description},
    };
}

/**
 * @brief The members of ir_vol_missing_cell, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_missing_cell>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &ir_vol_missing_cell::expiry},
        ::ores::utility::codec::field{"term", &ir_vol_missing_cell::term},
        ::ores::utility::codec::field{"missing_levels", &ir_vol_missing_cell::missing_levels},
    };
}

/**
 * @brief The members of calibrate_ir_vol_surface_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calibrate_ir_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &calibrate_ir_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &calibrate_ir_vol_surface_request::as_of},
    };
}

/**
 * @brief The members of calibrate_ir_vol_surface_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<calibrate_ir_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &calibrate_ir_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &calibrate_ir_vol_surface_response::message},
        ::ores::utility::codec::field{"calibration_id",
                                      &calibrate_ir_vol_surface_response::calibration_id},
        ::ores::utility::codec::field{"blueprint_name",
                                      &calibrate_ir_vol_surface_response::blueprint_name},
        ::ores::utility::codec::field{"blueprint_version",
                                      &calibrate_ir_vol_surface_response::blueprint_version},
        ::ores::utility::codec::field{"as_of", &calibrate_ir_vol_surface_response::as_of},
        ::ores::utility::codec::field{"max_cell_error",
                                      &calibrate_ir_vol_surface_response::max_cell_error},
        ::ores::utility::codec::field{"cells_beyond_tolerance",
                                      &calibrate_ir_vol_surface_response::cells_beyond_tolerance},
        ::ores::utility::codec::field{"cells", &calibrate_ir_vol_surface_response::cells},
        ::ores::utility::codec::field{"grid", &calibrate_ir_vol_surface_response::grid},
        ::ores::utility::codec::field{"violations", &calibrate_ir_vol_surface_response::violations},
        ::ores::utility::codec::field{"missing", &calibrate_ir_vol_surface_response::missing},
        ::ores::utility::codec::field{"excluded_quotes",
                                      &calibrate_ir_vol_surface_response::excluded_quotes},
        ::ores::utility::codec::field{"overridden_points",
                                      &calibrate_ir_vol_surface_response::overridden_points},
        ::ores::utility::codec::field{"pinned_parameters",
                                      &calibrate_ir_vol_surface_response::pinned_parameters},
        ::ores::utility::codec::field{"output_series",
                                      &calibrate_ir_vol_surface_response::output_series},
        ::ores::utility::codec::field{"source_series_id",
                                      &calibrate_ir_vol_surface_response::source_series_id},
        ::ores::utility::codec::field{"rolled_forward_from",
                                      &calibrate_ir_vol_surface_response::rolled_forward_from},
    };
}

/**
 * @brief The members of publish_ir_vol_surface_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_ir_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &publish_ir_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &publish_ir_vol_surface_request::as_of},
        ::ores::utility::codec::field{"approval_request_id",
                                      &publish_ir_vol_surface_request::approval_request_id},
        ::ores::utility::codec::field{"reason", &publish_ir_vol_surface_request::reason},
    };
}

/**
 * @brief The members of publish_ir_vol_surface_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publish_ir_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &publish_ir_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &publish_ir_vol_surface_response::message},
        ::ores::utility::codec::field{"approval_request_id",
                                      &publish_ir_vol_surface_response::approval_request_id},
        ::ores::utility::codec::field{"state_code", &publish_ir_vol_surface_response::state_code},
        ::ores::utility::codec::field{"published_at",
                                      &publish_ir_vol_surface_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &publish_ir_vol_surface_response::published_by},
    };
}

/**
 * @brief The members of get_ir_vol_surface_publish_subject_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_ir_vol_surface_publish_subject_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{
            "approval_request_id",
            &get_ir_vol_surface_publish_subject_request::approval_request_id},
    };
}

/**
 * @brief The members of get_ir_vol_surface_publish_subject_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_ir_vol_surface_publish_subject_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success",
                                      &get_ir_vol_surface_publish_subject_response::success},
        ::ores::utility::codec::field{"message",
                                      &get_ir_vol_surface_publish_subject_response::message},
        ::ores::utility::codec::field{
            "approval_request_id",
            &get_ir_vol_surface_publish_subject_response::approval_request_id},
        ::ores::utility::codec::field{"state_code",
                                      &get_ir_vol_surface_publish_subject_response::state_code},
        ::ores::utility::codec::field{"blueprint_name",
                                      &get_ir_vol_surface_publish_subject_response::blueprint_name},
        ::ores::utility::codec::field{"party_id",
                                      &get_ir_vol_surface_publish_subject_response::party_id},
        ::ores::utility::codec::field{"as_of", &get_ir_vol_surface_publish_subject_response::as_of},
        ::ores::utility::codec::field{"calibration_id",
                                      &get_ir_vol_surface_publish_subject_response::calibration_id},
        ::ores::utility::codec::field{
            "calibration_version",
            &get_ir_vol_surface_publish_subject_response::calibration_version},
        ::ores::utility::codec::field{"max_cell_error",
                                      &get_ir_vol_surface_publish_subject_response::max_cell_error},
        ::ores::utility::codec::field{
            "cells_beyond_tolerance",
            &get_ir_vol_surface_publish_subject_response::cells_beyond_tolerance},
        ::ores::utility::codec::field{
            "violation_count", &get_ir_vol_surface_publish_subject_response::violation_count},
        ::ores::utility::codec::field{
            "missing_cell_count", &get_ir_vol_surface_publish_subject_response::missing_cell_count},
        ::ores::utility::codec::field{"published_at",
                                      &get_ir_vol_surface_publish_subject_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &get_ir_vol_surface_publish_subject_response::published_by},
        ::ores::utility::codec::field{"superseded_at",
                                      &get_ir_vol_surface_publish_subject_response::superseded_at},
        ::ores::utility::codec::field{
            "superseded_by_request_id",
            &get_ir_vol_surface_publish_subject_response::superseded_by_request_id},
    };
}

/**
 * @brief The members of ir_vol_published_point, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_published_point>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &ir_vol_published_point::expiry},
        ::ores::utility::codec::field{"term", &ir_vol_published_point::term},
        ::ores::utility::codec::field{"strike_level", &ir_vol_published_point::strike_level},
        ::ores::utility::codec::field{"volatility", &ir_vol_published_point::volatility},
    };
}

/**
 * @brief The members of get_published_ir_vol_surface_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_published_ir_vol_surface_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"blueprint_id",
                                      &get_published_ir_vol_surface_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &get_published_ir_vol_surface_request::as_of},
        ::ores::utility::codec::field{"expiry", &get_published_ir_vol_surface_request::expiry},
        ::ores::utility::codec::field{"term", &get_published_ir_vol_surface_request::term},
    };
}

/**
 * @brief The members of get_published_ir_vol_surface_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_published_ir_vol_surface_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_published_ir_vol_surface_response::success},
        ::ores::utility::codec::field{"message", &get_published_ir_vol_surface_response::message},
        ::ores::utility::codec::field{"blueprint_name",
                                      &get_published_ir_vol_surface_response::blueprint_name},
        ::ores::utility::codec::field{"model", &get_published_ir_vol_surface_response::model},
        ::ores::utility::codec::field{"publish_request_id",
                                      &get_published_ir_vol_surface_response::publish_request_id},
        ::ores::utility::codec::field{"as_of", &get_published_ir_vol_surface_response::as_of},
        ::ores::utility::codec::field{"series_id",
                                      &get_published_ir_vol_surface_response::series_id},
        ::ores::utility::codec::field{"published_at",
                                      &get_published_ir_vol_surface_response::published_at},
        ::ores::utility::codec::field{"published_by",
                                      &get_published_ir_vol_surface_response::published_by},
        ::ores::utility::codec::field{"superseded_at",
                                      &get_published_ir_vol_surface_response::superseded_at},
        ::ores::utility::codec::field{"expiries", &get_published_ir_vol_surface_response::expiries},
        ::ores::utility::codec::field{"terms", &get_published_ir_vol_surface_response::terms},
        ::ores::utility::codec::field{"strike_levels",
                                      &get_published_ir_vol_surface_response::strike_levels},
        ::ores::utility::codec::field{"points", &get_published_ir_vol_surface_response::points},
    };
}

/**
 * @brief The members of published_ir_vol_surface, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_ir_vol_surface>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &published_ir_vol_surface::publish_id},
        ::ores::utility::codec::field{"request_id", &published_ir_vol_surface::request_id},
        ::ores::utility::codec::field{"publication_id", &published_ir_vol_surface::publication_id},
        ::ores::utility::codec::field{"party_id", &published_ir_vol_surface::party_id},
        ::ores::utility::codec::field{"party", &published_ir_vol_surface::party},
        ::ores::utility::codec::field{"blueprint_id", &published_ir_vol_surface::blueprint_id},
        ::ores::utility::codec::field{"blueprint_name", &published_ir_vol_surface::blueprint_name},
        ::ores::utility::codec::field{"currency_code", &published_ir_vol_surface::currency_code},
        ::ores::utility::codec::field{"volatility_type",
                                      &published_ir_vol_surface::volatility_type},
        ::ores::utility::codec::field{"smile_model", &published_ir_vol_surface::smile_model},
        ::ores::utility::codec::field{"output_series_id",
                                      &published_ir_vol_surface::output_series_id},
        ::ores::utility::codec::field{"series_uri", &published_ir_vol_surface::series_uri},
        ::ores::utility::codec::field{"calibration_id", &published_ir_vol_surface::calibration_id},
        ::ores::utility::codec::field{"calibration_version",
                                      &published_ir_vol_surface::calibration_version},
        ::ores::utility::codec::field{"max_cell_error", &published_ir_vol_surface::max_cell_error},
        ::ores::utility::codec::field{"cells_beyond_tolerance",
                                      &published_ir_vol_surface::cells_beyond_tolerance},
        ::ores::utility::codec::field{"violation_count",
                                      &published_ir_vol_surface::violation_count},
        ::ores::utility::codec::field{"missing_cell_count",
                                      &published_ir_vol_surface::missing_cell_count},
        ::ores::utility::codec::field{"as_of", &published_ir_vol_surface::as_of},
        ::ores::utility::codec::field{"published_by", &published_ir_vol_surface::published_by},
        ::ores::utility::codec::field{"published_at", &published_ir_vol_surface::published_at},
        ::ores::utility::codec::field{"state_code", &published_ir_vol_surface::state_code},
        ::ores::utility::codec::field{"superseded_at", &published_ir_vol_surface::superseded_at},
        ::ores::utility::codec::field{"superseded_by_request_id",
                                      &published_ir_vol_surface::superseded_by_request_id},
    };
}

/**
 * @brief The members of published_ir_vol_surface_shape, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_ir_vol_surface_shape>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &published_ir_vol_surface_shape::publish_id},
        ::ores::utility::codec::field{"values", &published_ir_vol_surface_shape::values},
    };
}

/**
 * @brief The members of list_published_ir_vol_surfaces_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_published_ir_vol_surfaces_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id",
                                      &list_published_ir_vol_surfaces_request::party_id},
        ::ores::utility::codec::field{"search", &list_published_ir_vol_surfaces_request::search},
        ::ores::utility::codec::field{"include_ended",
                                      &list_published_ir_vol_surfaces_request::include_ended},
        ::ores::utility::codec::field{"publication_id",
                                      &list_published_ir_vol_surfaces_request::publication_id},
        ::ores::utility::codec::field{"publish_id_one_of",
                                      &list_published_ir_vol_surfaces_request::publish_id_one_of},
        ::ores::utility::codec::field{"offset", &list_published_ir_vol_surfaces_request::offset},
        ::ores::utility::codec::field{"limit", &list_published_ir_vol_surfaces_request::limit},
    };
}

/**
 * @brief The members of list_published_ir_vol_surfaces_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_published_ir_vol_surfaces_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"surfaces",
                                      &list_published_ir_vol_surfaces_response::surfaces},
        ::ores::utility::codec::field{"shapes", &list_published_ir_vol_surfaces_response::shapes},
        ::ores::utility::codec::field{"total", &list_published_ir_vol_surfaces_response::total},
        ::ores::utility::codec::field{"success", &list_published_ir_vol_surfaces_response::success},
        ::ores::utility::codec::field{"message", &list_published_ir_vol_surfaces_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_vol_cell_fit> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_vol_cell_fit& v);
    static ores::marketdata::messaging::ir_vol_cell_fit read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_vol_cell_fit& v);
    static ores::marketdata::messaging::ir_vol_cell_fit
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_vol_surface_point> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_vol_surface_point& v);
    static ores::marketdata::messaging::ir_vol_surface_point read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_vol_surface_point& v);
    static ores::marketdata::messaging::ir_vol_surface_point
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_vol_violation> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_vol_violation& v);
    static ores::marketdata::messaging::ir_vol_violation read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_vol_violation& v);
    static ores::marketdata::messaging::ir_vol_violation
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_vol_missing_cell> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_vol_missing_cell& v);
    static ores::marketdata::messaging::ir_vol_missing_cell read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_vol_missing_cell& v);
    static ores::marketdata::messaging::ir_vol_missing_cell
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::calibrate_ir_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::calibrate_ir_vol_surface_request& v);
    static ores::marketdata::messaging::calibrate_ir_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::calibrate_ir_vol_surface_request& v);
    static ores::marketdata::messaging::calibrate_ir_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::calibrate_ir_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::calibrate_ir_vol_surface_response& v);
    static ores::marketdata::messaging::calibrate_ir_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::calibrate_ir_vol_surface_response& v);
    static ores::marketdata::messaging::calibrate_ir_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publish_ir_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::publish_ir_vol_surface_request& v);
    static ores::marketdata::messaging::publish_ir_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::publish_ir_vol_surface_request& v);
    static ores::marketdata::messaging::publish_ir_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publish_ir_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::publish_ir_vol_surface_response& v);
    static ores::marketdata::messaging::publish_ir_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::publish_ir_vol_surface_response& v);
    static ores::marketdata::messaging::publish_ir_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request& v);
    static ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request& v);
    static ores::marketdata::messaging::get_ir_vol_surface_publish_subject_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response& v);
    static ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response& v);
    static ores::marketdata::messaging::get_ir_vol_surface_publish_subject_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_vol_published_point> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_vol_published_point& v);
    static ores::marketdata::messaging::ir_vol_published_point read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_vol_published_point& v);
    static ores::marketdata::messaging::ir_vol_published_point
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_published_ir_vol_surface_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_published_ir_vol_surface_request& v);
    static ores::marketdata::messaging::get_published_ir_vol_surface_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_published_ir_vol_surface_request& v);
    static ores::marketdata::messaging::get_published_ir_vol_surface_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_published_ir_vol_surface_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_published_ir_vol_surface_response& v);
    static ores::marketdata::messaging::get_published_ir_vol_surface_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_published_ir_vol_surface_response& v);
    static ores::marketdata::messaging::get_published_ir_vol_surface_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::published_ir_vol_surface> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::published_ir_vol_surface& v);
    static ores::marketdata::messaging::published_ir_vol_surface read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::published_ir_vol_surface& v);
    static ores::marketdata::messaging::published_ir_vol_surface
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::published_ir_vol_surface_shape> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::published_ir_vol_surface_shape& v);
    static ores::marketdata::messaging::published_ir_vol_surface_shape
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::published_ir_vol_surface_shape& v);
    static ores::marketdata::messaging::published_ir_vol_surface_shape
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_published_ir_vol_surfaces_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_published_ir_vol_surfaces_request& v);
    static ores::marketdata::messaging::list_published_ir_vol_surfaces_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_published_ir_vol_surfaces_request& v);
    static ores::marketdata::messaging::list_published_ir_vol_surfaces_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_published_ir_vol_surfaces_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_published_ir_vol_surfaces_response& v);
    static ores::marketdata::messaging::list_published_ir_vol_surfaces_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_published_ir_vol_surfaces_response& v);
    static ores::marketdata::messaging::list_published_ir_vol_surfaces_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
