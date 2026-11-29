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
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::marketdata::messaging {

/**
 * @brief The smile fitted to one cell's quotes: its level at the money, its skew and how far its
 * quotes are from it.
 */
struct ir_vol_cell_fit {
    std::string expiry;
    std::string term;
    /**
     * @brief The normal volatility at the money, which is the cell's smile at a distance of zero.
     */
    double at_money = 0.0;
    /**
     * @brief The slope of the smile per standardised distance from the money.
     */
    double skew = 0.0;
    /**
     * @brief The largest absolute error of a quote of this cell, in volatility.
     */
    double max_error = 0.0;
    bool beyond_tolerance = false;
    /**
     * @brief How many of the cell's strike levels were quoted and fitted.
     */
    int quotes = 0;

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

    friend bool operator==(const calibrate_ir_vol_surface_response&,
                           const calibrate_ir_vol_surface_response&) = default;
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
        ::ores::utility::codec::field{"skew", &ir_vol_cell_fit::skew},
        ::ores::utility::codec::field{"max_error", &ir_vol_cell_fit::max_error},
        ::ores::utility::codec::field{"beyond_tolerance", &ir_vol_cell_fit::beyond_tolerance},
        ::ores::utility::codec::field{"quotes", &ir_vol_cell_fit::quotes},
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
}


#endif
