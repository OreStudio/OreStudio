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
#ifndef ORES_MARKETDATA_API_MESSAGING_SURFACE_RESOLUTION_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_SURFACE_RESOLUTION_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::marketdata::messaging {

/**
 * @brief Records how a party resolves a finding of one surface at one as-of.
 *
 * A point of the surface that already carries a resolution at the as-of is
 * refused, and the refusal names the resolution that stands. A reason outside the surface category,
 * or an empty commentary, is refused.
 */
struct record_surface_resolution_request {
    using response_type = struct record_surface_resolution_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.record_surface_resolution";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The kind of the blueprint: =ir_vol_surface= or =fx_vol_surface=.
     */
    std::string surface_kind;
    /**
     * @brief The blueprint of the surface, as a UUID string.
     */
    std::string blueprint_id;
    /**
     * @brief The as-of of the calibration the resolution applies to.
     */
    std::chrono::system_clock::time_point as_of;
    /**
     * @brief What the resolution does: =exclude_quote=, =roll_forward=, =override_mark=,
     * =pin_parameter= or =switch_source=.
     */
    std::string resolution_kind;
    /**
     * @brief The oresmd address of the quote an exclusion leaves out or of the
     * surface point an override marks, the cell and parameter a pin keeps, as
     * expiry=10Y&term=2Y&parameter=rho, the id of the series a source switch
     * chooses, or empty for a roll forward of the whole surface.
     */
    std::string target = "";
    /**
     * @brief The mark an override writes at its point, as a volatility in the
     * surface's own quotation, or the value a pin keeps. Zero for every other kind.
     */
    double value = 0.0;
    /**
     * @brief Why the party resolves the finding: a change reason of the surface
     * category that applies to a new record.
     */
    std::string reason_code;
    /**
     * @brief Why, in the person's own words, which the approver of the surface
     * reads.
     */
    std::string commentary;

    friend bool operator==(const record_surface_resolution_request&,
                           const record_surface_resolution_request&) = default;
};

/**
 * @brief What the record came to, in the words a screen shows.
 */
struct record_surface_resolution_response {
    /**
     * @brief The resolution recorded, when the act succeeded.
     */
    std::string id;
    bool success = false;
    /**
     * @brief The reason the record was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const record_surface_resolution_response&,
                           const record_surface_resolution_response&) = default;
};

/**
 * @brief Withdraws a resolution that stands, so the next calibration does not
 * apply it.
 */
struct withdraw_surface_resolution_request {
    using response_type = struct withdraw_surface_resolution_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.withdraw_surface_resolution";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The resolution to withdraw.
     */
    std::string id;
    /**
     * @brief Why the resolution stops standing: a change reason of the surface
     * category that applies to a delete.
     */
    std::string reason_code;
    /**
     * @brief Why, in the person's own words.
     */
    std::string commentary;

    friend bool operator==(const withdraw_surface_resolution_request&,
                           const withdraw_surface_resolution_request&) = default;
};

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 */
struct withdraw_surface_resolution_response {
    bool success = false;
    /**
     * @brief The reason the withdrawal was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const withdraw_surface_resolution_response&,
                           const withdraw_surface_resolution_response&) = default;
};

/**
 * @brief The members of record_surface_resolution_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<record_surface_resolution_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"surface_kind",
                                      &record_surface_resolution_request::surface_kind},
        ::ores::utility::codec::field{"blueprint_id",
                                      &record_surface_resolution_request::blueprint_id},
        ::ores::utility::codec::field{"as_of", &record_surface_resolution_request::as_of},
        ::ores::utility::codec::field{"resolution_kind",
                                      &record_surface_resolution_request::resolution_kind},
        ::ores::utility::codec::field{"target", &record_surface_resolution_request::target},
        ::ores::utility::codec::field{"value", &record_surface_resolution_request::value},
        ::ores::utility::codec::field{"reason_code",
                                      &record_surface_resolution_request::reason_code},
        ::ores::utility::codec::field{"commentary", &record_surface_resolution_request::commentary},
    };
}

/**
 * @brief The members of record_surface_resolution_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<record_surface_resolution_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &record_surface_resolution_response::id},
        ::ores::utility::codec::field{"success", &record_surface_resolution_response::success},
        ::ores::utility::codec::field{"message", &record_surface_resolution_response::message},
    };
}

/**
 * @brief The members of withdraw_surface_resolution_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_surface_resolution_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &withdraw_surface_resolution_request::id},
        ::ores::utility::codec::field{"reason_code",
                                      &withdraw_surface_resolution_request::reason_code},
        ::ores::utility::codec::field{"commentary",
                                      &withdraw_surface_resolution_request::commentary},
    };
}

/**
 * @brief The members of withdraw_surface_resolution_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_surface_resolution_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &withdraw_surface_resolution_response::success},
        ::ores::utility::codec::field{"message", &withdraw_surface_resolution_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::record_surface_resolution_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::record_surface_resolution_request& v);
    static ores::marketdata::messaging::record_surface_resolution_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::record_surface_resolution_request& v);
    static ores::marketdata::messaging::record_surface_resolution_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::record_surface_resolution_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::record_surface_resolution_response& v);
    static ores::marketdata::messaging::record_surface_resolution_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::record_surface_resolution_response& v);
    static ores::marketdata::messaging::record_surface_resolution_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::withdraw_surface_resolution_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::withdraw_surface_resolution_request& v);
    static ores::marketdata::messaging::withdraw_surface_resolution_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::withdraw_surface_resolution_request& v);
    static ores::marketdata::messaging::withdraw_surface_resolution_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::withdraw_surface_resolution_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::withdraw_surface_resolution_response& v);
    static ores::marketdata::messaging::withdraw_surface_resolution_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::withdraw_surface_resolution_response& v);
    static ores::marketdata::messaging::withdraw_surface_resolution_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
