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
 * @brief One latent object of the generator, with its state, its values now and its checks.
 */
struct latent_object {
    /** @brief The source name of the object, which is its own. */
    std::string name;
    /** @brief `fx_spot`, `ir_curve`, `fx_vol_surface`, `derived_fx_vol` or `derived_ir_vol`. */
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
