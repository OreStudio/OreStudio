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
#ifndef ORES_MARKETDATA_API_MESSAGING_CURVE_FAMILY_OPERATIONS_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_CURVE_FAMILY_OPERATIONS_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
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
 * @brief One member of a curve family, and the state of its last build.
 *
 * The level is the plan's: zero for a member that reads no other member, one
 * for a member that reads a level-zero member. A member the plan cannot place
 * has no level, and blocked_by names the input that keeps it out.
 */
struct curve_family_member {
    std::string config_id;
    std::string name;
    std::string curve_family_role;
    std::string funding_basis_code;
    std::string index_tenor;
    std::string discount_config_id;
    std::string output_series_id;
    std::optional<std::uint32_t> level;
    std::string blocked_by;
    std::optional<std::chrono::system_clock::time_point> candidate_as_of;
    std::string candidate_failure;
    std::optional<std::chrono::system_clock::time_point> published_as_of;
    std::optional<std::chrono::system_clock::time_point> published_at;

    friend bool operator==(const curve_family_member&, const curve_family_member&) = default;
};

/**
 * @brief One family of a currency: its basis, its anchor and how many members
 * it holds.
 *
 * A projection whose anchor is not among the currency's blueprints forms no
 * family; it is a member the plan cannot place.
 */
struct curve_family {
    std::string funding_basis_code;
    std::string anchor_config_id;
    std::string anchor_name;
    std::uint32_t member_count = 0;

    friend bool operator==(const curve_family&, const curve_family&) = default;
};

/**
 * @brief One edge of the build plan: @c config_id reads @c input_config_id.
 */
struct curve_family_edge {
    std::string config_id;
    std::string input_config_id;

    friend bool operator==(const curve_family_edge&, const curve_family_edge&) = default;
};

/**
 * @brief One member of a family build: solved, deferred or failed, and why.
 */
struct curve_family_build_outcome {
    std::string config_id;
    std::string name;
    std::string state;
    std::string reason;

    friend bool operator==(const curve_family_build_outcome&,
                           const curve_family_build_outcome&) = default;
};

/**
 * @brief The curve families one party holds in one currency.
 *
 * The party is the caller's own when the request names none. A currency left
 * empty answers with the currencies the party holds blueprints in and no
 * family, so a screen opens on the list before a currency is chosen.
 */
struct get_currency_curve_families_request {
    using response_type = struct get_currency_curve_families_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.get_currency_curve_families";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string currency_code;
    std::string party_id;

    friend bool operator==(const get_currency_curve_families_request&,
                           const get_currency_curve_families_request&) = default;
};

/**
 * @brief A currency's families, their members in plan order, and the edges.
 */
struct get_currency_curve_families_response {
    std::string currency_code;
    std::vector<std::string> currencies;
    std::vector<curve_family> families;
    std::vector<curve_family_member> members;
    std::vector<curve_family_edge> edges;
    bool success = false;
    std::string message;

    friend bool operator==(const get_currency_curve_families_response&,
                           const get_currency_curve_families_response&) = default;
};

/**
 * @brief Builds every blueprint one party holds in one currency, now.
 *
 * The build solves the members in the plan's order and stores each solved
 * member as a candidate. It publishes nothing: a candidate waits for the
 * decision that publishes it.
 */
struct build_curve_family_request {
    using response_type = struct build_curve_family_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.build_curve_family";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string currency_code;
    std::string party_id;

    friend bool operator==(const build_curve_family_request&,
                           const build_curve_family_request&) = default;
};

/**
 * @brief What each member's build came to, in the plan's order.
 */
struct build_curve_family_response {
    std::vector<curve_family_build_outcome> outcomes;
    bool success = false;
    std::string message;

    friend bool operator==(const build_curve_family_response&,
                           const build_curve_family_response&) = default;
};

/**
 * @brief Builds a projection of the currency as a member of a family, in
 * memory, and writes nothing.
 *
 * The member is the source projection discounting off the anchor. The check
 * builds the anchor and the member from today's quotes and says whether the
 * member solves, and when it does not, which input keeps it out.
 */
struct check_curve_family_member_request {
    using response_type = struct check_curve_family_member_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.check_curve_family_member";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string party_id;
    std::string anchor_config_id;
    std::string source_config_id;

    friend bool operator==(const check_curve_family_member_request&,
                           const check_curve_family_member_request&) = default;
};

/**
 * @brief Whether the member would solve, and why not when it would not.
 */
struct check_curve_family_member_response {
    curve_family_build_outcome outcome;
    bool success = false;
    std::string message;

    friend bool operator==(const check_curve_family_member_response&,
                           const check_curve_family_member_response&) = default;
};

/**
 * @brief Adds the source projection to the anchor's family, as a new blueprint.
 *
 * The add checks the member first and refuses one that would not solve. It
 * then starts a workflow that writes the member's output series and its
 * blueprint, and answers with the run, not with the member: the member exists
 * once the run completes.
 */
struct add_curve_family_member_request {
    using response_type = struct add_curve_family_member_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.add_curve_family_member";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string party_id;
    std::string anchor_config_id;
    std::string source_config_id;
    std::string name;
    std::string change_reason_code;
    std::string change_commentary;

    friend bool operator==(const add_curve_family_member_request&,
                           const add_curve_family_member_request&) = default;
};

/**
 * @brief The run that adds the member, and the identifier the member will have.
 */
struct add_curve_family_member_response {
    std::string config_id;
    std::string workflow_instance_id;
    bool success = false;
    std::string message;

    friend bool operator==(const add_curve_family_member_response&,
                           const add_curve_family_member_response&) = default;
};

/**
 * @brief The members of curve_family_member, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_family_member>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"config_id", &curve_family_member::config_id},
        ::ores::utility::codec::field{"name", &curve_family_member::name},
        ::ores::utility::codec::field{"curve_family_role", &curve_family_member::curve_family_role},
        ::ores::utility::codec::field{"funding_basis_code",
                                      &curve_family_member::funding_basis_code},
        ::ores::utility::codec::field{"index_tenor", &curve_family_member::index_tenor},
        ::ores::utility::codec::field{"discount_config_id",
                                      &curve_family_member::discount_config_id},
        ::ores::utility::codec::field{"output_series_id", &curve_family_member::output_series_id},
        ::ores::utility::codec::field{"level", &curve_family_member::level},
        ::ores::utility::codec::field{"blocked_by", &curve_family_member::blocked_by},
        ::ores::utility::codec::field{"candidate_as_of", &curve_family_member::candidate_as_of},
        ::ores::utility::codec::field{"candidate_failure", &curve_family_member::candidate_failure},
        ::ores::utility::codec::field{"published_as_of", &curve_family_member::published_as_of},
        ::ores::utility::codec::field{"published_at", &curve_family_member::published_at},
    };
}

/**
 * @brief The members of curve_family, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_family>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"funding_basis_code", &curve_family::funding_basis_code},
        ::ores::utility::codec::field{"anchor_config_id", &curve_family::anchor_config_id},
        ::ores::utility::codec::field{"anchor_name", &curve_family::anchor_name},
        ::ores::utility::codec::field{"member_count", &curve_family::member_count},
    };
}

/**
 * @brief The members of curve_family_edge, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_family_edge>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"config_id", &curve_family_edge::config_id},
        ::ores::utility::codec::field{"input_config_id", &curve_family_edge::input_config_id},
    };
}

/**
 * @brief The members of curve_family_build_outcome, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_family_build_outcome>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"config_id", &curve_family_build_outcome::config_id},
        ::ores::utility::codec::field{"name", &curve_family_build_outcome::name},
        ::ores::utility::codec::field{"state", &curve_family_build_outcome::state},
        ::ores::utility::codec::field{"reason", &curve_family_build_outcome::reason},
    };
}

/**
 * @brief The members of get_currency_curve_families_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_currency_curve_families_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"currency_code",
                                      &get_currency_curve_families_request::currency_code},
        ::ores::utility::codec::field{"party_id", &get_currency_curve_families_request::party_id},
    };
}

/**
 * @brief The members of get_currency_curve_families_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_currency_curve_families_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"currency_code",
                                      &get_currency_curve_families_response::currency_code},
        ::ores::utility::codec::field{"currencies",
                                      &get_currency_curve_families_response::currencies},
        ::ores::utility::codec::field{"families", &get_currency_curve_families_response::families},
        ::ores::utility::codec::field{"members", &get_currency_curve_families_response::members},
        ::ores::utility::codec::field{"edges", &get_currency_curve_families_response::edges},
        ::ores::utility::codec::field{"success", &get_currency_curve_families_response::success},
        ::ores::utility::codec::field{"message", &get_currency_curve_families_response::message},
    };
}

/**
 * @brief The members of build_curve_family_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_curve_family_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"currency_code", &build_curve_family_request::currency_code},
        ::ores::utility::codec::field{"party_id", &build_curve_family_request::party_id},
    };
}

/**
 * @brief The members of build_curve_family_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_curve_family_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"outcomes", &build_curve_family_response::outcomes},
        ::ores::utility::codec::field{"success", &build_curve_family_response::success},
        ::ores::utility::codec::field{"message", &build_curve_family_response::message},
    };
}

/**
 * @brief The members of check_curve_family_member_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<check_curve_family_member_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &check_curve_family_member_request::party_id},
        ::ores::utility::codec::field{"anchor_config_id",
                                      &check_curve_family_member_request::anchor_config_id},
        ::ores::utility::codec::field{"source_config_id",
                                      &check_curve_family_member_request::source_config_id},
    };
}

/**
 * @brief The members of check_curve_family_member_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<check_curve_family_member_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"outcome", &check_curve_family_member_response::outcome},
        ::ores::utility::codec::field{"success", &check_curve_family_member_response::success},
        ::ores::utility::codec::field{"message", &check_curve_family_member_response::message},
    };
}

/**
 * @brief The members of add_curve_family_member_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<add_curve_family_member_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &add_curve_family_member_request::party_id},
        ::ores::utility::codec::field{"anchor_config_id",
                                      &add_curve_family_member_request::anchor_config_id},
        ::ores::utility::codec::field{"source_config_id",
                                      &add_curve_family_member_request::source_config_id},
        ::ores::utility::codec::field{"name", &add_curve_family_member_request::name},
        ::ores::utility::codec::field{"change_reason_code",
                                      &add_curve_family_member_request::change_reason_code},
        ::ores::utility::codec::field{"change_commentary",
                                      &add_curve_family_member_request::change_commentary},
    };
}

/**
 * @brief The members of add_curve_family_member_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<add_curve_family_member_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"config_id", &add_curve_family_member_response::config_id},
        ::ores::utility::codec::field{"workflow_instance_id",
                                      &add_curve_family_member_response::workflow_instance_id},
        ::ores::utility::codec::field{"success", &add_curve_family_member_response::success},
        ::ores::utility::codec::field{"message", &add_curve_family_member_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::curve_family_member> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::curve_family_member& v);
    static ores::marketdata::messaging::curve_family_member read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::curve_family_member& v);
    static ores::marketdata::messaging::curve_family_member
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::curve_family> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::curve_family& v);
    static ores::marketdata::messaging::curve_family read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::curve_family& v);
    static ores::marketdata::messaging::curve_family read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::curve_family_edge> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::curve_family_edge& v);
    static ores::marketdata::messaging::curve_family_edge read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::curve_family_edge& v);
    static ores::marketdata::messaging::curve_family_edge
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::curve_family_build_outcome> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::curve_family_build_outcome& v);
    static ores::marketdata::messaging::curve_family_build_outcome read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::curve_family_build_outcome& v);
    static ores::marketdata::messaging::curve_family_build_outcome
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_currency_curve_families_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_currency_curve_families_request& v);
    static ores::marketdata::messaging::get_currency_curve_families_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_currency_curve_families_request& v);
    static ores::marketdata::messaging::get_currency_curve_families_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_currency_curve_families_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_currency_curve_families_response& v);
    static ores::marketdata::messaging::get_currency_curve_families_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_currency_curve_families_response& v);
    static ores::marketdata::messaging::get_currency_curve_families_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::build_curve_family_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_curve_family_request& v);
    static ores::marketdata::messaging::build_curve_family_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::build_curve_family_request& v);
    static ores::marketdata::messaging::build_curve_family_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::build_curve_family_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::build_curve_family_response& v);
    static ores::marketdata::messaging::build_curve_family_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::build_curve_family_response& v);
    static ores::marketdata::messaging::build_curve_family_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::check_curve_family_member_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::check_curve_family_member_request& v);
    static ores::marketdata::messaging::check_curve_family_member_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::check_curve_family_member_request& v);
    static ores::marketdata::messaging::check_curve_family_member_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::check_curve_family_member_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::check_curve_family_member_response& v);
    static ores::marketdata::messaging::check_curve_family_member_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::check_curve_family_member_response& v);
    static ores::marketdata::messaging::check_curve_family_member_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::add_curve_family_member_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::add_curve_family_member_request& v);
    static ores::marketdata::messaging::add_curve_family_member_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::add_curve_family_member_request& v);
    static ores::marketdata::messaging::add_curve_family_member_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::add_curve_family_member_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::add_curve_family_member_response& v);
    static ores::marketdata::messaging::add_curve_family_member_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::add_curve_family_member_response& v);
    static ores::marketdata::messaging::add_curve_family_member_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
