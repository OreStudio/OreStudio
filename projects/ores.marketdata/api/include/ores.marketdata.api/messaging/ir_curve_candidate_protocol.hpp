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
#ifndef ORES_MARKETDATA_API_MESSAGING_IR_CURVE_CANDIDATE_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_IR_CURVE_CANDIDATE_PROTOCOL_HPP

#include "ores.marketdata.api/domain/ir_curve_candidate_codec.hpp"
#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <tuple>
#include <vector>

namespace ores::marketdata::messaging {

struct ir_curve_candidate_key {
    boost::uuids::uuid id;

    friend bool operator==(const ir_curve_candidate_key&, const ir_curve_candidate_key&) = default;
};

struct ir_curve_candidate_lookup {
    ir_curve_candidate_key key;
    std::optional<ores::marketdata::domain::ir_curve_candidate> ir_curve_candidate;

    friend bool operator==(const ir_curve_candidate_lookup&,
                           const ir_curve_candidate_lookup&) = default;
};

struct ir_curve_candidates_filter {
    std::optional<boost::uuids::uuid> bootstrap_config_id;
    std::optional<boost::uuids::uuid> party_id;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> bootstrap_config_id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> party_id_one_of;

    friend bool operator==(const ir_curve_candidates_filter&,
                           const ir_curve_candidates_filter&) = default;
};

struct ir_curve_candidate_event {
    boost::uuids::uuid event_id;
    ir_curve_candidate_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const ir_curve_candidate_event&,
                           const ir_curve_candidate_event&) = default;
};

struct ir_curve_candidate_version_key {
    ir_curve_candidate_key ir_curve_candidate;
    std::uint32_t version{};

    friend bool operator==(const ir_curve_candidate_version_key&,
                           const ir_curve_candidate_version_key&) = default;
};

struct ir_curve_candidate_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const ir_curve_candidate_versions_filter&,
                           const ir_curve_candidate_versions_filter&) = default;
};

struct list_ir_curve_candidates_request {
    using response_type = struct list_ir_curve_candidates_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ir_curve_candidates.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<ir_curve_candidates_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_ir_curve_candidates_request&,
                           const list_ir_curve_candidates_request&) = default;
};

struct list_ir_curve_candidates_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::ir_curve_candidate> candidates;
    std::uint64_t total{};

    friend bool operator==(const list_ir_curve_candidates_response&,
                           const list_ir_curve_candidates_response&) = default;
};

struct get_ir_curve_candidate_request {
    using response_type = struct get_ir_curve_candidate_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ir_curve_candidates.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    ir_curve_candidate_key key;

    friend bool operator==(const get_ir_curve_candidate_request&,
                           const get_ir_curve_candidate_request&) = default;
};

struct get_ir_curve_candidate_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::ir_curve_candidate> ir_curve_candidate;

    friend bool operator==(const get_ir_curve_candidate_response&,
                           const get_ir_curve_candidate_response&) = default;
};

struct get_many_ir_curve_candidates_request {
    using response_type = struct get_many_ir_curve_candidates_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ir_curve_candidates.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<ir_curve_candidate_key> keys;

    friend bool operator==(const get_many_ir_curve_candidates_request&,
                           const get_many_ir_curve_candidates_request&) = default;
};

struct get_many_ir_curve_candidates_response {
    ores::utility::domain::result result;
    std::vector<ir_curve_candidate_lookup> entries;

    friend bool operator==(const get_many_ir_curve_candidates_response&,
                           const get_many_ir_curve_candidates_response&) = default;
};

struct list_ir_curve_candidate_versions_request {
    using response_type = struct list_ir_curve_candidate_versions_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ir_curve_candidates_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    ir_curve_candidate_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<ir_curve_candidate_versions_filter> filter;

    friend bool operator==(const list_ir_curve_candidate_versions_request&,
                           const list_ir_curve_candidate_versions_request&) = default;
};

struct list_ir_curve_candidate_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::ir_curve_candidate> versions;
    std::uint64_t total{};

    friend bool operator==(const list_ir_curve_candidate_versions_response&,
                           const list_ir_curve_candidate_versions_response&) = default;
};

struct get_ir_curve_candidate_version_request {
    using response_type = struct get_ir_curve_candidate_version_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ir_curve_candidates_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    ir_curve_candidate_version_key key;

    friend bool operator==(const get_ir_curve_candidate_version_request&,
                           const get_ir_curve_candidate_version_request&) = default;
};

struct get_ir_curve_candidate_version_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::ir_curve_candidate> version;

    friend bool operator==(const get_ir_curve_candidate_version_response&,
                           const get_ir_curve_candidate_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace ir_curve_candidate_event_subjects {
inline constexpr std::string_view created = "marketdata.v1.events.ir_curve_candidates.created";
inline constexpr std::string_view updated = "marketdata.v1.events.ir_curve_candidates.updated";
inline constexpr std::string_view deleted = "marketdata.v1.events.ir_curve_candidates.deleted";
}
/**
 * @brief The members of ir_curve_candidate_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &ir_curve_candidate_key::id},
    };
}

/**
 * @brief The members of ir_curve_candidate_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &ir_curve_candidate_lookup::key},
        utility::codec::field{"ir_curve_candidate", &ir_curve_candidate_lookup::ir_curve_candidate},
    };
}

/**
 * @brief The members of ir_curve_candidates_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidates_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"bootstrap_config_id",
                              &ir_curve_candidates_filter::bootstrap_config_id},
        utility::codec::field{"party_id", &ir_curve_candidates_filter::party_id},
        utility::codec::field{"id_one_of", &ir_curve_candidates_filter::id_one_of},
        utility::codec::field{"bootstrap_config_id_one_of",
                              &ir_curve_candidates_filter::bootstrap_config_id_one_of},
        utility::codec::field{"party_id_one_of", &ir_curve_candidates_filter::party_id_one_of},
    };
}

/**
 * @brief The members of ir_curve_candidate_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &ir_curve_candidate_event::event_id},
        utility::codec::field{"key", &ir_curve_candidate_event::key},
        utility::codec::field{"action", &ir_curve_candidate_event::action},
        utility::codec::field{"version", &ir_curve_candidate_event::version},
        utility::codec::field{"occurred_at", &ir_curve_candidate_event::occurred_at},
        utility::codec::field{"correlation_id", &ir_curve_candidate_event::correlation_id},
    };
}

/**
 * @brief The members of ir_curve_candidate_version_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"ir_curve_candidate",
                              &ir_curve_candidate_version_key::ir_curve_candidate},
        utility::codec::field{"version", &ir_curve_candidate_version_key::version},
    };
}

/**
 * @brief The members of ir_curve_candidate_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &ir_curve_candidate_versions_filter::version},
        utility::codec::field{"from_version", &ir_curve_candidate_versions_filter::from_version},
        utility::codec::field{"to_version", &ir_curve_candidate_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_ir_curve_candidates_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_ir_curve_candidates_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_ir_curve_candidates_request::offset},
        utility::codec::field{"limit", &list_ir_curve_candidates_request::limit},
        utility::codec::field{"order", &list_ir_curve_candidates_request::order},
        utility::codec::field{"filter", &list_ir_curve_candidates_request::filter},
        utility::codec::field{"as_of", &list_ir_curve_candidates_request::as_of},
    };
}

/**
 * @brief The members of list_ir_curve_candidates_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_ir_curve_candidates_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_ir_curve_candidates_response::result},
        utility::codec::field{"candidates", &list_ir_curve_candidates_response::candidates},
        utility::codec::field{"total", &list_ir_curve_candidates_response::total},
    };
}

/**
 * @brief The members of get_ir_curve_candidate_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_ir_curve_candidate_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_ir_curve_candidate_request::key},
    };
}

/**
 * @brief The members of get_ir_curve_candidate_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_ir_curve_candidate_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_ir_curve_candidate_response::result},
        utility::codec::field{"ir_curve_candidate",
                              &get_ir_curve_candidate_response::ir_curve_candidate},
    };
}

/**
 * @brief The members of get_many_ir_curve_candidates_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_ir_curve_candidates_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_ir_curve_candidates_request::keys},
    };
}

/**
 * @brief The members of get_many_ir_curve_candidates_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_ir_curve_candidates_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_ir_curve_candidates_response::result},
        utility::codec::field{"entries", &get_many_ir_curve_candidates_response::entries},
    };
}

/**
 * @brief The members of list_ir_curve_candidate_versions_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_ir_curve_candidate_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_ir_curve_candidate_versions_request::key},
        utility::codec::field{"offset", &list_ir_curve_candidate_versions_request::offset},
        utility::codec::field{"limit", &list_ir_curve_candidate_versions_request::limit},
        utility::codec::field{"order", &list_ir_curve_candidate_versions_request::order},
        utility::codec::field{"filter", &list_ir_curve_candidate_versions_request::filter},
    };
}

/**
 * @brief The members of list_ir_curve_candidate_versions_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_ir_curve_candidate_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_ir_curve_candidate_versions_response::result},
        utility::codec::field{"versions", &list_ir_curve_candidate_versions_response::versions},
        utility::codec::field{"total", &list_ir_curve_candidate_versions_response::total},
    };
}

/**
 * @brief The members of get_ir_curve_candidate_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_ir_curve_candidate_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_ir_curve_candidate_version_request::key},
    };
}

/**
 * @brief The members of get_ir_curve_candidate_version_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_ir_curve_candidate_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_ir_curve_candidate_version_response::result},
        utility::codec::field{"version", &get_ir_curve_candidate_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::ir_curve_candidate_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_curve_candidate_key& v);
    static ores::marketdata::messaging::ir_curve_candidate_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::ir_curve_candidate_key& v);
    static ores::marketdata::messaging::ir_curve_candidate_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::ir_curve_candidate_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_curve_candidate_lookup& v);
    static ores::marketdata::messaging::ir_curve_candidate_lookup read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::ir_curve_candidate_lookup& v);
    static ores::marketdata::messaging::ir_curve_candidate_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::ir_curve_candidates_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_curve_candidates_filter& v);
    static ores::marketdata::messaging::ir_curve_candidates_filter read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::ir_curve_candidates_filter& v);
    static ores::marketdata::messaging::ir_curve_candidates_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::ir_curve_candidate_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::ir_curve_candidate_event& v);
    static ores::marketdata::messaging::ir_curve_candidate_event read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::ir_curve_candidate_event& v);
    static ores::marketdata::messaging::ir_curve_candidate_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::ir_curve_candidate_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::ir_curve_candidate_version_key& v);
    static ores::marketdata::messaging::ir_curve_candidate_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::ir_curve_candidate_version_key& v);
    static ores::marketdata::messaging::ir_curve_candidate_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::ir_curve_candidate_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::ir_curve_candidate_versions_filter& v);
    static ores::marketdata::messaging::ir_curve_candidate_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::ir_curve_candidate_versions_filter& v);
    static ores::marketdata::messaging::ir_curve_candidate_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_ir_curve_candidates_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_ir_curve_candidates_request& v);
    static ores::marketdata::messaging::list_ir_curve_candidates_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_ir_curve_candidates_request& v);
    static ores::marketdata::messaging::list_ir_curve_candidates_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_ir_curve_candidates_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_ir_curve_candidates_response& v);
    static ores::marketdata::messaging::list_ir_curve_candidates_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_ir_curve_candidates_response& v);
    static ores::marketdata::messaging::list_ir_curve_candidates_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_curve_candidate_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_curve_candidate_request& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_ir_curve_candidate_request& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_curve_candidate_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_curve_candidate_response& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_ir_curve_candidate_response& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_ir_curve_candidates_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_ir_curve_candidates_request& v);
    static ores::marketdata::messaging::get_many_ir_curve_candidates_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_ir_curve_candidates_request& v);
    static ores::marketdata::messaging::get_many_ir_curve_candidates_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_ir_curve_candidates_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_ir_curve_candidates_response& v);
    static ores::marketdata::messaging::get_many_ir_curve_candidates_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_ir_curve_candidates_response& v);
    static ores::marketdata::messaging::get_many_ir_curve_candidates_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_ir_curve_candidate_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_ir_curve_candidate_versions_request& v);
    static ores::marketdata::messaging::list_ir_curve_candidate_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_ir_curve_candidate_versions_request& v);
    static ores::marketdata::messaging::list_ir_curve_candidate_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_ir_curve_candidate_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_ir_curve_candidate_versions_response& v);
    static ores::marketdata::messaging::list_ir_curve_candidate_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_ir_curve_candidate_versions_response& v);
    static ores::marketdata::messaging::list_ir_curve_candidate_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_curve_candidate_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_curve_candidate_version_request& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_ir_curve_candidate_version_request& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_ir_curve_candidate_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_ir_curve_candidate_version_response& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_ir_curve_candidate_version_response& v);
    static ores::marketdata::messaging::get_ir_curve_candidate_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
