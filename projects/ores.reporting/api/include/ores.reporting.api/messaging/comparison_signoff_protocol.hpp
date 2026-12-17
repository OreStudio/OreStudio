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
#ifndef ORES_REPORTING_API_MESSAGING_COMPARISON_SIGNOFF_PROTOCOL_HPP
#define ORES_REPORTING_API_MESSAGING_COMPARISON_SIGNOFF_PROTOCOL_HPP

#include "ores.reporting.api/domain/comparison_signoff_codec.hpp"
#include "ores.reporting.api/export.hpp"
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

namespace ores::reporting::messaging {

struct comparison_signoff_key {
    boost::uuids::uuid id;

    friend bool operator==(const comparison_signoff_key&, const comparison_signoff_key&) = default;
};

struct comparison_signoff_lookup {
    comparison_signoff_key key;
    std::optional<ores::reporting::domain::comparison_signoff> comparison_signoff;

    friend bool operator==(const comparison_signoff_lookup&,
                           const comparison_signoff_lookup&) = default;
};

struct comparison_signoffs_filter {
    std::optional<boost::uuids::uuid> request_id;
    std::optional<boost::uuids::uuid> composite_instance_id;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> request_id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> composite_instance_id_one_of;

    friend bool operator==(const comparison_signoffs_filter&,
                           const comparison_signoffs_filter&) = default;
};

struct comparison_signoff_event {
    boost::uuids::uuid event_id;
    comparison_signoff_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const comparison_signoff_event&,
                           const comparison_signoff_event&) = default;
};

struct comparison_signoff_version_key {
    comparison_signoff_key comparison_signoff;
    std::uint32_t version{};

    friend bool operator==(const comparison_signoff_version_key&,
                           const comparison_signoff_version_key&) = default;
};

struct comparison_signoff_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const comparison_signoff_versions_filter&,
                           const comparison_signoff_versions_filter&) = default;
};

struct list_comparison_signoffs_request {
    using response_type = struct list_comparison_signoffs_response;
    static constexpr std::string_view nats_subject = "reporting.v1.comparison_signoffs.list";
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
    std::optional<comparison_signoffs_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_comparison_signoffs_request&,
                           const list_comparison_signoffs_request&) = default;
};

struct list_comparison_signoffs_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::comparison_signoff> signoffs;
    std::uint64_t total{};

    friend bool operator==(const list_comparison_signoffs_response&,
                           const list_comparison_signoffs_response&) = default;
};

struct get_comparison_signoff_request {
    using response_type = struct get_comparison_signoff_response;
    static constexpr std::string_view nats_subject = "reporting.v1.comparison_signoffs.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    comparison_signoff_key key;

    friend bool operator==(const get_comparison_signoff_request&,
                           const get_comparison_signoff_request&) = default;
};

struct get_comparison_signoff_response {
    ores::utility::domain::result result;
    std::optional<ores::reporting::domain::comparison_signoff> comparison_signoff;

    friend bool operator==(const get_comparison_signoff_response&,
                           const get_comparison_signoff_response&) = default;
};

struct get_many_comparison_signoffs_request {
    using response_type = struct get_many_comparison_signoffs_response;
    static constexpr std::string_view nats_subject = "reporting.v1.comparison_signoffs.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<comparison_signoff_key> keys;

    friend bool operator==(const get_many_comparison_signoffs_request&,
                           const get_many_comparison_signoffs_request&) = default;
};

struct get_many_comparison_signoffs_response {
    ores::utility::domain::result result;
    std::vector<comparison_signoff_lookup> entries;

    friend bool operator==(const get_many_comparison_signoffs_response&,
                           const get_many_comparison_signoffs_response&) = default;
};

struct list_by_request_id_comparison_signoffs_request {
    using response_type = struct list_by_request_id_comparison_signoffs_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.comparison_signoffs.list_by_request_id";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid request_id;
    ores::utility::domain::scope scope = ores::utility::domain::scope::direct;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<comparison_signoffs_filter> filter;

    friend bool operator==(const list_by_request_id_comparison_signoffs_request&,
                           const list_by_request_id_comparison_signoffs_request&) = default;
};

struct list_by_request_id_comparison_signoffs_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::comparison_signoff> signoffs;
    std::uint64_t total{};

    friend bool operator==(const list_by_request_id_comparison_signoffs_response&,
                           const list_by_request_id_comparison_signoffs_response&) = default;
};

struct list_comparison_signoff_versions_request {
    using response_type = struct list_comparison_signoff_versions_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.comparison_signoffs_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    comparison_signoff_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<comparison_signoff_versions_filter> filter;

    friend bool operator==(const list_comparison_signoff_versions_request&,
                           const list_comparison_signoff_versions_request&) = default;
};

struct list_comparison_signoff_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::comparison_signoff> versions;
    std::uint64_t total{};

    friend bool operator==(const list_comparison_signoff_versions_response&,
                           const list_comparison_signoff_versions_response&) = default;
};

struct get_comparison_signoff_version_request {
    using response_type = struct get_comparison_signoff_version_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.comparison_signoffs_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    comparison_signoff_version_key key;

    friend bool operator==(const get_comparison_signoff_version_request&,
                           const get_comparison_signoff_version_request&) = default;
};

struct get_comparison_signoff_version_response {
    ores::utility::domain::result result;
    std::optional<ores::reporting::domain::comparison_signoff> version;

    friend bool operator==(const get_comparison_signoff_version_response&,
                           const get_comparison_signoff_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace comparison_signoff_event_subjects {
inline constexpr std::string_view created = "reporting.v1.events.comparison_signoffs.created";
inline constexpr std::string_view updated = "reporting.v1.events.comparison_signoffs.updated";
inline constexpr std::string_view deleted = "reporting.v1.events.comparison_signoffs.deleted";
}
/**
 * @brief The members of comparison_signoff_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoff_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &comparison_signoff_key::id},
    };
}

/**
 * @brief The members of comparison_signoff_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoff_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &comparison_signoff_lookup::key},
        utility::codec::field{"comparison_signoff", &comparison_signoff_lookup::comparison_signoff},
    };
}

/**
 * @brief The members of comparison_signoffs_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoffs_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"request_id", &comparison_signoffs_filter::request_id},
        utility::codec::field{"composite_instance_id",
                              &comparison_signoffs_filter::composite_instance_id},
        utility::codec::field{"id_one_of", &comparison_signoffs_filter::id_one_of},
        utility::codec::field{"request_id_one_of", &comparison_signoffs_filter::request_id_one_of},
        utility::codec::field{"composite_instance_id_one_of",
                              &comparison_signoffs_filter::composite_instance_id_one_of},
    };
}

/**
 * @brief The members of comparison_signoff_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoff_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &comparison_signoff_event::event_id},
        utility::codec::field{"key", &comparison_signoff_event::key},
        utility::codec::field{"action", &comparison_signoff_event::action},
        utility::codec::field{"version", &comparison_signoff_event::version},
        utility::codec::field{"occurred_at", &comparison_signoff_event::occurred_at},
        utility::codec::field{"correlation_id", &comparison_signoff_event::correlation_id},
    };
}

/**
 * @brief The members of comparison_signoff_version_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoff_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"comparison_signoff",
                              &comparison_signoff_version_key::comparison_signoff},
        utility::codec::field{"version", &comparison_signoff_version_key::version},
    };
}

/**
 * @brief The members of comparison_signoff_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<comparison_signoff_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &comparison_signoff_versions_filter::version},
        utility::codec::field{"from_version", &comparison_signoff_versions_filter::from_version},
        utility::codec::field{"to_version", &comparison_signoff_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_comparison_signoffs_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_comparison_signoffs_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_comparison_signoffs_request::offset},
        utility::codec::field{"limit", &list_comparison_signoffs_request::limit},
        utility::codec::field{"order", &list_comparison_signoffs_request::order},
        utility::codec::field{"filter", &list_comparison_signoffs_request::filter},
        utility::codec::field{"as_of", &list_comparison_signoffs_request::as_of},
    };
}

/**
 * @brief The members of list_comparison_signoffs_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_comparison_signoffs_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_comparison_signoffs_response::result},
        utility::codec::field{"signoffs", &list_comparison_signoffs_response::signoffs},
        utility::codec::field{"total", &list_comparison_signoffs_response::total},
    };
}

/**
 * @brief The members of get_comparison_signoff_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_comparison_signoff_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_comparison_signoff_request::key},
    };
}

/**
 * @brief The members of get_comparison_signoff_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_comparison_signoff_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_comparison_signoff_response::result},
        utility::codec::field{"comparison_signoff",
                              &get_comparison_signoff_response::comparison_signoff},
    };
}

/**
 * @brief The members of get_many_comparison_signoffs_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_comparison_signoffs_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_comparison_signoffs_request::keys},
    };
}

/**
 * @brief The members of get_many_comparison_signoffs_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_comparison_signoffs_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_comparison_signoffs_response::result},
        utility::codec::field{"entries", &get_many_comparison_signoffs_response::entries},
    };
}

/**
 * @brief The members of list_by_request_id_comparison_signoffs_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_request_id_comparison_signoffs_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"request_id",
                              &list_by_request_id_comparison_signoffs_request::request_id},
        utility::codec::field{"scope", &list_by_request_id_comparison_signoffs_request::scope},
        utility::codec::field{"offset", &list_by_request_id_comparison_signoffs_request::offset},
        utility::codec::field{"limit", &list_by_request_id_comparison_signoffs_request::limit},
        utility::codec::field{"order", &list_by_request_id_comparison_signoffs_request::order},
        utility::codec::field{"filter", &list_by_request_id_comparison_signoffs_request::filter},
    };
}

/**
 * @brief The members of list_by_request_id_comparison_signoffs_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_request_id_comparison_signoffs_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_by_request_id_comparison_signoffs_response::result},
        utility::codec::field{"signoffs",
                              &list_by_request_id_comparison_signoffs_response::signoffs},
        utility::codec::field{"total", &list_by_request_id_comparison_signoffs_response::total},
    };
}

/**
 * @brief The members of list_comparison_signoff_versions_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_comparison_signoff_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_comparison_signoff_versions_request::key},
        utility::codec::field{"offset", &list_comparison_signoff_versions_request::offset},
        utility::codec::field{"limit", &list_comparison_signoff_versions_request::limit},
        utility::codec::field{"order", &list_comparison_signoff_versions_request::order},
        utility::codec::field{"filter", &list_comparison_signoff_versions_request::filter},
    };
}

/**
 * @brief The members of list_comparison_signoff_versions_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_comparison_signoff_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_comparison_signoff_versions_response::result},
        utility::codec::field{"versions", &list_comparison_signoff_versions_response::versions},
        utility::codec::field{"total", &list_comparison_signoff_versions_response::total},
    };
}

/**
 * @brief The members of get_comparison_signoff_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_comparison_signoff_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_comparison_signoff_version_request::key},
    };
}

/**
 * @brief The members of get_comparison_signoff_version_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_comparison_signoff_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_comparison_signoff_version_response::result},
        utility::codec::field{"version", &get_comparison_signoff_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::comparison_signoff_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::comparison_signoff_key& v);
    static ores::reporting::messaging::comparison_signoff_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::comparison_signoff_key& v);
    static ores::reporting::messaging::comparison_signoff_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::comparison_signoff_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::comparison_signoff_lookup& v);
    static ores::reporting::messaging::comparison_signoff_lookup read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::comparison_signoff_lookup& v);
    static ores::reporting::messaging::comparison_signoff_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::comparison_signoffs_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::comparison_signoffs_filter& v);
    static ores::reporting::messaging::comparison_signoffs_filter read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::comparison_signoffs_filter& v);
    static ores::reporting::messaging::comparison_signoffs_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::comparison_signoff_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::comparison_signoff_event& v);
    static ores::reporting::messaging::comparison_signoff_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::comparison_signoff_event& v);
    static ores::reporting::messaging::comparison_signoff_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::comparison_signoff_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::comparison_signoff_version_key& v);
    static ores::reporting::messaging::comparison_signoff_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::comparison_signoff_version_key& v);
    static ores::reporting::messaging::comparison_signoff_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::comparison_signoff_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::comparison_signoff_versions_filter& v);
    static ores::reporting::messaging::comparison_signoff_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::comparison_signoff_versions_filter& v);
    static ores::reporting::messaging::comparison_signoff_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_comparison_signoffs_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_comparison_signoffs_request& v);
    static ores::reporting::messaging::list_comparison_signoffs_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_comparison_signoffs_request& v);
    static ores::reporting::messaging::list_comparison_signoffs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_comparison_signoffs_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_comparison_signoffs_response& v);
    static ores::reporting::messaging::list_comparison_signoffs_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_comparison_signoffs_response& v);
    static ores::reporting::messaging::list_comparison_signoffs_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_comparison_signoff_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_comparison_signoff_request& v);
    static ores::reporting::messaging::get_comparison_signoff_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_comparison_signoff_request& v);
    static ores::reporting::messaging::get_comparison_signoff_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_comparison_signoff_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_comparison_signoff_response& v);
    static ores::reporting::messaging::get_comparison_signoff_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_comparison_signoff_response& v);
    static ores::reporting::messaging::get_comparison_signoff_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_many_comparison_signoffs_request& v);
    static ores::reporting::messaging::get_many_comparison_signoffs_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_many_comparison_signoffs_request& v);
    static ores::reporting::messaging::get_many_comparison_signoffs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_many_comparison_signoffs_response& v);
    static ores::reporting::messaging::get_many_comparison_signoffs_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_many_comparison_signoffs_response& v);
    static ores::reporting::messaging::get_many_comparison_signoffs_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_by_request_id_comparison_signoffs_request& v);
    static ores::reporting::messaging::list_by_request_id_comparison_signoffs_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_request& v);
    static ores::reporting::messaging::list_by_request_id_comparison_signoffs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_response& v);
    static ores::reporting::messaging::list_by_request_id_comparison_signoffs_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_response& v);
    static ores::reporting::messaging::list_by_request_id_comparison_signoffs_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_comparison_signoff_versions_request& v);
    static ores::reporting::messaging::list_comparison_signoff_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_comparison_signoff_versions_request& v);
    static ores::reporting::messaging::list_comparison_signoff_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_comparison_signoff_versions_response& v);
    static ores::reporting::messaging::list_comparison_signoff_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::list_comparison_signoff_versions_response& v);
    static ores::reporting::messaging::list_comparison_signoff_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_comparison_signoff_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_comparison_signoff_version_request& v);
    static ores::reporting::messaging::get_comparison_signoff_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_comparison_signoff_version_request& v);
    static ores::reporting::messaging::get_comparison_signoff_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_comparison_signoff_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_comparison_signoff_version_response& v);
    static ores::reporting::messaging::get_comparison_signoff_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_comparison_signoff_version_response& v);
    static ores::reporting::messaging::get_comparison_signoff_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
