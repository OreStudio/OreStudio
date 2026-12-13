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
#ifndef ORES_MARKETDATA_API_MESSAGING_SURFACE_RESOLUTION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_SURFACE_RESOLUTION_PROTOCOL_HPP

#include "ores.marketdata.api/domain/surface_resolution_codec.hpp"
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

struct surface_resolution_key {
    boost::uuids::uuid id;

    friend bool operator==(const surface_resolution_key&, const surface_resolution_key&) = default;
};

struct surface_resolution_lookup {
    surface_resolution_key key;
    std::optional<ores::marketdata::domain::surface_resolution> surface_resolution;

    friend bool operator==(const surface_resolution_lookup&,
                           const surface_resolution_lookup&) = default;
};

struct surface_resolutions_filter {
    std::optional<boost::uuids::uuid> blueprint_id;
    std::optional<std::chrono::system_clock::time_point> as_of;
    std::optional<std::string> resolution_kind;
    std::optional<boost::uuids::uuid> party_id;
    std::optional<std::string> surface_kind;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> blueprint_id_one_of;
    std::optional<std::vector<std::chrono::system_clock::time_point>> as_of_one_of;
    std::optional<std::vector<std::string>> resolution_kind_one_of;
    std::optional<std::vector<boost::uuids::uuid>> party_id_one_of;
    std::optional<std::vector<std::string>> surface_kind_one_of;
    std::optional<std::string> as_of_from;
    std::optional<std::string> as_of_to;

    friend bool operator==(const surface_resolutions_filter&,
                           const surface_resolutions_filter&) = default;
};

struct surface_resolution_event {
    boost::uuids::uuid event_id;
    surface_resolution_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const surface_resolution_event&,
                           const surface_resolution_event&) = default;
};

struct surface_resolution_version_key {
    surface_resolution_key surface_resolution;
    std::uint32_t version{};

    friend bool operator==(const surface_resolution_version_key&,
                           const surface_resolution_version_key&) = default;
};

struct surface_resolution_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const surface_resolution_versions_filter&,
                           const surface_resolution_versions_filter&) = default;
};

struct list_surface_resolutions_request {
    using response_type = struct list_surface_resolutions_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.surface_resolutions.list";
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
    std::optional<surface_resolutions_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_surface_resolutions_request&,
                           const list_surface_resolutions_request&) = default;
};

struct list_surface_resolutions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::surface_resolution> resolutions;
    std::uint64_t total{};

    friend bool operator==(const list_surface_resolutions_response&,
                           const list_surface_resolutions_response&) = default;
};

struct get_surface_resolution_request {
    using response_type = struct get_surface_resolution_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.surface_resolutions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    surface_resolution_key key;

    friend bool operator==(const get_surface_resolution_request&,
                           const get_surface_resolution_request&) = default;
};

struct get_surface_resolution_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::surface_resolution> surface_resolution;

    friend bool operator==(const get_surface_resolution_response&,
                           const get_surface_resolution_response&) = default;
};

struct get_many_surface_resolutions_request {
    using response_type = struct get_many_surface_resolutions_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.surface_resolutions.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<surface_resolution_key> keys;

    friend bool operator==(const get_many_surface_resolutions_request&,
                           const get_many_surface_resolutions_request&) = default;
};

struct get_many_surface_resolutions_response {
    ores::utility::domain::result result;
    std::vector<surface_resolution_lookup> entries;

    friend bool operator==(const get_many_surface_resolutions_response&,
                           const get_many_surface_resolutions_response&) = default;
};

struct list_surface_resolution_versions_request {
    using response_type = struct list_surface_resolution_versions_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.surface_resolutions_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    surface_resolution_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<surface_resolution_versions_filter> filter;

    friend bool operator==(const list_surface_resolution_versions_request&,
                           const list_surface_resolution_versions_request&) = default;
};

struct list_surface_resolution_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::surface_resolution> versions;
    std::uint64_t total{};

    friend bool operator==(const list_surface_resolution_versions_response&,
                           const list_surface_resolution_versions_response&) = default;
};

struct get_surface_resolution_version_request {
    using response_type = struct get_surface_resolution_version_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.surface_resolutions_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    surface_resolution_version_key key;

    friend bool operator==(const get_surface_resolution_version_request&,
                           const get_surface_resolution_version_request&) = default;
};

struct get_surface_resolution_version_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::surface_resolution> version;

    friend bool operator==(const get_surface_resolution_version_response&,
                           const get_surface_resolution_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace surface_resolution_event_subjects {
inline constexpr std::string_view created = "marketdata.v1.events.surface_resolutions.created";
inline constexpr std::string_view updated = "marketdata.v1.events.surface_resolutions.updated";
inline constexpr std::string_view deleted = "marketdata.v1.events.surface_resolutions.deleted";
}
/**
 * @brief The members of surface_resolution_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolution_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &surface_resolution_key::id},
    };
}

/**
 * @brief The members of surface_resolution_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolution_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &surface_resolution_lookup::key},
        utility::codec::field{"surface_resolution", &surface_resolution_lookup::surface_resolution},
    };
}

/**
 * @brief The members of surface_resolutions_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolutions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"blueprint_id", &surface_resolutions_filter::blueprint_id},
        utility::codec::field{"as_of", &surface_resolutions_filter::as_of},
        utility::codec::field{"resolution_kind", &surface_resolutions_filter::resolution_kind},
        utility::codec::field{"party_id", &surface_resolutions_filter::party_id},
        utility::codec::field{"surface_kind", &surface_resolutions_filter::surface_kind},
        utility::codec::field{"id_one_of", &surface_resolutions_filter::id_one_of},
        utility::codec::field{"blueprint_id_one_of",
                              &surface_resolutions_filter::blueprint_id_one_of},
        utility::codec::field{"as_of_one_of", &surface_resolutions_filter::as_of_one_of},
        utility::codec::field{"resolution_kind_one_of",
                              &surface_resolutions_filter::resolution_kind_one_of},
        utility::codec::field{"party_id_one_of", &surface_resolutions_filter::party_id_one_of},
        utility::codec::field{"surface_kind_one_of",
                              &surface_resolutions_filter::surface_kind_one_of},
        utility::codec::field{"as_of_from", &surface_resolutions_filter::as_of_from},
        utility::codec::field{"as_of_to", &surface_resolutions_filter::as_of_to},
    };
}

/**
 * @brief The members of surface_resolution_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolution_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &surface_resolution_event::event_id},
        utility::codec::field{"key", &surface_resolution_event::key},
        utility::codec::field{"action", &surface_resolution_event::action},
        utility::codec::field{"version", &surface_resolution_event::version},
        utility::codec::field{"occurred_at", &surface_resolution_event::occurred_at},
        utility::codec::field{"correlation_id", &surface_resolution_event::correlation_id},
    };
}

/**
 * @brief The members of surface_resolution_version_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolution_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"surface_resolution",
                              &surface_resolution_version_key::surface_resolution},
        utility::codec::field{"version", &surface_resolution_version_key::version},
    };
}

/**
 * @brief The members of surface_resolution_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_resolution_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &surface_resolution_versions_filter::version},
        utility::codec::field{"from_version", &surface_resolution_versions_filter::from_version},
        utility::codec::field{"to_version", &surface_resolution_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_surface_resolutions_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_surface_resolutions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_surface_resolutions_request::offset},
        utility::codec::field{"limit", &list_surface_resolutions_request::limit},
        utility::codec::field{"order", &list_surface_resolutions_request::order},
        utility::codec::field{"filter", &list_surface_resolutions_request::filter},
        utility::codec::field{"as_of", &list_surface_resolutions_request::as_of},
    };
}

/**
 * @brief The members of list_surface_resolutions_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_surface_resolutions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_surface_resolutions_response::result},
        utility::codec::field{"resolutions", &list_surface_resolutions_response::resolutions},
        utility::codec::field{"total", &list_surface_resolutions_response::total},
    };
}

/**
 * @brief The members of get_surface_resolution_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_surface_resolution_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_surface_resolution_request::key},
    };
}

/**
 * @brief The members of get_surface_resolution_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_surface_resolution_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_surface_resolution_response::result},
        utility::codec::field{"surface_resolution",
                              &get_surface_resolution_response::surface_resolution},
    };
}

/**
 * @brief The members of get_many_surface_resolutions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_surface_resolutions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_surface_resolutions_request::keys},
    };
}

/**
 * @brief The members of get_many_surface_resolutions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_surface_resolutions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_surface_resolutions_response::result},
        utility::codec::field{"entries", &get_many_surface_resolutions_response::entries},
    };
}

/**
 * @brief The members of list_surface_resolution_versions_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_surface_resolution_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_surface_resolution_versions_request::key},
        utility::codec::field{"offset", &list_surface_resolution_versions_request::offset},
        utility::codec::field{"limit", &list_surface_resolution_versions_request::limit},
        utility::codec::field{"order", &list_surface_resolution_versions_request::order},
        utility::codec::field{"filter", &list_surface_resolution_versions_request::filter},
    };
}

/**
 * @brief The members of list_surface_resolution_versions_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_surface_resolution_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_surface_resolution_versions_response::result},
        utility::codec::field{"versions", &list_surface_resolution_versions_response::versions},
        utility::codec::field{"total", &list_surface_resolution_versions_response::total},
    };
}

/**
 * @brief The members of get_surface_resolution_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_surface_resolution_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_surface_resolution_version_request::key},
    };
}

/**
 * @brief The members of get_surface_resolution_version_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_surface_resolution_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_surface_resolution_version_response::result},
        utility::codec::field{"version", &get_surface_resolution_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::surface_resolution_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_resolution_key& v);
    static ores::marketdata::messaging::surface_resolution_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::surface_resolution_key& v);
    static ores::marketdata::messaging::surface_resolution_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::surface_resolution_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_resolution_lookup& v);
    static ores::marketdata::messaging::surface_resolution_lookup read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::surface_resolution_lookup& v);
    static ores::marketdata::messaging::surface_resolution_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::surface_resolutions_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_resolutions_filter& v);
    static ores::marketdata::messaging::surface_resolutions_filter read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::surface_resolutions_filter& v);
    static ores::marketdata::messaging::surface_resolutions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::surface_resolution_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::surface_resolution_event& v);
    static ores::marketdata::messaging::surface_resolution_event read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::surface_resolution_event& v);
    static ores::marketdata::messaging::surface_resolution_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::surface_resolution_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::surface_resolution_version_key& v);
    static ores::marketdata::messaging::surface_resolution_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::surface_resolution_version_key& v);
    static ores::marketdata::messaging::surface_resolution_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::surface_resolution_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::surface_resolution_versions_filter& v);
    static ores::marketdata::messaging::surface_resolution_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::surface_resolution_versions_filter& v);
    static ores::marketdata::messaging::surface_resolution_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_surface_resolutions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_surface_resolutions_request& v);
    static ores::marketdata::messaging::list_surface_resolutions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_surface_resolutions_request& v);
    static ores::marketdata::messaging::list_surface_resolutions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_surface_resolutions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_surface_resolutions_response& v);
    static ores::marketdata::messaging::list_surface_resolutions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_surface_resolutions_response& v);
    static ores::marketdata::messaging::list_surface_resolutions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_surface_resolution_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_surface_resolution_request& v);
    static ores::marketdata::messaging::get_surface_resolution_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_surface_resolution_request& v);
    static ores::marketdata::messaging::get_surface_resolution_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_surface_resolution_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_surface_resolution_response& v);
    static ores::marketdata::messaging::get_surface_resolution_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_surface_resolution_response& v);
    static ores::marketdata::messaging::get_surface_resolution_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_surface_resolutions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_surface_resolutions_request& v);
    static ores::marketdata::messaging::get_many_surface_resolutions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_surface_resolutions_request& v);
    static ores::marketdata::messaging::get_many_surface_resolutions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_surface_resolutions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_surface_resolutions_response& v);
    static ores::marketdata::messaging::get_many_surface_resolutions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_surface_resolutions_response& v);
    static ores::marketdata::messaging::get_many_surface_resolutions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_surface_resolution_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_surface_resolution_versions_request& v);
    static ores::marketdata::messaging::list_surface_resolution_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_surface_resolution_versions_request& v);
    static ores::marketdata::messaging::list_surface_resolution_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_surface_resolution_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_surface_resolution_versions_response& v);
    static ores::marketdata::messaging::list_surface_resolution_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_surface_resolution_versions_response& v);
    static ores::marketdata::messaging::list_surface_resolution_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_surface_resolution_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_surface_resolution_version_request& v);
    static ores::marketdata::messaging::get_surface_resolution_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_surface_resolution_version_request& v);
    static ores::marketdata::messaging::get_surface_resolution_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_surface_resolution_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_surface_resolution_version_response& v);
    static ores::marketdata::messaging::get_surface_resolution_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_surface_resolution_version_response& v);
    static ores::marketdata::messaging::get_surface_resolution_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
