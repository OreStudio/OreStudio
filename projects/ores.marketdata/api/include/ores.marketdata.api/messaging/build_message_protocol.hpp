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
#ifndef ORES_MARKETDATA_API_MESSAGING_BUILD_MESSAGE_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_BUILD_MESSAGE_PROTOCOL_HPP

#include "ores.marketdata.api/domain/build_message_codec.hpp"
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

struct build_message_key {
    boost::uuids::uuid id;

    friend bool operator==(const build_message_key&, const build_message_key&) = default;
};

struct build_message_lookup {
    build_message_key key;
    std::optional<ores::marketdata::domain::build_message> build_message;

    friend bool operator==(const build_message_lookup&, const build_message_lookup&) = default;
};

struct build_messages_filter {
    std::optional<boost::uuids::uuid> party_id;
    std::optional<std::string> kind_code;
    std::optional<std::string> subject_key;
    std::optional<std::chrono::system_clock::time_point> built_at;
    std::optional<std::chrono::system_clock::time_point> as_of;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> party_id_one_of;
    std::optional<std::vector<std::string>> kind_code_one_of;
    std::optional<std::vector<std::string>> subject_key_one_of;
    std::optional<std::vector<std::chrono::system_clock::time_point>> built_at_one_of;
    std::optional<std::vector<std::chrono::system_clock::time_point>> as_of_one_of;
    std::optional<std::string> built_at_from;
    std::optional<std::string> built_at_to;
    std::optional<std::string> as_of_from;
    std::optional<std::string> as_of_to;

    friend bool operator==(const build_messages_filter&, const build_messages_filter&) = default;
};

struct build_message_event {
    boost::uuids::uuid event_id;
    build_message_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const build_message_event&, const build_message_event&) = default;
};

struct build_message_version_key {
    build_message_key build_message;
    std::uint32_t version{};

    friend bool operator==(const build_message_version_key&,
                           const build_message_version_key&) = default;
};

struct build_message_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const build_message_versions_filter&,
                           const build_message_versions_filter&) = default;
};

struct list_build_messages_request {
    using response_type = struct list_build_messages_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.build_messages.list";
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
    std::optional<build_messages_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_build_messages_request&,
                           const list_build_messages_request&) = default;
};

struct list_build_messages_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::build_message> messages;
    std::uint64_t total{};

    friend bool operator==(const list_build_messages_response&,
                           const list_build_messages_response&) = default;
};

struct get_build_message_request {
    using response_type = struct get_build_message_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.build_messages.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    build_message_key key;

    friend bool operator==(const get_build_message_request&,
                           const get_build_message_request&) = default;
};

struct get_build_message_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::build_message> build_message;

    friend bool operator==(const get_build_message_response&,
                           const get_build_message_response&) = default;
};

struct get_many_build_messages_request {
    using response_type = struct get_many_build_messages_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.build_messages.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<build_message_key> keys;

    friend bool operator==(const get_many_build_messages_request&,
                           const get_many_build_messages_request&) = default;
};

struct get_many_build_messages_response {
    ores::utility::domain::result result;
    std::vector<build_message_lookup> entries;

    friend bool operator==(const get_many_build_messages_response&,
                           const get_many_build_messages_response&) = default;
};

struct list_build_message_versions_request {
    using response_type = struct list_build_message_versions_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.build_messages_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    build_message_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<build_message_versions_filter> filter;

    friend bool operator==(const list_build_message_versions_request&,
                           const list_build_message_versions_request&) = default;
};

struct list_build_message_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::build_message> versions;
    std::uint64_t total{};

    friend bool operator==(const list_build_message_versions_response&,
                           const list_build_message_versions_response&) = default;
};

struct get_build_message_version_request {
    using response_type = struct get_build_message_version_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.build_messages_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    build_message_version_key key;

    friend bool operator==(const get_build_message_version_request&,
                           const get_build_message_version_request&) = default;
};

struct get_build_message_version_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::build_message> version;

    friend bool operator==(const get_build_message_version_response&,
                           const get_build_message_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace build_message_event_subjects {
inline constexpr std::string_view created = "marketdata.v1.events.build_messages.created";
inline constexpr std::string_view updated = "marketdata.v1.events.build_messages.updated";
inline constexpr std::string_view deleted = "marketdata.v1.events.build_messages.deleted";
}
/**
 * @brief The members of build_message_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_message_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &build_message_key::id},
    };
}

/**
 * @brief The members of build_message_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_message_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &build_message_lookup::key},
        utility::codec::field{"build_message", &build_message_lookup::build_message},
    };
}

/**
 * @brief The members of build_messages_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_messages_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"party_id", &build_messages_filter::party_id},
        utility::codec::field{"kind_code", &build_messages_filter::kind_code},
        utility::codec::field{"subject_key", &build_messages_filter::subject_key},
        utility::codec::field{"built_at", &build_messages_filter::built_at},
        utility::codec::field{"as_of", &build_messages_filter::as_of},
        utility::codec::field{"id_one_of", &build_messages_filter::id_one_of},
        utility::codec::field{"party_id_one_of", &build_messages_filter::party_id_one_of},
        utility::codec::field{"kind_code_one_of", &build_messages_filter::kind_code_one_of},
        utility::codec::field{"subject_key_one_of", &build_messages_filter::subject_key_one_of},
        utility::codec::field{"built_at_one_of", &build_messages_filter::built_at_one_of},
        utility::codec::field{"as_of_one_of", &build_messages_filter::as_of_one_of},
        utility::codec::field{"built_at_from", &build_messages_filter::built_at_from},
        utility::codec::field{"built_at_to", &build_messages_filter::built_at_to},
        utility::codec::field{"as_of_from", &build_messages_filter::as_of_from},
        utility::codec::field{"as_of_to", &build_messages_filter::as_of_to},
    };
}

/**
 * @brief The members of build_message_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_message_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &build_message_event::event_id},
        utility::codec::field{"key", &build_message_event::key},
        utility::codec::field{"action", &build_message_event::action},
        utility::codec::field{"version", &build_message_event::version},
        utility::codec::field{"occurred_at", &build_message_event::occurred_at},
        utility::codec::field{"correlation_id", &build_message_event::correlation_id},
    };
}

/**
 * @brief The members of build_message_version_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_message_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"build_message", &build_message_version_key::build_message},
        utility::codec::field{"version", &build_message_version_key::version},
    };
}

/**
 * @brief The members of build_message_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<build_message_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &build_message_versions_filter::version},
        utility::codec::field{"from_version", &build_message_versions_filter::from_version},
        utility::codec::field{"to_version", &build_message_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_build_messages_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_build_messages_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_build_messages_request::offset},
        utility::codec::field{"limit", &list_build_messages_request::limit},
        utility::codec::field{"order", &list_build_messages_request::order},
        utility::codec::field{"filter", &list_build_messages_request::filter},
        utility::codec::field{"as_of", &list_build_messages_request::as_of},
    };
}

/**
 * @brief The members of list_build_messages_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_build_messages_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_build_messages_response::result},
        utility::codec::field{"messages", &list_build_messages_response::messages},
        utility::codec::field{"total", &list_build_messages_response::total},
    };
}

/**
 * @brief The members of get_build_message_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_build_message_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_build_message_request::key},
    };
}

/**
 * @brief The members of get_build_message_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_build_message_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_build_message_response::result},
        utility::codec::field{"build_message", &get_build_message_response::build_message},
    };
}

/**
 * @brief The members of get_many_build_messages_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_build_messages_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_build_messages_request::keys},
    };
}

/**
 * @brief The members of get_many_build_messages_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_build_messages_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_build_messages_response::result},
        utility::codec::field{"entries", &get_many_build_messages_response::entries},
    };
}

/**
 * @brief The members of list_build_message_versions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_build_message_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_build_message_versions_request::key},
        utility::codec::field{"offset", &list_build_message_versions_request::offset},
        utility::codec::field{"limit", &list_build_message_versions_request::limit},
        utility::codec::field{"order", &list_build_message_versions_request::order},
        utility::codec::field{"filter", &list_build_message_versions_request::filter},
    };
}

/**
 * @brief The members of list_build_message_versions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_build_message_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_build_message_versions_response::result},
        utility::codec::field{"versions", &list_build_message_versions_response::versions},
        utility::codec::field{"total", &list_build_message_versions_response::total},
    };
}

/**
 * @brief The members of get_build_message_version_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_build_message_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_build_message_version_request::key},
    };
}

/**
 * @brief The members of get_build_message_version_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_build_message_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_build_message_version_response::result},
        utility::codec::field{"version", &get_build_message_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::build_message_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_message_key& v);
    static ores::marketdata::messaging::build_message_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::build_message_key& v);
    static ores::marketdata::messaging::build_message_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::build_message_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_message_lookup& v);
    static ores::marketdata::messaging::build_message_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::build_message_lookup& v);
    static ores::marketdata::messaging::build_message_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::build_messages_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_messages_filter& v);
    static ores::marketdata::messaging::build_messages_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::build_messages_filter& v);
    static ores::marketdata::messaging::build_messages_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::build_message_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_message_event& v);
    static ores::marketdata::messaging::build_message_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::build_message_event& v);
    static ores::marketdata::messaging::build_message_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::build_message_version_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::build_message_version_key& v);
    static ores::marketdata::messaging::build_message_version_key read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::build_message_version_key& v);
    static ores::marketdata::messaging::build_message_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::build_message_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::build_message_versions_filter& v);
    static ores::marketdata::messaging::build_message_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::build_message_versions_filter& v);
    static ores::marketdata::messaging::build_message_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_build_messages_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_build_messages_request& v);
    static ores::marketdata::messaging::list_build_messages_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_build_messages_request& v);
    static ores::marketdata::messaging::list_build_messages_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_build_messages_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_build_messages_response& v);
    static ores::marketdata::messaging::list_build_messages_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_build_messages_response& v);
    static ores::marketdata::messaging::list_build_messages_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_build_message_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_build_message_request& v);
    static ores::marketdata::messaging::get_build_message_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_build_message_request& v);
    static ores::marketdata::messaging::get_build_message_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_build_message_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_build_message_response& v);
    static ores::marketdata::messaging::get_build_message_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_build_message_response& v);
    static ores::marketdata::messaging::get_build_message_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_build_messages_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_build_messages_request& v);
    static ores::marketdata::messaging::get_many_build_messages_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_build_messages_request& v);
    static ores::marketdata::messaging::get_many_build_messages_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_build_messages_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_build_messages_response& v);
    static ores::marketdata::messaging::get_many_build_messages_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_build_messages_response& v);
    static ores::marketdata::messaging::get_many_build_messages_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_build_message_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_build_message_versions_request& v);
    static ores::marketdata::messaging::list_build_message_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_build_message_versions_request& v);
    static ores::marketdata::messaging::list_build_message_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_build_message_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_build_message_versions_response& v);
    static ores::marketdata::messaging::list_build_message_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_build_message_versions_response& v);
    static ores::marketdata::messaging::list_build_message_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_build_message_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_build_message_version_request& v);
    static ores::marketdata::messaging::get_build_message_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_build_message_version_request& v);
    static ores::marketdata::messaging::get_build_message_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_build_message_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_build_message_version_response& v);
    static ores::marketdata::messaging::get_build_message_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_build_message_version_response& v);
    static ores::marketdata::messaging::get_build_message_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
