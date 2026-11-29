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
#ifndef ORES_MARKETDATA_API_MESSAGING_PUBLICATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_PUBLICATION_PROTOCOL_HPP

#include "ores.marketdata.api/domain/publication_codec.hpp"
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

struct publication_key {
    boost::uuids::uuid id;

    friend bool operator==(const publication_key&, const publication_key&) = default;
};

struct publication_lookup {
    publication_key key;
    std::optional<ores::marketdata::domain::publication> publication;

    friend bool operator==(const publication_lookup&, const publication_lookup&) = default;
};

struct publications_filter {
    std::optional<boost::uuids::uuid> party_id;
    std::optional<std::chrono::system_clock::time_point> published_at;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> party_id_one_of;
    std::optional<std::vector<std::chrono::system_clock::time_point>> published_at_one_of;
    std::optional<std::string> published_at_from;
    std::optional<std::string> published_at_to;

    friend bool operator==(const publications_filter&, const publications_filter&) = default;
};

struct publication_event {
    boost::uuids::uuid event_id;
    publication_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const publication_event&, const publication_event&) = default;
};

struct publication_version_key {
    publication_key publication;
    std::uint32_t version{};

    friend bool operator==(const publication_version_key&,
                           const publication_version_key&) = default;
};

struct publication_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const publication_versions_filter&,
                           const publication_versions_filter&) = default;
};

struct list_publications_request {
    using response_type = struct list_publications_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.publications.list";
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
    std::optional<publications_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_publications_request&,
                           const list_publications_request&) = default;
};

struct list_publications_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::publication> publications;
    std::uint64_t total{};

    friend bool operator==(const list_publications_response&,
                           const list_publications_response&) = default;
};

struct get_publication_request {
    using response_type = struct get_publication_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.publications.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    publication_key key;

    friend bool operator==(const get_publication_request&,
                           const get_publication_request&) = default;
};

struct get_publication_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::publication> publication;

    friend bool operator==(const get_publication_response&,
                           const get_publication_response&) = default;
};

struct get_many_publications_request {
    using response_type = struct get_many_publications_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.publications.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<publication_key> keys;

    friend bool operator==(const get_many_publications_request&,
                           const get_many_publications_request&) = default;
};

struct get_many_publications_response {
    ores::utility::domain::result result;
    std::vector<publication_lookup> entries;

    friend bool operator==(const get_many_publications_response&,
                           const get_many_publications_response&) = default;
};

struct list_publication_versions_request {
    using response_type = struct list_publication_versions_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.publications_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    publication_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<publication_versions_filter> filter;

    friend bool operator==(const list_publication_versions_request&,
                           const list_publication_versions_request&) = default;
};

struct list_publication_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::publication> versions;
    std::uint64_t total{};

    friend bool operator==(const list_publication_versions_response&,
                           const list_publication_versions_response&) = default;
};

struct get_publication_version_request {
    using response_type = struct get_publication_version_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.publications_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    publication_version_key key;

    friend bool operator==(const get_publication_version_request&,
                           const get_publication_version_request&) = default;
};

struct get_publication_version_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::publication> version;

    friend bool operator==(const get_publication_version_response&,
                           const get_publication_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace publication_event_subjects {
inline constexpr std::string_view created = "marketdata.v1.events.publications.created";
inline constexpr std::string_view updated = "marketdata.v1.events.publications.updated";
inline constexpr std::string_view deleted = "marketdata.v1.events.publications.deleted";
}
/**
 * @brief The members of publication_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &publication_key::id},
    };
}

/**
 * @brief The members of publication_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &publication_lookup::key},
        utility::codec::field{"publication", &publication_lookup::publication},
    };
}

/**
 * @brief The members of publications_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publications_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"party_id", &publications_filter::party_id},
        utility::codec::field{"published_at", &publications_filter::published_at},
        utility::codec::field{"id_one_of", &publications_filter::id_one_of},
        utility::codec::field{"party_id_one_of", &publications_filter::party_id_one_of},
        utility::codec::field{"published_at_one_of", &publications_filter::published_at_one_of},
        utility::codec::field{"published_at_from", &publications_filter::published_at_from},
        utility::codec::field{"published_at_to", &publications_filter::published_at_to},
    };
}

/**
 * @brief The members of publication_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &publication_event::event_id},
        utility::codec::field{"key", &publication_event::key},
        utility::codec::field{"action", &publication_event::action},
        utility::codec::field{"version", &publication_event::version},
        utility::codec::field{"occurred_at", &publication_event::occurred_at},
        utility::codec::field{"correlation_id", &publication_event::correlation_id},
    };
}

/**
 * @brief The members of publication_version_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"publication", &publication_version_key::publication},
        utility::codec::field{"version", &publication_version_key::version},
    };
}

/**
 * @brief The members of publication_versions_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &publication_versions_filter::version},
        utility::codec::field{"from_version", &publication_versions_filter::from_version},
        utility::codec::field{"to_version", &publication_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_publications_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_publications_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_publications_request::offset},
        utility::codec::field{"limit", &list_publications_request::limit},
        utility::codec::field{"order", &list_publications_request::order},
        utility::codec::field{"filter", &list_publications_request::filter},
        utility::codec::field{"as_of", &list_publications_request::as_of},
    };
}

/**
 * @brief The members of list_publications_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_publications_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_publications_response::result},
        utility::codec::field{"publications", &list_publications_response::publications},
        utility::codec::field{"total", &list_publications_response::total},
    };
}

/**
 * @brief The members of get_publication_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_publication_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_publication_request::key},
    };
}

/**
 * @brief The members of get_publication_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_publication_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_publication_response::result},
        utility::codec::field{"publication", &get_publication_response::publication},
    };
}

/**
 * @brief The members of get_many_publications_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_publications_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_publications_request::keys},
    };
}

/**
 * @brief The members of get_many_publications_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_publications_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_publications_response::result},
        utility::codec::field{"entries", &get_many_publications_response::entries},
    };
}

/**
 * @brief The members of list_publication_versions_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_publication_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_publication_versions_request::key},
        utility::codec::field{"offset", &list_publication_versions_request::offset},
        utility::codec::field{"limit", &list_publication_versions_request::limit},
        utility::codec::field{"order", &list_publication_versions_request::order},
        utility::codec::field{"filter", &list_publication_versions_request::filter},
    };
}

/**
 * @brief The members of list_publication_versions_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_publication_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_publication_versions_response::result},
        utility::codec::field{"versions", &list_publication_versions_response::versions},
        utility::codec::field{"total", &list_publication_versions_response::total},
    };
}

/**
 * @brief The members of get_publication_version_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_publication_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_publication_version_request::key},
    };
}

/**
 * @brief The members of get_publication_version_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_publication_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_publication_version_response::result},
        utility::codec::field{"version", &get_publication_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::publication_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::publication_key& v);
    static ores::marketdata::messaging::publication_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::publication_key& v);
    static ores::marketdata::messaging::publication_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::publication_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::publication_lookup& v);
    static ores::marketdata::messaging::publication_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::publication_lookup& v);
    static ores::marketdata::messaging::publication_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::publications_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::publications_filter& v);
    static ores::marketdata::messaging::publications_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::publications_filter& v);
    static ores::marketdata::messaging::publications_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::publication_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::publication_event& v);
    static ores::marketdata::messaging::publication_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::publication_event& v);
    static ores::marketdata::messaging::publication_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publication_version_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::publication_version_key& v);
    static ores::marketdata::messaging::publication_version_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::publication_version_key& v);
    static ores::marketdata::messaging::publication_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::publication_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::publication_versions_filter& v);
    static ores::marketdata::messaging::publication_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::publication_versions_filter& v);
    static ores::marketdata::messaging::publication_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_publications_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::list_publications_request& v);
    static ores::marketdata::messaging::list_publications_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_publications_request& v);
    static ores::marketdata::messaging::list_publications_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_publications_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::list_publications_response& v);
    static ores::marketdata::messaging::list_publications_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_publications_response& v);
    static ores::marketdata::messaging::list_publications_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_publication_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_publication_request& v);
    static ores::marketdata::messaging::get_publication_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::get_publication_request& v);
    static ores::marketdata::messaging::get_publication_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_publication_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_publication_response& v);
    static ores::marketdata::messaging::get_publication_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_publication_response& v);
    static ores::marketdata::messaging::get_publication_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_publications_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_publications_request& v);
    static ores::marketdata::messaging::get_many_publications_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_publications_request& v);
    static ores::marketdata::messaging::get_many_publications_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_publications_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_publications_response& v);
    static ores::marketdata::messaging::get_many_publications_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_publications_response& v);
    static ores::marketdata::messaging::get_many_publications_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_publication_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_publication_versions_request& v);
    static ores::marketdata::messaging::list_publication_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_publication_versions_request& v);
    static ores::marketdata::messaging::list_publication_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_publication_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_publication_versions_response& v);
    static ores::marketdata::messaging::list_publication_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_publication_versions_response& v);
    static ores::marketdata::messaging::list_publication_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_publication_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_publication_version_request& v);
    static ores::marketdata::messaging::get_publication_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_publication_version_request& v);
    static ores::marketdata::messaging::get_publication_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_publication_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_publication_version_response& v);
    static ores::marketdata::messaging::get_publication_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_publication_version_response& v);
    static ores::marketdata::messaging::get_publication_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
