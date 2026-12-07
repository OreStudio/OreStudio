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
#ifndef ORES_MARKETDATA_API_MESSAGING_PARTY_FIXING_WITHDRAWAL_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_PARTY_FIXING_WITHDRAWAL_PROTOCOL_HPP

#include "ores.marketdata.api/domain/party_fixing_withdrawal_codec.hpp"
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

struct party_fixing_withdrawal_key {
    boost::uuids::uuid id;

    friend bool operator==(const party_fixing_withdrawal_key&,
                           const party_fixing_withdrawal_key&) = default;
};

struct party_fixing_withdrawal_lookup {
    party_fixing_withdrawal_key key;
    std::optional<ores::marketdata::domain::party_fixing_withdrawal> party_fixing_withdrawal;

    friend bool operator==(const party_fixing_withdrawal_lookup&,
                           const party_fixing_withdrawal_lookup&) = default;
};

struct party_fixing_withdrawals_filter {
    std::optional<boost::uuids::uuid> request_id;
    std::optional<boost::uuids::uuid> fixing_request_id;
    std::optional<std::string> reason_code;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> request_id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> fixing_request_id_one_of;
    std::optional<std::vector<std::string>> reason_code_one_of;

    friend bool operator==(const party_fixing_withdrawals_filter&,
                           const party_fixing_withdrawals_filter&) = default;
};

struct party_fixing_withdrawal_event {
    boost::uuids::uuid event_id;
    party_fixing_withdrawal_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const party_fixing_withdrawal_event&,
                           const party_fixing_withdrawal_event&) = default;
};

struct party_fixing_withdrawal_version_key {
    party_fixing_withdrawal_key party_fixing_withdrawal;
    std::uint32_t version{};

    friend bool operator==(const party_fixing_withdrawal_version_key&,
                           const party_fixing_withdrawal_version_key&) = default;
};

struct party_fixing_withdrawal_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const party_fixing_withdrawal_versions_filter&,
                           const party_fixing_withdrawal_versions_filter&) = default;
};

struct list_party_fixing_withdrawals_request {
    using response_type = struct list_party_fixing_withdrawals_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.party_fixing_withdrawals.list";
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
    std::optional<party_fixing_withdrawals_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_party_fixing_withdrawals_request&,
                           const list_party_fixing_withdrawals_request&) = default;
};

struct list_party_fixing_withdrawals_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::party_fixing_withdrawal> party_fixing_withdrawals;
    std::uint64_t total{};

    friend bool operator==(const list_party_fixing_withdrawals_response&,
                           const list_party_fixing_withdrawals_response&) = default;
};

struct get_party_fixing_withdrawal_request {
    using response_type = struct get_party_fixing_withdrawal_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.party_fixing_withdrawals.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    party_fixing_withdrawal_key key;

    friend bool operator==(const get_party_fixing_withdrawal_request&,
                           const get_party_fixing_withdrawal_request&) = default;
};

struct get_party_fixing_withdrawal_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::party_fixing_withdrawal> party_fixing_withdrawal;

    friend bool operator==(const get_party_fixing_withdrawal_response&,
                           const get_party_fixing_withdrawal_response&) = default;
};

struct get_many_party_fixing_withdrawals_request {
    using response_type = struct get_many_party_fixing_withdrawals_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.party_fixing_withdrawals.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<party_fixing_withdrawal_key> keys;

    friend bool operator==(const get_many_party_fixing_withdrawals_request&,
                           const get_many_party_fixing_withdrawals_request&) = default;
};

struct get_many_party_fixing_withdrawals_response {
    ores::utility::domain::result result;
    std::vector<party_fixing_withdrawal_lookup> entries;

    friend bool operator==(const get_many_party_fixing_withdrawals_response&,
                           const get_many_party_fixing_withdrawals_response&) = default;
};

struct list_by_request_id_party_fixing_withdrawals_request {
    using response_type = struct list_by_request_id_party_fixing_withdrawals_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.party_fixing_withdrawals.list_by_request_id";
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
    std::optional<party_fixing_withdrawals_filter> filter;

    friend bool operator==(const list_by_request_id_party_fixing_withdrawals_request&,
                           const list_by_request_id_party_fixing_withdrawals_request&) = default;
};

struct list_by_request_id_party_fixing_withdrawals_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::party_fixing_withdrawal> party_fixing_withdrawals;
    std::uint64_t total{};

    friend bool operator==(const list_by_request_id_party_fixing_withdrawals_response&,
                           const list_by_request_id_party_fixing_withdrawals_response&) = default;
};

struct list_party_fixing_withdrawal_versions_request {
    using response_type = struct list_party_fixing_withdrawal_versions_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.party_fixing_withdrawals_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    party_fixing_withdrawal_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<party_fixing_withdrawal_versions_filter> filter;

    friend bool operator==(const list_party_fixing_withdrawal_versions_request&,
                           const list_party_fixing_withdrawal_versions_request&) = default;
};

struct list_party_fixing_withdrawal_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::marketdata::domain::party_fixing_withdrawal> versions;
    std::uint64_t total{};

    friend bool operator==(const list_party_fixing_withdrawal_versions_response&,
                           const list_party_fixing_withdrawal_versions_response&) = default;
};

struct get_party_fixing_withdrawal_version_request {
    using response_type = struct get_party_fixing_withdrawal_version_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.party_fixing_withdrawals_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    party_fixing_withdrawal_version_key key;

    friend bool operator==(const get_party_fixing_withdrawal_version_request&,
                           const get_party_fixing_withdrawal_version_request&) = default;
};

struct get_party_fixing_withdrawal_version_response {
    ores::utility::domain::result result;
    std::optional<ores::marketdata::domain::party_fixing_withdrawal> version;

    friend bool operator==(const get_party_fixing_withdrawal_version_response&,
                           const get_party_fixing_withdrawal_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace party_fixing_withdrawal_event_subjects {
inline constexpr std::string_view created = "marketdata.v1.events.party_fixing_withdrawals.created";
inline constexpr std::string_view updated = "marketdata.v1.events.party_fixing_withdrawals.updated";
inline constexpr std::string_view deleted = "marketdata.v1.events.party_fixing_withdrawals.deleted";
}
/**
 * @brief The members of party_fixing_withdrawal_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawal_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &party_fixing_withdrawal_key::id},
    };
}

/**
 * @brief The members of party_fixing_withdrawal_lookup, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawal_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &party_fixing_withdrawal_lookup::key},
        utility::codec::field{"party_fixing_withdrawal",
                              &party_fixing_withdrawal_lookup::party_fixing_withdrawal},
    };
}

/**
 * @brief The members of party_fixing_withdrawals_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawals_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"request_id", &party_fixing_withdrawals_filter::request_id},
        utility::codec::field{"fixing_request_id",
                              &party_fixing_withdrawals_filter::fixing_request_id},
        utility::codec::field{"reason_code", &party_fixing_withdrawals_filter::reason_code},
        utility::codec::field{"id_one_of", &party_fixing_withdrawals_filter::id_one_of},
        utility::codec::field{"request_id_one_of",
                              &party_fixing_withdrawals_filter::request_id_one_of},
        utility::codec::field{"fixing_request_id_one_of",
                              &party_fixing_withdrawals_filter::fixing_request_id_one_of},
        utility::codec::field{"reason_code_one_of",
                              &party_fixing_withdrawals_filter::reason_code_one_of},
    };
}

/**
 * @brief The members of party_fixing_withdrawal_event, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawal_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &party_fixing_withdrawal_event::event_id},
        utility::codec::field{"key", &party_fixing_withdrawal_event::key},
        utility::codec::field{"action", &party_fixing_withdrawal_event::action},
        utility::codec::field{"version", &party_fixing_withdrawal_event::version},
        utility::codec::field{"occurred_at", &party_fixing_withdrawal_event::occurred_at},
        utility::codec::field{"correlation_id", &party_fixing_withdrawal_event::correlation_id},
    };
}

/**
 * @brief The members of party_fixing_withdrawal_version_key, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawal_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"party_fixing_withdrawal",
                              &party_fixing_withdrawal_version_key::party_fixing_withdrawal},
        utility::codec::field{"version", &party_fixing_withdrawal_version_key::version},
    };
}

/**
 * @brief The members of party_fixing_withdrawal_versions_filter, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<party_fixing_withdrawal_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &party_fixing_withdrawal_versions_filter::version},
        utility::codec::field{"from_version",
                              &party_fixing_withdrawal_versions_filter::from_version},
        utility::codec::field{"to_version", &party_fixing_withdrawal_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_party_fixing_withdrawals_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_party_fixing_withdrawals_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_party_fixing_withdrawals_request::offset},
        utility::codec::field{"limit", &list_party_fixing_withdrawals_request::limit},
        utility::codec::field{"order", &list_party_fixing_withdrawals_request::order},
        utility::codec::field{"filter", &list_party_fixing_withdrawals_request::filter},
        utility::codec::field{"as_of", &list_party_fixing_withdrawals_request::as_of},
    };
}

/**
 * @brief The members of list_party_fixing_withdrawals_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_party_fixing_withdrawals_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_party_fixing_withdrawals_response::result},
        utility::codec::field{"party_fixing_withdrawals",
                              &list_party_fixing_withdrawals_response::party_fixing_withdrawals},
        utility::codec::field{"total", &list_party_fixing_withdrawals_response::total},
    };
}

/**
 * @brief The members of get_party_fixing_withdrawal_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_party_fixing_withdrawal_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_party_fixing_withdrawal_request::key},
    };
}

/**
 * @brief The members of get_party_fixing_withdrawal_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_party_fixing_withdrawal_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_party_fixing_withdrawal_response::result},
        utility::codec::field{"party_fixing_withdrawal",
                              &get_party_fixing_withdrawal_response::party_fixing_withdrawal},
    };
}

/**
 * @brief The members of get_many_party_fixing_withdrawals_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_party_fixing_withdrawals_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_party_fixing_withdrawals_request::keys},
    };
}

/**
 * @brief The members of get_many_party_fixing_withdrawals_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_party_fixing_withdrawals_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_party_fixing_withdrawals_response::result},
        utility::codec::field{"entries", &get_many_party_fixing_withdrawals_response::entries},
    };
}

/**
 * @brief The members of list_by_request_id_party_fixing_withdrawals_request, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_request_id_party_fixing_withdrawals_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"request_id",
                              &list_by_request_id_party_fixing_withdrawals_request::request_id},
        utility::codec::field{"scope", &list_by_request_id_party_fixing_withdrawals_request::scope},
        utility::codec::field{"offset",
                              &list_by_request_id_party_fixing_withdrawals_request::offset},
        utility::codec::field{"limit", &list_by_request_id_party_fixing_withdrawals_request::limit},
        utility::codec::field{"order", &list_by_request_id_party_fixing_withdrawals_request::order},
        utility::codec::field{"filter",
                              &list_by_request_id_party_fixing_withdrawals_request::filter},
    };
}

/**
 * @brief The members of list_by_request_id_party_fixing_withdrawals_response, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_request_id_party_fixing_withdrawals_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result",
                              &list_by_request_id_party_fixing_withdrawals_response::result},
        utility::codec::field{
            "party_fixing_withdrawals",
            &list_by_request_id_party_fixing_withdrawals_response::party_fixing_withdrawals},
        utility::codec::field{"total",
                              &list_by_request_id_party_fixing_withdrawals_response::total},
    };
}

/**
 * @brief The members of list_party_fixing_withdrawal_versions_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_party_fixing_withdrawal_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_party_fixing_withdrawal_versions_request::key},
        utility::codec::field{"offset", &list_party_fixing_withdrawal_versions_request::offset},
        utility::codec::field{"limit", &list_party_fixing_withdrawal_versions_request::limit},
        utility::codec::field{"order", &list_party_fixing_withdrawal_versions_request::order},
        utility::codec::field{"filter", &list_party_fixing_withdrawal_versions_request::filter},
    };
}

/**
 * @brief The members of list_party_fixing_withdrawal_versions_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_party_fixing_withdrawal_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_party_fixing_withdrawal_versions_response::result},
        utility::codec::field{"versions",
                              &list_party_fixing_withdrawal_versions_response::versions},
        utility::codec::field{"total", &list_party_fixing_withdrawal_versions_response::total},
    };
}

/**
 * @brief The members of get_party_fixing_withdrawal_version_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_party_fixing_withdrawal_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_party_fixing_withdrawal_version_request::key},
    };
}

/**
 * @brief The members of get_party_fixing_withdrawal_version_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_party_fixing_withdrawal_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_party_fixing_withdrawal_version_response::result},
        utility::codec::field{"version", &get_party_fixing_withdrawal_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_key& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_key& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_lookup> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_lookup& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_lookup
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_lookup& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawals_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawals_filter& v);
    static ores::marketdata::messaging::party_fixing_withdrawals_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawals_filter& v);
    static ores::marketdata::messaging::party_fixing_withdrawals_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_event> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_event& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_event
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_event& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_version_key& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_version_key& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_versions_filter& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_versions_filter& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_withdrawals_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawals_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawals_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_withdrawals_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawals_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawals_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_party_fixing_withdrawal_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_party_fixing_withdrawal_request& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_party_fixing_withdrawal_request& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_party_fixing_withdrawal_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_party_fixing_withdrawal_response& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_party_fixing_withdrawal_response& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_party_fixing_withdrawals_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::get_many_party_fixing_withdrawals_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::get_many_party_fixing_withdrawals_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_many_party_fixing_withdrawals_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_many_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::get_many_party_fixing_withdrawals_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_many_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::get_many_party_fixing_withdrawals_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request& v);
    static ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response& v);
    static ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response& v);
    static ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_party_fixing_withdrawal_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_party_fixing_withdrawal_version_request& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_version_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::get_party_fixing_withdrawal_version_request& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_party_fixing_withdrawal_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_party_fixing_withdrawal_version_response& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_version_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::marketdata::messaging::get_party_fixing_withdrawal_version_response& v);
    static ores::marketdata::messaging::get_party_fixing_withdrawal_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
