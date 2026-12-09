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
#ifndef ORES_TRADING_API_MESSAGING_GENERATED_SCHEDULE_PROTOCOL_HPP
#define ORES_TRADING_API_MESSAGING_GENERATED_SCHEDULE_PROTOCOL_HPP

#include "ores.trading.api/domain/generated_schedule_codec.hpp"
#include "ores.trading.api/export.hpp"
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

namespace ores::trading::messaging {

struct generated_schedule_key {
    boost::uuids::uuid trade_id;
    std::string owner_role;
    int owner_number{};
    std::string generated_kind;

    friend bool operator==(const generated_schedule_key&, const generated_schedule_key&) = default;
};

struct generated_schedule_write {
    boost::uuids::uuid trade_id;
    std::string owner_role;
    int owner_number{};
    std::string generated_kind;
    std::string source_schedule_role;
    int source_sequence_number{};
    std::chrono::year_month_day horizon_first;
    std::chrono::year_month_day horizon_last;
    std::string calendar_codes;
    std::chrono::system_clock::time_point computed_at;
    bool is_stale{};

    friend bool operator==(const generated_schedule_write&,
                           const generated_schedule_write&) = default;
};

struct generated_schedule_change {
    generated_schedule_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const generated_schedule_change&,
                           const generated_schedule_change&) = default;
};

struct generated_schedule_removal {
    generated_schedule_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const generated_schedule_removal&,
                           const generated_schedule_removal&) = default;
};

struct generated_schedule_lookup {
    generated_schedule_key key;
    std::optional<ores::trading::domain::generated_schedule> generated_schedule;

    friend bool operator==(const generated_schedule_lookup&,
                           const generated_schedule_lookup&) = default;
};

struct generated_schedules_filter {
    std::optional<boost::uuids::uuid> trade_id;
    std::optional<std::vector<boost::uuids::uuid>> trade_id_one_of;

    friend bool operator==(const generated_schedules_filter&,
                           const generated_schedules_filter&) = default;
};

struct generated_schedule_event {
    boost::uuids::uuid event_id;
    generated_schedule_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const generated_schedule_event&,
                           const generated_schedule_event&) = default;
};

struct generated_schedule_version_key {
    generated_schedule_key generated_schedule;
    std::uint32_t version{};

    friend bool operator==(const generated_schedule_version_key&,
                           const generated_schedule_version_key&) = default;
};

struct generated_schedule_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const generated_schedule_versions_filter&,
                           const generated_schedule_versions_filter&) = default;
};

struct list_generated_schedules_request {
    using response_type = struct list_generated_schedules_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.list";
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
    std::optional<generated_schedules_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_generated_schedules_request&,
                           const list_generated_schedules_request&) = default;
};

struct list_generated_schedules_response {
    ores::utility::domain::result result;
    std::vector<ores::trading::domain::generated_schedule> generated_schedules;
    std::uint64_t total{};

    friend bool operator==(const list_generated_schedules_response&,
                           const list_generated_schedules_response&) = default;
};

struct get_generated_schedule_request {
    using response_type = struct get_generated_schedule_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    generated_schedule_key key;

    friend bool operator==(const get_generated_schedule_request&,
                           const get_generated_schedule_request&) = default;
};

struct get_generated_schedule_response {
    ores::utility::domain::result result;
    std::optional<ores::trading::domain::generated_schedule> generated_schedule;

    friend bool operator==(const get_generated_schedule_response&,
                           const get_generated_schedule_response&) = default;
};

struct get_many_generated_schedules_request {
    using response_type = struct get_many_generated_schedules_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<generated_schedule_key> keys;

    friend bool operator==(const get_many_generated_schedules_request&,
                           const get_many_generated_schedules_request&) = default;
};

struct get_many_generated_schedules_response {
    ores::utility::domain::result result;
    std::vector<generated_schedule_lookup> entries;

    friend bool operator==(const get_many_generated_schedules_response&,
                           const get_many_generated_schedules_response&) = default;
};

struct put_generated_schedule_request {
    using response_type = struct put_generated_schedule_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    generated_schedule_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_generated_schedule_request&,
                           const put_generated_schedule_request&) = default;
};

struct put_generated_schedule_response {
    ores::utility::domain::result result;
    std::optional<ores::trading::domain::generated_schedule> generated_schedule;

    friend bool operator==(const put_generated_schedule_response&,
                           const put_generated_schedule_response&) = default;
};

struct put_many_generated_schedules_request {
    using response_type = struct put_many_generated_schedules_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<generated_schedule_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_generated_schedules_request&,
                           const put_many_generated_schedules_request&) = default;
};

struct put_many_generated_schedules_response {
    ores::utility::domain::result result;
    std::vector<ores::trading::domain::generated_schedule> generated_schedules;

    friend bool operator==(const put_many_generated_schedules_response&,
                           const put_many_generated_schedules_response&) = default;
};

struct delete_generated_schedule_request {
    using response_type = struct delete_generated_schedule_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    generated_schedule_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_generated_schedule_request&,
                           const delete_generated_schedule_request&) = default;
};

struct delete_generated_schedule_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_generated_schedule_response&,
                           const delete_generated_schedule_response&) = default;
};

struct delete_many_generated_schedules_request {
    using response_type = struct delete_many_generated_schedules_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<generated_schedule_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_generated_schedules_request&,
                           const delete_many_generated_schedules_request&) = default;
};

struct delete_many_generated_schedules_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_generated_schedules_response&,
                           const delete_many_generated_schedules_response&) = default;
};

struct list_by_trade_id_generated_schedules_request {
    using response_type = struct list_by_trade_id_generated_schedules_response;
    static constexpr std::string_view nats_subject =
        "trading.v1.generated_schedules.list_by_trade_id";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid trade_id;
    ores::utility::domain::scope scope = ores::utility::domain::scope::direct;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<generated_schedules_filter> filter;

    friend bool operator==(const list_by_trade_id_generated_schedules_request&,
                           const list_by_trade_id_generated_schedules_request&) = default;
};

struct list_by_trade_id_generated_schedules_response {
    ores::utility::domain::result result;
    std::vector<ores::trading::domain::generated_schedule> generated_schedules;
    std::uint64_t total{};

    friend bool operator==(const list_by_trade_id_generated_schedules_response&,
                           const list_by_trade_id_generated_schedules_response&) = default;
};

struct list_generated_schedule_versions_request {
    using response_type = struct list_generated_schedule_versions_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    generated_schedule_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<generated_schedule_versions_filter> filter;

    friend bool operator==(const list_generated_schedule_versions_request&,
                           const list_generated_schedule_versions_request&) = default;
};

struct list_generated_schedule_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::trading::domain::generated_schedule> versions;
    std::uint64_t total{};

    friend bool operator==(const list_generated_schedule_versions_response&,
                           const list_generated_schedule_versions_response&) = default;
};

struct get_generated_schedule_version_request {
    using response_type = struct get_generated_schedule_version_response;
    static constexpr std::string_view nats_subject = "trading.v1.generated_schedules_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    generated_schedule_version_key key;

    friend bool operator==(const get_generated_schedule_version_request&,
                           const get_generated_schedule_version_request&) = default;
};

struct get_generated_schedule_version_response {
    ores::utility::domain::result result;
    std::optional<ores::trading::domain::generated_schedule> version;

    friend bool operator==(const get_generated_schedule_version_response&,
                           const get_generated_schedule_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace generated_schedule_event_subjects {
inline constexpr std::string_view created = "trading.v1.events.generated_schedules.created";
inline constexpr std::string_view updated = "trading.v1.events.generated_schedules.updated";
inline constexpr std::string_view deleted = "trading.v1.events.generated_schedules.deleted";
}
/**
 * @brief The members of generated_schedule_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"trade_id", &generated_schedule_key::trade_id},
        utility::codec::field{"owner_role", &generated_schedule_key::owner_role},
        utility::codec::field{"owner_number", &generated_schedule_key::owner_number},
        utility::codec::field{"generated_kind", &generated_schedule_key::generated_kind},
    };
}

/**
 * @brief The members of generated_schedule_write, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"trade_id", &generated_schedule_write::trade_id},
        utility::codec::field{"owner_role", &generated_schedule_write::owner_role},
        utility::codec::field{"owner_number", &generated_schedule_write::owner_number},
        utility::codec::field{"generated_kind", &generated_schedule_write::generated_kind},
        utility::codec::field{"source_schedule_role",
                              &generated_schedule_write::source_schedule_role},
        utility::codec::field{"source_sequence_number",
                              &generated_schedule_write::source_sequence_number},
        utility::codec::field{"horizon_first", &generated_schedule_write::horizon_first},
        utility::codec::field{"horizon_last", &generated_schedule_write::horizon_last},
        utility::codec::field{"calendar_codes", &generated_schedule_write::calendar_codes},
        utility::codec::field{"computed_at", &generated_schedule_write::computed_at},
        utility::codec::field{"is_stale", &generated_schedule_write::is_stale},
    };
}

/**
 * @brief The members of generated_schedule_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &generated_schedule_change::write},
        utility::codec::field{"precondition", &generated_schedule_change::precondition},
    };
}

/**
 * @brief The members of generated_schedule_removal, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &generated_schedule_removal::key},
        utility::codec::field{"precondition", &generated_schedule_removal::precondition},
    };
}

/**
 * @brief The members of generated_schedule_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &generated_schedule_lookup::key},
        utility::codec::field{"generated_schedule", &generated_schedule_lookup::generated_schedule},
    };
}

/**
 * @brief The members of generated_schedules_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedules_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"trade_id", &generated_schedules_filter::trade_id},
        utility::codec::field{"trade_id_one_of", &generated_schedules_filter::trade_id_one_of},
    };
}

/**
 * @brief The members of generated_schedule_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &generated_schedule_event::event_id},
        utility::codec::field{"key", &generated_schedule_event::key},
        utility::codec::field{"action", &generated_schedule_event::action},
        utility::codec::field{"version", &generated_schedule_event::version},
        utility::codec::field{"occurred_at", &generated_schedule_event::occurred_at},
        utility::codec::field{"correlation_id", &generated_schedule_event::correlation_id},
    };
}

/**
 * @brief The members of generated_schedule_version_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"generated_schedule",
                              &generated_schedule_version_key::generated_schedule},
        utility::codec::field{"version", &generated_schedule_version_key::version},
    };
}

/**
 * @brief The members of generated_schedule_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &generated_schedule_versions_filter::version},
        utility::codec::field{"from_version", &generated_schedule_versions_filter::from_version},
        utility::codec::field{"to_version", &generated_schedule_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_generated_schedules_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_generated_schedules_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_generated_schedules_request::offset},
        utility::codec::field{"limit", &list_generated_schedules_request::limit},
        utility::codec::field{"order", &list_generated_schedules_request::order},
        utility::codec::field{"filter", &list_generated_schedules_request::filter},
        utility::codec::field{"as_of", &list_generated_schedules_request::as_of},
    };
}

/**
 * @brief The members of list_generated_schedules_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_generated_schedules_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_generated_schedules_response::result},
        utility::codec::field{"generated_schedules",
                              &list_generated_schedules_response::generated_schedules},
        utility::codec::field{"total", &list_generated_schedules_response::total},
    };
}

/**
 * @brief The members of get_generated_schedule_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_generated_schedule_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_generated_schedule_request::key},
    };
}

/**
 * @brief The members of get_generated_schedule_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_generated_schedule_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_generated_schedule_response::result},
        utility::codec::field{"generated_schedule",
                              &get_generated_schedule_response::generated_schedule},
    };
}

/**
 * @brief The members of get_many_generated_schedules_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_generated_schedules_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_generated_schedules_request::keys},
    };
}

/**
 * @brief The members of get_many_generated_schedules_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_generated_schedules_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_generated_schedules_response::result},
        utility::codec::field{"entries", &get_many_generated_schedules_response::entries},
    };
}

/**
 * @brief The members of put_generated_schedule_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_generated_schedule_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_generated_schedule_request::change},
        utility::codec::field{"intent", &put_generated_schedule_request::intent},
    };
}

/**
 * @brief The members of put_generated_schedule_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_generated_schedule_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_generated_schedule_response::result},
        utility::codec::field{"generated_schedule",
                              &put_generated_schedule_response::generated_schedule},
    };
}

/**
 * @brief The members of put_many_generated_schedules_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_generated_schedules_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_generated_schedules_request::changes},
        utility::codec::field{"intent", &put_many_generated_schedules_request::intent},
    };
}

/**
 * @brief The members of put_many_generated_schedules_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_generated_schedules_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_generated_schedules_response::result},
        utility::codec::field{"generated_schedules",
                              &put_many_generated_schedules_response::generated_schedules},
    };
}

/**
 * @brief The members of delete_generated_schedule_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_generated_schedule_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_generated_schedule_request::removal},
        utility::codec::field{"intent", &delete_generated_schedule_request::intent},
    };
}

/**
 * @brief The members of delete_generated_schedule_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_generated_schedule_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_generated_schedule_response::result},
    };
}

/**
 * @brief The members of delete_many_generated_schedules_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_generated_schedules_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals", &delete_many_generated_schedules_request::removals},
        utility::codec::field{"intent", &delete_many_generated_schedules_request::intent},
    };
}

/**
 * @brief The members of delete_many_generated_schedules_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_generated_schedules_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_generated_schedules_response::result},
    };
}

/**
 * @brief The members of list_by_trade_id_generated_schedules_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_trade_id_generated_schedules_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"trade_id", &list_by_trade_id_generated_schedules_request::trade_id},
        utility::codec::field{"scope", &list_by_trade_id_generated_schedules_request::scope},
        utility::codec::field{"offset", &list_by_trade_id_generated_schedules_request::offset},
        utility::codec::field{"limit", &list_by_trade_id_generated_schedules_request::limit},
        utility::codec::field{"order", &list_by_trade_id_generated_schedules_request::order},
        utility::codec::field{"filter", &list_by_trade_id_generated_schedules_request::filter},
    };
}

/**
 * @brief The members of list_by_trade_id_generated_schedules_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_trade_id_generated_schedules_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_by_trade_id_generated_schedules_response::result},
        utility::codec::field{"generated_schedules",
                              &list_by_trade_id_generated_schedules_response::generated_schedules},
        utility::codec::field{"total", &list_by_trade_id_generated_schedules_response::total},
    };
}

/**
 * @brief The members of list_generated_schedule_versions_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_generated_schedule_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_generated_schedule_versions_request::key},
        utility::codec::field{"offset", &list_generated_schedule_versions_request::offset},
        utility::codec::field{"limit", &list_generated_schedule_versions_request::limit},
        utility::codec::field{"order", &list_generated_schedule_versions_request::order},
        utility::codec::field{"filter", &list_generated_schedule_versions_request::filter},
    };
}

/**
 * @brief The members of list_generated_schedule_versions_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_generated_schedule_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_generated_schedule_versions_response::result},
        utility::codec::field{"versions", &list_generated_schedule_versions_response::versions},
        utility::codec::field{"total", &list_generated_schedule_versions_response::total},
    };
}

/**
 * @brief The members of get_generated_schedule_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_generated_schedule_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_generated_schedule_version_request::key},
    };
}

/**
 * @brief The members of get_generated_schedule_version_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_generated_schedule_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_generated_schedule_version_response::result},
        utility::codec::field{"version", &get_generated_schedule_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_key& v);
    static ores::trading::messaging::generated_schedule_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_key& v);
    static ores::trading::messaging::generated_schedule_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_write> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_write& v);
    static ores::trading::messaging::generated_schedule_write read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_write& v);
    static ores::trading::messaging::generated_schedule_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_change& v);
    static ores::trading::messaging::generated_schedule_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_change& v);
    static ores::trading::messaging::generated_schedule_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_removal> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_removal& v);
    static ores::trading::messaging::generated_schedule_removal read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_removal& v);
    static ores::trading::messaging::generated_schedule_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_lookup& v);
    static ores::trading::messaging::generated_schedule_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_lookup& v);
    static ores::trading::messaging::generated_schedule_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedules_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedules_filter& v);
    static ores::trading::messaging::generated_schedules_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedules_filter& v);
    static ores::trading::messaging::generated_schedules_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generated_schedule_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generated_schedule_event& v);
    static ores::trading::messaging::generated_schedule_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generated_schedule_event& v);
    static ores::trading::messaging::generated_schedule_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::generated_schedule_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::generated_schedule_version_key& v);
    static ores::trading::messaging::generated_schedule_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::generated_schedule_version_key& v);
    static ores::trading::messaging::generated_schedule_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::generated_schedule_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::generated_schedule_versions_filter& v);
    static ores::trading::messaging::generated_schedule_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::generated_schedule_versions_filter& v);
    static ores::trading::messaging::generated_schedule_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_generated_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_generated_schedules_request& v);
    static ores::trading::messaging::list_generated_schedules_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_generated_schedules_request& v);
    static ores::trading::messaging::list_generated_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_generated_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_generated_schedules_response& v);
    static ores::trading::messaging::list_generated_schedules_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_generated_schedules_response& v);
    static ores::trading::messaging::list_generated_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_generated_schedule_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_generated_schedule_request& v);
    static ores::trading::messaging::get_generated_schedule_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_generated_schedule_request& v);
    static ores::trading::messaging::get_generated_schedule_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_generated_schedule_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_generated_schedule_response& v);
    static ores::trading::messaging::get_generated_schedule_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_generated_schedule_response& v);
    static ores::trading::messaging::get_generated_schedule_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_many_generated_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_many_generated_schedules_request& v);
    static ores::trading::messaging::get_many_generated_schedules_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_many_generated_schedules_request& v);
    static ores::trading::messaging::get_many_generated_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_many_generated_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_many_generated_schedules_response& v);
    static ores::trading::messaging::get_many_generated_schedules_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_many_generated_schedules_response& v);
    static ores::trading::messaging::get_many_generated_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_generated_schedule_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_generated_schedule_request& v);
    static ores::trading::messaging::put_generated_schedule_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_generated_schedule_request& v);
    static ores::trading::messaging::put_generated_schedule_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_generated_schedule_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_generated_schedule_response& v);
    static ores::trading::messaging::put_generated_schedule_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_generated_schedule_response& v);
    static ores::trading::messaging::put_generated_schedule_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_many_generated_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_many_generated_schedules_request& v);
    static ores::trading::messaging::put_many_generated_schedules_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_many_generated_schedules_request& v);
    static ores::trading::messaging::put_many_generated_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_many_generated_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_many_generated_schedules_response& v);
    static ores::trading::messaging::put_many_generated_schedules_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_many_generated_schedules_response& v);
    static ores::trading::messaging::put_many_generated_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::delete_generated_schedule_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::delete_generated_schedule_request& v);
    static ores::trading::messaging::delete_generated_schedule_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::delete_generated_schedule_request& v);
    static ores::trading::messaging::delete_generated_schedule_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::delete_generated_schedule_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::delete_generated_schedule_response& v);
    static ores::trading::messaging::delete_generated_schedule_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::delete_generated_schedule_response& v);
    static ores::trading::messaging::delete_generated_schedule_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::delete_many_generated_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::delete_many_generated_schedules_request& v);
    static ores::trading::messaging::delete_many_generated_schedules_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::delete_many_generated_schedules_request& v);
    static ores::trading::messaging::delete_many_generated_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::delete_many_generated_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::delete_many_generated_schedules_response& v);
    static ores::trading::messaging::delete_many_generated_schedules_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::delete_many_generated_schedules_response& v);
    static ores::trading::messaging::delete_many_generated_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_by_trade_id_generated_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_by_trade_id_generated_schedules_request& v);
    static ores::trading::messaging::list_by_trade_id_generated_schedules_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_by_trade_id_generated_schedules_request& v);
    static ores::trading::messaging::list_by_trade_id_generated_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_by_trade_id_generated_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_by_trade_id_generated_schedules_response& v);
    static ores::trading::messaging::list_by_trade_id_generated_schedules_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_by_trade_id_generated_schedules_response& v);
    static ores::trading::messaging::list_by_trade_id_generated_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_generated_schedule_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_generated_schedule_versions_request& v);
    static ores::trading::messaging::list_generated_schedule_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_generated_schedule_versions_request& v);
    static ores::trading::messaging::list_generated_schedule_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::list_generated_schedule_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::list_generated_schedule_versions_response& v);
    static ores::trading::messaging::list_generated_schedule_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_generated_schedule_versions_response& v);
    static ores::trading::messaging::list_generated_schedule_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_generated_schedule_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_generated_schedule_version_request& v);
    static ores::trading::messaging::get_generated_schedule_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_generated_schedule_version_request& v);
    static ores::trading::messaging::get_generated_schedule_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_generated_schedule_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_generated_schedule_version_response& v);
    static ores::trading::messaging::get_generated_schedule_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_generated_schedule_version_response& v);
    static ores::trading::messaging::get_generated_schedule_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
