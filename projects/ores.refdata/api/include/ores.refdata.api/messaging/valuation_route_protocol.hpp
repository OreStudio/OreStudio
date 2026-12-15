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
#ifndef ORES_REFDATA_API_MESSAGING_VALUATION_ROUTE_PROTOCOL_HPP
#define ORES_REFDATA_API_MESSAGING_VALUATION_ROUTE_PROTOCOL_HPP

#include "ores.refdata.api/domain/valuation_route_codec.hpp"
#include "ores.refdata.api/export.hpp"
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

namespace ores::refdata::messaging {

struct valuation_route_key {
    std::string code;

    friend bool operator==(const valuation_route_key&, const valuation_route_key&) = default;
};

struct valuation_route_write {
    std::string code;
    std::string name;
    std::string description;
    int display_order{};

    friend bool operator==(const valuation_route_write&, const valuation_route_write&) = default;
};

struct valuation_route_change {
    valuation_route_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const valuation_route_change&, const valuation_route_change&) = default;
};

struct valuation_route_removal {
    valuation_route_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const valuation_route_removal&,
                           const valuation_route_removal&) = default;
};

struct valuation_route_lookup {
    valuation_route_key key;
    std::optional<ores::refdata::domain::valuation_route> valuation_route;

    friend bool operator==(const valuation_route_lookup&, const valuation_route_lookup&) = default;
};

struct valuation_routes_filter {
    std::optional<std::vector<std::string>> code_one_of;

    friend bool operator==(const valuation_routes_filter&,
                           const valuation_routes_filter&) = default;
};

struct valuation_route_event {
    boost::uuids::uuid event_id;
    valuation_route_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const valuation_route_event&, const valuation_route_event&) = default;
};

struct valuation_route_version_key {
    valuation_route_key valuation_route;
    std::uint32_t version{};

    friend bool operator==(const valuation_route_version_key&,
                           const valuation_route_version_key&) = default;
};

struct valuation_route_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const valuation_route_versions_filter&,
                           const valuation_route_versions_filter&) = default;
};

struct list_valuation_routes_request {
    using response_type = struct list_valuation_routes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.list";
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
    std::optional<valuation_routes_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_valuation_routes_request&,
                           const list_valuation_routes_request&) = default;
};

struct list_valuation_routes_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::valuation_route> types;
    std::uint64_t total{};

    friend bool operator==(const list_valuation_routes_response&,
                           const list_valuation_routes_response&) = default;
};

struct get_valuation_route_request {
    using response_type = struct get_valuation_route_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    valuation_route_key key;

    friend bool operator==(const get_valuation_route_request&,
                           const get_valuation_route_request&) = default;
};

struct get_valuation_route_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::valuation_route> valuation_route;

    friend bool operator==(const get_valuation_route_response&,
                           const get_valuation_route_response&) = default;
};

struct get_many_valuation_routes_request {
    using response_type = struct get_many_valuation_routes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<valuation_route_key> keys;

    friend bool operator==(const get_many_valuation_routes_request&,
                           const get_many_valuation_routes_request&) = default;
};

struct get_many_valuation_routes_response {
    ores::utility::domain::result result;
    std::vector<valuation_route_lookup> entries;

    friend bool operator==(const get_many_valuation_routes_response&,
                           const get_many_valuation_routes_response&) = default;
};

struct put_valuation_route_request {
    using response_type = struct put_valuation_route_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    valuation_route_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_valuation_route_request&,
                           const put_valuation_route_request&) = default;
};

struct put_valuation_route_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::valuation_route> valuation_route;

    friend bool operator==(const put_valuation_route_response&,
                           const put_valuation_route_response&) = default;
};

struct put_many_valuation_routes_request {
    using response_type = struct put_many_valuation_routes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<valuation_route_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_valuation_routes_request&,
                           const put_many_valuation_routes_request&) = default;
};

struct put_many_valuation_routes_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::valuation_route> types;

    friend bool operator==(const put_many_valuation_routes_response&,
                           const put_many_valuation_routes_response&) = default;
};

struct delete_valuation_route_request {
    using response_type = struct delete_valuation_route_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    valuation_route_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_valuation_route_request&,
                           const delete_valuation_route_request&) = default;
};

struct delete_valuation_route_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_valuation_route_response&,
                           const delete_valuation_route_response&) = default;
};

struct delete_many_valuation_routes_request {
    using response_type = struct delete_many_valuation_routes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<valuation_route_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_valuation_routes_request&,
                           const delete_many_valuation_routes_request&) = default;
};

struct delete_many_valuation_routes_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_valuation_routes_response&,
                           const delete_many_valuation_routes_response&) = default;
};

struct list_valuation_route_versions_request {
    using response_type = struct list_valuation_route_versions_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    valuation_route_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<valuation_route_versions_filter> filter;

    friend bool operator==(const list_valuation_route_versions_request&,
                           const list_valuation_route_versions_request&) = default;
};

struct list_valuation_route_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::valuation_route> versions;
    std::uint64_t total{};

    friend bool operator==(const list_valuation_route_versions_response&,
                           const list_valuation_route_versions_response&) = default;
};

struct get_valuation_route_version_request {
    using response_type = struct get_valuation_route_version_response;
    static constexpr std::string_view nats_subject = "refdata.v1.valuation_routes_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    valuation_route_version_key key;

    friend bool operator==(const get_valuation_route_version_request&,
                           const get_valuation_route_version_request&) = default;
};

struct get_valuation_route_version_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::valuation_route> version;

    friend bool operator==(const get_valuation_route_version_response&,
                           const get_valuation_route_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace valuation_route_event_subjects {
inline constexpr std::string_view created = "refdata.v1.events.valuation_routes.created";
inline constexpr std::string_view updated = "refdata.v1.events.valuation_routes.updated";
inline constexpr std::string_view deleted = "refdata.v1.events.valuation_routes.deleted";
}
/**
 * @brief The members of valuation_route_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"code", &valuation_route_key::code},
    };
}

/**
 * @brief The members of valuation_route_write, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"code", &valuation_route_write::code},
        utility::codec::field{"name", &valuation_route_write::name},
        utility::codec::field{"description", &valuation_route_write::description},
        utility::codec::field{"display_order", &valuation_route_write::display_order},
    };
}

/**
 * @brief The members of valuation_route_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &valuation_route_change::write},
        utility::codec::field{"precondition", &valuation_route_change::precondition},
    };
}

/**
 * @brief The members of valuation_route_removal, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &valuation_route_removal::key},
        utility::codec::field{"precondition", &valuation_route_removal::precondition},
    };
}

/**
 * @brief The members of valuation_route_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &valuation_route_lookup::key},
        utility::codec::field{"valuation_route", &valuation_route_lookup::valuation_route},
    };
}

/**
 * @brief The members of valuation_routes_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_routes_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"code_one_of", &valuation_routes_filter::code_one_of},
    };
}

/**
 * @brief The members of valuation_route_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &valuation_route_event::event_id},
        utility::codec::field{"key", &valuation_route_event::key},
        utility::codec::field{"action", &valuation_route_event::action},
        utility::codec::field{"version", &valuation_route_event::version},
        utility::codec::field{"occurred_at", &valuation_route_event::occurred_at},
        utility::codec::field{"correlation_id", &valuation_route_event::correlation_id},
    };
}

/**
 * @brief The members of valuation_route_version_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"valuation_route", &valuation_route_version_key::valuation_route},
        utility::codec::field{"version", &valuation_route_version_key::version},
    };
}

/**
 * @brief The members of valuation_route_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<valuation_route_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &valuation_route_versions_filter::version},
        utility::codec::field{"from_version", &valuation_route_versions_filter::from_version},
        utility::codec::field{"to_version", &valuation_route_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_valuation_routes_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_valuation_routes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_valuation_routes_request::offset},
        utility::codec::field{"limit", &list_valuation_routes_request::limit},
        utility::codec::field{"order", &list_valuation_routes_request::order},
        utility::codec::field{"filter", &list_valuation_routes_request::filter},
        utility::codec::field{"as_of", &list_valuation_routes_request::as_of},
    };
}

/**
 * @brief The members of list_valuation_routes_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_valuation_routes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_valuation_routes_response::result},
        utility::codec::field{"types", &list_valuation_routes_response::types},
        utility::codec::field{"total", &list_valuation_routes_response::total},
    };
}

/**
 * @brief The members of get_valuation_route_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_valuation_route_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_valuation_route_request::key},
    };
}

/**
 * @brief The members of get_valuation_route_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_valuation_route_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_valuation_route_response::result},
        utility::codec::field{"valuation_route", &get_valuation_route_response::valuation_route},
    };
}

/**
 * @brief The members of get_many_valuation_routes_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_valuation_routes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_valuation_routes_request::keys},
    };
}

/**
 * @brief The members of get_many_valuation_routes_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_valuation_routes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_valuation_routes_response::result},
        utility::codec::field{"entries", &get_many_valuation_routes_response::entries},
    };
}

/**
 * @brief The members of put_valuation_route_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_valuation_route_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_valuation_route_request::change},
        utility::codec::field{"intent", &put_valuation_route_request::intent},
    };
}

/**
 * @brief The members of put_valuation_route_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_valuation_route_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_valuation_route_response::result},
        utility::codec::field{"valuation_route", &put_valuation_route_response::valuation_route},
    };
}

/**
 * @brief The members of put_many_valuation_routes_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_valuation_routes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_valuation_routes_request::changes},
        utility::codec::field{"intent", &put_many_valuation_routes_request::intent},
    };
}

/**
 * @brief The members of put_many_valuation_routes_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_valuation_routes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_valuation_routes_response::result},
        utility::codec::field{"types", &put_many_valuation_routes_response::types},
    };
}

/**
 * @brief The members of delete_valuation_route_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_valuation_route_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_valuation_route_request::removal},
        utility::codec::field{"intent", &delete_valuation_route_request::intent},
    };
}

/**
 * @brief The members of delete_valuation_route_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_valuation_route_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_valuation_route_response::result},
    };
}

/**
 * @brief The members of delete_many_valuation_routes_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_many_valuation_routes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals", &delete_many_valuation_routes_request::removals},
        utility::codec::field{"intent", &delete_many_valuation_routes_request::intent},
    };
}

/**
 * @brief The members of delete_many_valuation_routes_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_valuation_routes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_valuation_routes_response::result},
    };
}

/**
 * @brief The members of list_valuation_route_versions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_valuation_route_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_valuation_route_versions_request::key},
        utility::codec::field{"offset", &list_valuation_route_versions_request::offset},
        utility::codec::field{"limit", &list_valuation_route_versions_request::limit},
        utility::codec::field{"order", &list_valuation_route_versions_request::order},
        utility::codec::field{"filter", &list_valuation_route_versions_request::filter},
    };
}

/**
 * @brief The members of list_valuation_route_versions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_valuation_route_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_valuation_route_versions_response::result},
        utility::codec::field{"versions", &list_valuation_route_versions_response::versions},
        utility::codec::field{"total", &list_valuation_route_versions_response::total},
    };
}

/**
 * @brief The members of get_valuation_route_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_valuation_route_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_valuation_route_version_request::key},
    };
}

/**
 * @brief The members of get_valuation_route_version_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_valuation_route_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_valuation_route_version_response::result},
        utility::codec::field{"version", &get_valuation_route_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_key& v);
    static ores::refdata::messaging::valuation_route_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_key& v);
    static ores::refdata::messaging::valuation_route_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_write> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_write& v);
    static ores::refdata::messaging::valuation_route_write read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_write& v);
    static ores::refdata::messaging::valuation_route_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_change& v);
    static ores::refdata::messaging::valuation_route_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_change& v);
    static ores::refdata::messaging::valuation_route_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_removal> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_removal& v);
    static ores::refdata::messaging::valuation_route_removal read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_removal& v);
    static ores::refdata::messaging::valuation_route_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_lookup& v);
    static ores::refdata::messaging::valuation_route_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_lookup& v);
    static ores::refdata::messaging::valuation_route_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_routes_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_routes_filter& v);
    static ores::refdata::messaging::valuation_routes_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_routes_filter& v);
    static ores::refdata::messaging::valuation_routes_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_event& v);
    static ores::refdata::messaging::valuation_route_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::valuation_route_event& v);
    static ores::refdata::messaging::valuation_route_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::valuation_route_version_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::valuation_route_version_key& v);
    static ores::refdata::messaging::valuation_route_version_key read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::valuation_route_version_key& v);
    static ores::refdata::messaging::valuation_route_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::valuation_route_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::valuation_route_versions_filter& v);
    static ores::refdata::messaging::valuation_route_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::valuation_route_versions_filter& v);
    static ores::refdata::messaging::valuation_route_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_valuation_routes_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::list_valuation_routes_request& v);
    static ores::refdata::messaging::list_valuation_routes_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_valuation_routes_request& v);
    static ores::refdata::messaging::list_valuation_routes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_valuation_routes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_valuation_routes_response& v);
    static ores::refdata::messaging::list_valuation_routes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_valuation_routes_response& v);
    static ores::refdata::messaging::list_valuation_routes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::get_valuation_route_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::get_valuation_route_request& v);
    static ores::refdata::messaging::get_valuation_route_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_valuation_route_request& v);
    static ores::refdata::messaging::get_valuation_route_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::get_valuation_route_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::get_valuation_route_response& v);
    static ores::refdata::messaging::get_valuation_route_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_valuation_route_response& v);
    static ores::refdata::messaging::get_valuation_route_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_many_valuation_routes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_many_valuation_routes_request& v);
    static ores::refdata::messaging::get_many_valuation_routes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_many_valuation_routes_request& v);
    static ores::refdata::messaging::get_many_valuation_routes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_many_valuation_routes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_many_valuation_routes_response& v);
    static ores::refdata::messaging::get_many_valuation_routes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_many_valuation_routes_response& v);
    static ores::refdata::messaging::get_many_valuation_routes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::put_valuation_route_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::put_valuation_route_request& v);
    static ores::refdata::messaging::put_valuation_route_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_valuation_route_request& v);
    static ores::refdata::messaging::put_valuation_route_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::put_valuation_route_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::put_valuation_route_response& v);
    static ores::refdata::messaging::put_valuation_route_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_valuation_route_response& v);
    static ores::refdata::messaging::put_valuation_route_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_many_valuation_routes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_many_valuation_routes_request& v);
    static ores::refdata::messaging::put_many_valuation_routes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_many_valuation_routes_request& v);
    static ores::refdata::messaging::put_many_valuation_routes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_many_valuation_routes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_many_valuation_routes_response& v);
    static ores::refdata::messaging::put_many_valuation_routes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_many_valuation_routes_response& v);
    static ores::refdata::messaging::put_many_valuation_routes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_valuation_route_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_valuation_route_request& v);
    static ores::refdata::messaging::delete_valuation_route_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_valuation_route_request& v);
    static ores::refdata::messaging::delete_valuation_route_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_valuation_route_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_valuation_route_response& v);
    static ores::refdata::messaging::delete_valuation_route_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_valuation_route_response& v);
    static ores::refdata::messaging::delete_valuation_route_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_many_valuation_routes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_many_valuation_routes_request& v);
    static ores::refdata::messaging::delete_many_valuation_routes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_many_valuation_routes_request& v);
    static ores::refdata::messaging::delete_many_valuation_routes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_many_valuation_routes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_many_valuation_routes_response& v);
    static ores::refdata::messaging::delete_many_valuation_routes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_many_valuation_routes_response& v);
    static ores::refdata::messaging::delete_many_valuation_routes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_valuation_route_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_valuation_route_versions_request& v);
    static ores::refdata::messaging::list_valuation_route_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_valuation_route_versions_request& v);
    static ores::refdata::messaging::list_valuation_route_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_valuation_route_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_valuation_route_versions_response& v);
    static ores::refdata::messaging::list_valuation_route_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_valuation_route_versions_response& v);
    static ores::refdata::messaging::list_valuation_route_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_valuation_route_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_valuation_route_version_request& v);
    static ores::refdata::messaging::get_valuation_route_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_valuation_route_version_request& v);
    static ores::refdata::messaging::get_valuation_route_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_valuation_route_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_valuation_route_version_response& v);
    static ores::refdata::messaging::get_valuation_route_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_valuation_route_version_response& v);
    static ores::refdata::messaging::get_valuation_route_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
