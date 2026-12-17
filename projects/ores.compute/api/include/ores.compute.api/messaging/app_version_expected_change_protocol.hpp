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
#ifndef ORES_COMPUTE_API_MESSAGING_APP_VERSION_EXPECTED_CHANGE_PROTOCOL_HPP
#define ORES_COMPUTE_API_MESSAGING_APP_VERSION_EXPECTED_CHANGE_PROTOCOL_HPP

#include "ores.compute.api/domain/app_version_expected_change_codec.hpp"
#include "ores.compute.api/export.hpp"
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

namespace ores::compute::messaging {

struct app_version_expected_change_key {
    boost::uuids::uuid id;

    friend bool operator==(const app_version_expected_change_key&,
                           const app_version_expected_change_key&) = default;
};

struct app_version_expected_change_write {
    boost::uuids::uuid id;
    boost::uuids::uuid app_version_id;
    std::optional<std::string> family;
    std::optional<std::string> measure;
    std::optional<std::string> trade_type;
    std::string change_kind;
    std::optional<double> tolerance;
    std::string description;

    friend bool operator==(const app_version_expected_change_write&,
                           const app_version_expected_change_write&) = default;
};

struct app_version_expected_change_change {
    app_version_expected_change_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const app_version_expected_change_change&,
                           const app_version_expected_change_change&) = default;
};

struct app_version_expected_change_removal {
    app_version_expected_change_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const app_version_expected_change_removal&,
                           const app_version_expected_change_removal&) = default;
};

struct app_version_expected_change_lookup {
    app_version_expected_change_key key;
    std::optional<ores::compute::domain::app_version_expected_change> app_version_expected_change;

    friend bool operator==(const app_version_expected_change_lookup&,
                           const app_version_expected_change_lookup&) = default;
};

struct app_version_expected_changes_filter {
    std::optional<boost::uuids::uuid> app_version_id;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> app_version_id_one_of;

    friend bool operator==(const app_version_expected_changes_filter&,
                           const app_version_expected_changes_filter&) = default;
};

struct app_version_expected_change_event {
    boost::uuids::uuid event_id;
    app_version_expected_change_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const app_version_expected_change_event&,
                           const app_version_expected_change_event&) = default;
};

struct app_version_expected_change_version_key {
    app_version_expected_change_key app_version_expected_change;
    std::uint32_t version{};

    friend bool operator==(const app_version_expected_change_version_key&,
                           const app_version_expected_change_version_key&) = default;
};

struct app_version_expected_change_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const app_version_expected_change_versions_filter&,
                           const app_version_expected_change_versions_filter&) = default;
};

struct list_app_version_expected_changes_request {
    using response_type = struct list_app_version_expected_changes_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_version_expected_changes.list";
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
    std::optional<app_version_expected_changes_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_app_version_expected_changes_request&,
                           const list_app_version_expected_changes_request&) = default;
};

struct list_app_version_expected_changes_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_version_expected_change> expected_changes;
    std::uint64_t total{};

    friend bool operator==(const list_app_version_expected_changes_response&,
                           const list_app_version_expected_changes_response&) = default;
};

struct get_app_version_expected_change_request {
    using response_type = struct get_app_version_expected_change_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_version_expected_changes.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_version_expected_change_key key;

    friend bool operator==(const get_app_version_expected_change_request&,
                           const get_app_version_expected_change_request&) = default;
};

struct get_app_version_expected_change_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_version_expected_change> app_version_expected_change;

    friend bool operator==(const get_app_version_expected_change_response&,
                           const get_app_version_expected_change_response&) = default;
};

struct get_many_app_version_expected_changes_request {
    using response_type = struct get_many_app_version_expected_changes_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_version_expected_change_key> keys;

    friend bool operator==(const get_many_app_version_expected_changes_request&,
                           const get_many_app_version_expected_changes_request&) = default;
};

struct get_many_app_version_expected_changes_response {
    ores::utility::domain::result result;
    std::vector<app_version_expected_change_lookup> entries;

    friend bool operator==(const get_many_app_version_expected_changes_response&,
                           const get_many_app_version_expected_changes_response&) = default;
};

struct put_app_version_expected_change_request {
    using response_type = struct put_app_version_expected_change_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_version_expected_changes.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_version_expected_change_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_app_version_expected_change_request&,
                           const put_app_version_expected_change_request&) = default;
};

struct put_app_version_expected_change_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_version_expected_change> app_version_expected_change;

    friend bool operator==(const put_app_version_expected_change_response&,
                           const put_app_version_expected_change_response&) = default;
};

struct put_many_app_version_expected_changes_request {
    using response_type = struct put_many_app_version_expected_changes_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_version_expected_change_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_app_version_expected_changes_request&,
                           const put_many_app_version_expected_changes_request&) = default;
};

struct put_many_app_version_expected_changes_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_version_expected_change> expected_changes;

    friend bool operator==(const put_many_app_version_expected_changes_response&,
                           const put_many_app_version_expected_changes_response&) = default;
};

struct delete_app_version_expected_change_request {
    using response_type = struct delete_app_version_expected_change_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_version_expected_change_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_app_version_expected_change_request&,
                           const delete_app_version_expected_change_request&) = default;
};

struct delete_app_version_expected_change_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_app_version_expected_change_response&,
                           const delete_app_version_expected_change_response&) = default;
};

struct delete_many_app_version_expected_changes_request {
    using response_type = struct delete_many_app_version_expected_changes_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_version_expected_change_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_app_version_expected_changes_request&,
                           const delete_many_app_version_expected_changes_request&) = default;
};

struct delete_many_app_version_expected_changes_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_app_version_expected_changes_response&,
                           const delete_many_app_version_expected_changes_response&) = default;
};

struct list_by_app_version_id_app_version_expected_changes_request {
    using response_type = struct list_by_app_version_id_app_version_expected_changes_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes.list_by_app_version_id";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid app_version_id;
    ores::utility::domain::scope scope = ores::utility::domain::scope::direct;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<app_version_expected_changes_filter> filter;

    friend bool
    operator==(const list_by_app_version_id_app_version_expected_changes_request&,
               const list_by_app_version_id_app_version_expected_changes_request&) = default;
};

struct list_by_app_version_id_app_version_expected_changes_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_version_expected_change> expected_changes;
    std::uint64_t total{};

    friend bool
    operator==(const list_by_app_version_id_app_version_expected_changes_response&,
               const list_by_app_version_id_app_version_expected_changes_response&) = default;
};

struct list_app_version_expected_change_versions_request {
    using response_type = struct list_app_version_expected_change_versions_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_version_expected_change_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<app_version_expected_change_versions_filter> filter;

    friend bool operator==(const list_app_version_expected_change_versions_request&,
                           const list_app_version_expected_change_versions_request&) = default;
};

struct list_app_version_expected_change_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_version_expected_change> versions;
    std::uint64_t total{};

    friend bool operator==(const list_app_version_expected_change_versions_response&,
                           const list_app_version_expected_change_versions_response&) = default;
};

struct get_app_version_expected_change_version_request {
    using response_type = struct get_app_version_expected_change_version_response;
    static constexpr std::string_view nats_subject =
        "compute.v1.app_version_expected_changes_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_version_expected_change_version_key key;

    friend bool operator==(const get_app_version_expected_change_version_request&,
                           const get_app_version_expected_change_version_request&) = default;
};

struct get_app_version_expected_change_version_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_version_expected_change> version;

    friend bool operator==(const get_app_version_expected_change_version_response&,
                           const get_app_version_expected_change_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace app_version_expected_change_event_subjects {
inline constexpr std::string_view created =
    "compute.v1.events.app_version_expected_changes.created";
inline constexpr std::string_view updated =
    "compute.v1.events.app_version_expected_changes.updated";
inline constexpr std::string_view deleted =
    "compute.v1.events.app_version_expected_changes.deleted";
}
/**
 * @brief The members of app_version_expected_change_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &app_version_expected_change_key::id},
    };
}

/**
 * @brief The members of app_version_expected_change_write, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &app_version_expected_change_write::id},
        utility::codec::field{"app_version_id", &app_version_expected_change_write::app_version_id},
        utility::codec::field{"family", &app_version_expected_change_write::family},
        utility::codec::field{"measure", &app_version_expected_change_write::measure},
        utility::codec::field{"trade_type", &app_version_expected_change_write::trade_type},
        utility::codec::field{"change_kind", &app_version_expected_change_write::change_kind},
        utility::codec::field{"tolerance", &app_version_expected_change_write::tolerance},
        utility::codec::field{"description", &app_version_expected_change_write::description},
    };
}

/**
 * @brief The members of app_version_expected_change_change, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &app_version_expected_change_change::write},
        utility::codec::field{"precondition", &app_version_expected_change_change::precondition},
    };
}

/**
 * @brief The members of app_version_expected_change_removal, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &app_version_expected_change_removal::key},
        utility::codec::field{"precondition", &app_version_expected_change_removal::precondition},
    };
}

/**
 * @brief The members of app_version_expected_change_lookup, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &app_version_expected_change_lookup::key},
        utility::codec::field{"app_version_expected_change",
                              &app_version_expected_change_lookup::app_version_expected_change},
    };
}

/**
 * @brief The members of app_version_expected_changes_filter, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_changes_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"app_version_id",
                              &app_version_expected_changes_filter::app_version_id},
        utility::codec::field{"id_one_of", &app_version_expected_changes_filter::id_one_of},
        utility::codec::field{"app_version_id_one_of",
                              &app_version_expected_changes_filter::app_version_id_one_of},
    };
}

/**
 * @brief The members of app_version_expected_change_event, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_version_expected_change_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &app_version_expected_change_event::event_id},
        utility::codec::field{"key", &app_version_expected_change_event::key},
        utility::codec::field{"action", &app_version_expected_change_event::action},
        utility::codec::field{"version", &app_version_expected_change_event::version},
        utility::codec::field{"occurred_at", &app_version_expected_change_event::occurred_at},
        utility::codec::field{"correlation_id", &app_version_expected_change_event::correlation_id},
    };
}

/**
 * @brief The members of app_version_expected_change_version_key, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<app_version_expected_change_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{
            "app_version_expected_change",
            &app_version_expected_change_version_key::app_version_expected_change},
        utility::codec::field{"version", &app_version_expected_change_version_key::version},
    };
}

/**
 * @brief The members of app_version_expected_change_versions_filter, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<app_version_expected_change_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &app_version_expected_change_versions_filter::version},
        utility::codec::field{"from_version",
                              &app_version_expected_change_versions_filter::from_version},
        utility::codec::field{"to_version",
                              &app_version_expected_change_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_app_version_expected_changes_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_app_version_expected_changes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_app_version_expected_changes_request::offset},
        utility::codec::field{"limit", &list_app_version_expected_changes_request::limit},
        utility::codec::field{"order", &list_app_version_expected_changes_request::order},
        utility::codec::field{"filter", &list_app_version_expected_changes_request::filter},
        utility::codec::field{"as_of", &list_app_version_expected_changes_request::as_of},
    };
}

/**
 * @brief The members of list_app_version_expected_changes_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_app_version_expected_changes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_app_version_expected_changes_response::result},
        utility::codec::field{"expected_changes",
                              &list_app_version_expected_changes_response::expected_changes},
        utility::codec::field{"total", &list_app_version_expected_changes_response::total},
    };
}

/**
 * @brief The members of get_app_version_expected_change_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_app_version_expected_change_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_app_version_expected_change_request::key},
    };
}

/**
 * @brief The members of get_app_version_expected_change_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_app_version_expected_change_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_app_version_expected_change_response::result},
        utility::codec::field{
            "app_version_expected_change",
            &get_app_version_expected_change_response::app_version_expected_change},
    };
}

/**
 * @brief The members of get_many_app_version_expected_changes_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_app_version_expected_changes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_app_version_expected_changes_request::keys},
    };
}

/**
 * @brief The members of get_many_app_version_expected_changes_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_app_version_expected_changes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_app_version_expected_changes_response::result},
        utility::codec::field{"entries", &get_many_app_version_expected_changes_response::entries},
    };
}

/**
 * @brief The members of put_app_version_expected_change_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_app_version_expected_change_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_app_version_expected_change_request::change},
        utility::codec::field{"intent", &put_app_version_expected_change_request::intent},
    };
}

/**
 * @brief The members of put_app_version_expected_change_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_app_version_expected_change_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_app_version_expected_change_response::result},
        utility::codec::field{
            "app_version_expected_change",
            &put_app_version_expected_change_response::app_version_expected_change},
    };
}

/**
 * @brief The members of put_many_app_version_expected_changes_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_app_version_expected_changes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_app_version_expected_changes_request::changes},
        utility::codec::field{"intent", &put_many_app_version_expected_changes_request::intent},
    };
}

/**
 * @brief The members of put_many_app_version_expected_changes_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_app_version_expected_changes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_app_version_expected_changes_response::result},
        utility::codec::field{"expected_changes",
                              &put_many_app_version_expected_changes_response::expected_changes},
    };
}

/**
 * @brief The members of delete_app_version_expected_change_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_app_version_expected_change_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_app_version_expected_change_request::removal},
        utility::codec::field{"intent", &delete_app_version_expected_change_request::intent},
    };
}

/**
 * @brief The members of delete_app_version_expected_change_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_app_version_expected_change_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_app_version_expected_change_response::result},
    };
}

/**
 * @brief The members of delete_many_app_version_expected_changes_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_app_version_expected_changes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals",
                              &delete_many_app_version_expected_changes_request::removals},
        utility::codec::field{"intent", &delete_many_app_version_expected_changes_request::intent},
    };
}

/**
 * @brief The members of delete_many_app_version_expected_changes_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_app_version_expected_changes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_app_version_expected_changes_response::result},
    };
}

/**
 * @brief The members of list_by_app_version_id_app_version_expected_changes_request, named as the
 * wire names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_app_version_id_app_version_expected_changes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{
            "app_version_id",
            &list_by_app_version_id_app_version_expected_changes_request::app_version_id},
        utility::codec::field{"scope",
                              &list_by_app_version_id_app_version_expected_changes_request::scope},
        utility::codec::field{"offset",
                              &list_by_app_version_id_app_version_expected_changes_request::offset},
        utility::codec::field{"limit",
                              &list_by_app_version_id_app_version_expected_changes_request::limit},
        utility::codec::field{"order",
                              &list_by_app_version_id_app_version_expected_changes_request::order},
        utility::codec::field{"filter",
                              &list_by_app_version_id_app_version_expected_changes_request::filter},
    };
}

/**
 * @brief The members of list_by_app_version_id_app_version_expected_changes_response, named as the
 * wire names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_by_app_version_id_app_version_expected_changes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{
            "result", &list_by_app_version_id_app_version_expected_changes_response::result},
        utility::codec::field{
            "expected_changes",
            &list_by_app_version_id_app_version_expected_changes_response::expected_changes},
        utility::codec::field{"total",
                              &list_by_app_version_id_app_version_expected_changes_response::total},
    };
}

/**
 * @brief The members of list_app_version_expected_change_versions_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_app_version_expected_change_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_app_version_expected_change_versions_request::key},
        utility::codec::field{"offset", &list_app_version_expected_change_versions_request::offset},
        utility::codec::field{"limit", &list_app_version_expected_change_versions_request::limit},
        utility::codec::field{"order", &list_app_version_expected_change_versions_request::order},
        utility::codec::field{"filter", &list_app_version_expected_change_versions_request::filter},
    };
}

/**
 * @brief The members of list_app_version_expected_change_versions_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_app_version_expected_change_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result",
                              &list_app_version_expected_change_versions_response::result},
        utility::codec::field{"versions",
                              &list_app_version_expected_change_versions_response::versions},
        utility::codec::field{"total", &list_app_version_expected_change_versions_response::total},
    };
}

/**
 * @brief The members of get_app_version_expected_change_version_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_app_version_expected_change_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_app_version_expected_change_version_request::key},
    };
}

/**
 * @brief The members of get_app_version_expected_change_version_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_app_version_expected_change_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_app_version_expected_change_version_response::result},
        utility::codec::field{"version",
                              &get_app_version_expected_change_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_key& v);
    static ores::compute::messaging::app_version_expected_change_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_key& v);
    static ores::compute::messaging::app_version_expected_change_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_write> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_write& v);
    static ores::compute::messaging::app_version_expected_change_write
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_write& v);
    static ores::compute::messaging::app_version_expected_change_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_change> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_change& v);
    static ores::compute::messaging::app_version_expected_change_change
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_change& v);
    static ores::compute::messaging::app_version_expected_change_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_removal> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_removal& v);
    static ores::compute::messaging::app_version_expected_change_removal
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_removal& v);
    static ores::compute::messaging::app_version_expected_change_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_lookup> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_lookup& v);
    static ores::compute::messaging::app_version_expected_change_lookup
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_lookup& v);
    static ores::compute::messaging::app_version_expected_change_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_changes_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_changes_filter& v);
    static ores::compute::messaging::app_version_expected_changes_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_changes_filter& v);
    static ores::compute::messaging::app_version_expected_changes_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_event> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_event& v);
    static ores::compute::messaging::app_version_expected_change_event
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_event& v);
    static ores::compute::messaging::app_version_expected_change_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_version_key& v);
    static ores::compute::messaging::app_version_expected_change_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_version_key& v);
    static ores::compute::messaging::app_version_expected_change_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::app_version_expected_change_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::app_version_expected_change_versions_filter& v);
    static ores::compute::messaging::app_version_expected_change_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_version_expected_change_versions_filter& v);
    static ores::compute::messaging::app_version_expected_change_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_version_expected_changes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_app_version_expected_changes_request& v);
    static ores::compute::messaging::list_app_version_expected_changes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_app_version_expected_changes_request& v);
    static ores::compute::messaging::list_app_version_expected_changes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_version_expected_changes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_app_version_expected_changes_response& v);
    static ores::compute::messaging::list_app_version_expected_changes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_app_version_expected_changes_response& v);
    static ores::compute::messaging::list_app_version_expected_changes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_version_expected_change_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_version_expected_change_request& v);
    static ores::compute::messaging::get_app_version_expected_change_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_app_version_expected_change_request& v);
    static ores::compute::messaging::get_app_version_expected_change_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_version_expected_change_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_version_expected_change_response& v);
    static ores::compute::messaging::get_app_version_expected_change_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_app_version_expected_change_response& v);
    static ores::compute::messaging::get_app_version_expected_change_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_many_app_version_expected_changes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::get_many_app_version_expected_changes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::get_many_app_version_expected_changes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_many_app_version_expected_changes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::get_many_app_version_expected_changes_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::get_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::get_many_app_version_expected_changes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_app_version_expected_change_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::put_app_version_expected_change_request& v);
    static ores::compute::messaging::put_app_version_expected_change_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::put_app_version_expected_change_request& v);
    static ores::compute::messaging::put_app_version_expected_change_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_app_version_expected_change_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::put_app_version_expected_change_response& v);
    static ores::compute::messaging::put_app_version_expected_change_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::put_app_version_expected_change_response& v);
    static ores::compute::messaging::put_app_version_expected_change_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_many_app_version_expected_changes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::put_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::put_many_app_version_expected_changes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::put_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::put_many_app_version_expected_changes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_many_app_version_expected_changes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::put_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::put_many_app_version_expected_changes_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::put_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::put_many_app_version_expected_changes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_app_version_expected_change_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::delete_app_version_expected_change_request& v);
    static ores::compute::messaging::delete_app_version_expected_change_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::delete_app_version_expected_change_request& v);
    static ores::compute::messaging::delete_app_version_expected_change_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_app_version_expected_change_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::delete_app_version_expected_change_response& v);
    static ores::compute::messaging::delete_app_version_expected_change_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::delete_app_version_expected_change_response& v);
    static ores::compute::messaging::delete_app_version_expected_change_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_many_app_version_expected_changes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::delete_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::delete_many_app_version_expected_changes_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::delete_many_app_version_expected_changes_request& v);
    static ores::compute::messaging::delete_many_app_version_expected_changes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_many_app_version_expected_changes_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::compute::messaging::delete_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::delete_many_app_version_expected_changes_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::delete_many_app_version_expected_changes_response& v);
    static ores::compute::messaging::delete_many_app_version_expected_changes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<
    ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request&
            v);
    static ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request&
            v);
    static ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<
    ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::
                   list_by_app_version_id_app_version_expected_changes_response& v);
    static ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::
                      list_by_app_version_id_app_version_expected_changes_response& v);
    static ores::compute::messaging::list_by_app_version_id_app_version_expected_changes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_version_expected_change_versions_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::compute::messaging::list_app_version_expected_change_versions_request& v);
    static ores::compute::messaging::list_app_version_expected_change_versions_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::list_app_version_expected_change_versions_request& v);
    static ores::compute::messaging::list_app_version_expected_change_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_version_expected_change_versions_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::compute::messaging::list_app_version_expected_change_versions_response& v);
    static ores::compute::messaging::list_app_version_expected_change_versions_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::list_app_version_expected_change_versions_response& v);
    static ores::compute::messaging::list_app_version_expected_change_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_version_expected_change_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_version_expected_change_version_request& v);
    static ores::compute::messaging::get_app_version_expected_change_version_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::get_app_version_expected_change_version_request& v);
    static ores::compute::messaging::get_app_version_expected_change_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_version_expected_change_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_version_expected_change_version_response& v);
    static ores::compute::messaging::get_app_version_expected_change_version_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::compute::messaging::get_app_version_expected_change_version_response& v);
    static ores::compute::messaging::get_app_version_expected_change_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
