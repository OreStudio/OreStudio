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
#ifndef ORES_COMPUTE_API_MESSAGING_APP_DEFAULT_PROTOCOL_HPP
#define ORES_COMPUTE_API_MESSAGING_APP_DEFAULT_PROTOCOL_HPP

#include "ores.compute.api/domain/app_default_codec.hpp"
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

struct app_default_key {
    boost::uuids::uuid app_id;

    friend bool operator==(const app_default_key&, const app_default_key&) = default;
};

struct app_default_write {
    boost::uuids::uuid id;
    boost::uuids::uuid app_id;
    boost::uuids::uuid app_version_id;

    friend bool operator==(const app_default_write&, const app_default_write&) = default;
};

struct app_default_change {
    app_default_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const app_default_change&, const app_default_change&) = default;
};

struct app_default_removal {
    app_default_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const app_default_removal&, const app_default_removal&) = default;
};

struct app_default_lookup {
    app_default_key key;
    std::optional<ores::compute::domain::app_default> app_default;

    friend bool operator==(const app_default_lookup&, const app_default_lookup&) = default;
};

struct app_defaults_filter {
    std::optional<boost::uuids::uuid> app_id;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> app_id_one_of;

    friend bool operator==(const app_defaults_filter&, const app_defaults_filter&) = default;
};

struct app_default_event {
    boost::uuids::uuid event_id;
    app_default_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const app_default_event&, const app_default_event&) = default;
};

struct app_default_version_key {
    app_default_key app_default;
    std::uint32_t version{};

    friend bool operator==(const app_default_version_key&,
                           const app_default_version_key&) = default;
};

struct app_default_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const app_default_versions_filter&,
                           const app_default_versions_filter&) = default;
};

struct list_app_defaults_request {
    using response_type = struct list_app_defaults_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.list";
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
    std::optional<app_defaults_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_app_defaults_request&,
                           const list_app_defaults_request&) = default;
};

struct list_app_defaults_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_default> app_defaults;
    std::uint64_t total{};

    friend bool operator==(const list_app_defaults_response&,
                           const list_app_defaults_response&) = default;
};

struct get_app_default_request {
    using response_type = struct get_app_default_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_default_key key;

    friend bool operator==(const get_app_default_request&,
                           const get_app_default_request&) = default;
};

struct get_app_default_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_default> app_default;

    friend bool operator==(const get_app_default_response&,
                           const get_app_default_response&) = default;
};

struct get_many_app_defaults_request {
    using response_type = struct get_many_app_defaults_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_default_key> keys;

    friend bool operator==(const get_many_app_defaults_request&,
                           const get_many_app_defaults_request&) = default;
};

struct get_many_app_defaults_response {
    ores::utility::domain::result result;
    std::vector<app_default_lookup> entries;

    friend bool operator==(const get_many_app_defaults_response&,
                           const get_many_app_defaults_response&) = default;
};

struct put_app_default_request {
    using response_type = struct put_app_default_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_default_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_app_default_request&,
                           const put_app_default_request&) = default;
};

struct put_app_default_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_default> app_default;

    friend bool operator==(const put_app_default_response&,
                           const put_app_default_response&) = default;
};

struct put_many_app_defaults_request {
    using response_type = struct put_many_app_defaults_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_default_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_app_defaults_request&,
                           const put_many_app_defaults_request&) = default;
};

struct put_many_app_defaults_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_default> app_defaults;

    friend bool operator==(const put_many_app_defaults_response&,
                           const put_many_app_defaults_response&) = default;
};

struct delete_app_default_request {
    using response_type = struct delete_app_default_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_default_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_app_default_request&,
                           const delete_app_default_request&) = default;
};

struct delete_app_default_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_app_default_response&,
                           const delete_app_default_response&) = default;
};

struct delete_many_app_defaults_request {
    using response_type = struct delete_many_app_defaults_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<app_default_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_app_defaults_request&,
                           const delete_many_app_defaults_request&) = default;
};

struct delete_many_app_defaults_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_app_defaults_response&,
                           const delete_many_app_defaults_response&) = default;
};

struct list_by_app_id_app_defaults_request {
    using response_type = struct list_by_app_id_app_defaults_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults.list_by_app_id";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    boost::uuids::uuid app_id;
    ores::utility::domain::scope scope = ores::utility::domain::scope::direct;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<app_defaults_filter> filter;

    friend bool operator==(const list_by_app_id_app_defaults_request&,
                           const list_by_app_id_app_defaults_request&) = default;
};

struct list_by_app_id_app_defaults_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_default> app_defaults;
    std::uint64_t total{};

    friend bool operator==(const list_by_app_id_app_defaults_response&,
                           const list_by_app_id_app_defaults_response&) = default;
};

struct list_app_default_versions_request {
    using response_type = struct list_app_default_versions_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_default_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<app_default_versions_filter> filter;

    friend bool operator==(const list_app_default_versions_request&,
                           const list_app_default_versions_request&) = default;
};

struct list_app_default_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::compute::domain::app_default> versions;
    std::uint64_t total{};

    friend bool operator==(const list_app_default_versions_response&,
                           const list_app_default_versions_response&) = default;
};

struct get_app_default_version_request {
    using response_type = struct get_app_default_version_response;
    static constexpr std::string_view nats_subject = "compute.v1.app_defaults_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    app_default_version_key key;

    friend bool operator==(const get_app_default_version_request&,
                           const get_app_default_version_request&) = default;
};

struct get_app_default_version_response {
    ores::utility::domain::result result;
    std::optional<ores::compute::domain::app_default> version;

    friend bool operator==(const get_app_default_version_response&,
                           const get_app_default_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace app_default_event_subjects {
inline constexpr std::string_view created = "compute.v1.events.app_defaults.created";
inline constexpr std::string_view updated = "compute.v1.events.app_defaults.updated";
inline constexpr std::string_view deleted = "compute.v1.events.app_defaults.deleted";
}
/**
 * @brief The members of app_default_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"app_id", &app_default_key::app_id},
    };
}

/**
 * @brief The members of app_default_write, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &app_default_write::id},
        utility::codec::field{"app_id", &app_default_write::app_id},
        utility::codec::field{"app_version_id", &app_default_write::app_version_id},
    };
}

/**
 * @brief The members of app_default_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &app_default_change::write},
        utility::codec::field{"precondition", &app_default_change::precondition},
    };
}

/**
 * @brief The members of app_default_removal, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &app_default_removal::key},
        utility::codec::field{"precondition", &app_default_removal::precondition},
    };
}

/**
 * @brief The members of app_default_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &app_default_lookup::key},
        utility::codec::field{"app_default", &app_default_lookup::app_default},
    };
}

/**
 * @brief The members of app_defaults_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_defaults_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"app_id", &app_defaults_filter::app_id},
        utility::codec::field{"id_one_of", &app_defaults_filter::id_one_of},
        utility::codec::field{"app_id_one_of", &app_defaults_filter::app_id_one_of},
    };
}

/**
 * @brief The members of app_default_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &app_default_event::event_id},
        utility::codec::field{"key", &app_default_event::key},
        utility::codec::field{"action", &app_default_event::action},
        utility::codec::field{"version", &app_default_event::version},
        utility::codec::field{"occurred_at", &app_default_event::occurred_at},
        utility::codec::field{"correlation_id", &app_default_event::correlation_id},
    };
}

/**
 * @brief The members of app_default_version_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"app_default", &app_default_version_key::app_default},
        utility::codec::field{"version", &app_default_version_key::version},
    };
}

/**
 * @brief The members of app_default_versions_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<app_default_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &app_default_versions_filter::version},
        utility::codec::field{"from_version", &app_default_versions_filter::from_version},
        utility::codec::field{"to_version", &app_default_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_app_defaults_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_app_defaults_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_app_defaults_request::offset},
        utility::codec::field{"limit", &list_app_defaults_request::limit},
        utility::codec::field{"order", &list_app_defaults_request::order},
        utility::codec::field{"filter", &list_app_defaults_request::filter},
        utility::codec::field{"as_of", &list_app_defaults_request::as_of},
    };
}

/**
 * @brief The members of list_app_defaults_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_app_defaults_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_app_defaults_response::result},
        utility::codec::field{"app_defaults", &list_app_defaults_response::app_defaults},
        utility::codec::field{"total", &list_app_defaults_response::total},
    };
}

/**
 * @brief The members of get_app_default_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_app_default_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_app_default_request::key},
    };
}

/**
 * @brief The members of get_app_default_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_app_default_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_app_default_response::result},
        utility::codec::field{"app_default", &get_app_default_response::app_default},
    };
}

/**
 * @brief The members of get_many_app_defaults_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_app_defaults_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_app_defaults_request::keys},
    };
}

/**
 * @brief The members of get_many_app_defaults_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_app_defaults_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_app_defaults_response::result},
        utility::codec::field{"entries", &get_many_app_defaults_response::entries},
    };
}

/**
 * @brief The members of put_app_default_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_app_default_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_app_default_request::change},
        utility::codec::field{"intent", &put_app_default_request::intent},
    };
}

/**
 * @brief The members of put_app_default_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_app_default_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_app_default_response::result},
        utility::codec::field{"app_default", &put_app_default_response::app_default},
    };
}

/**
 * @brief The members of put_many_app_defaults_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_app_defaults_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_app_defaults_request::changes},
        utility::codec::field{"intent", &put_many_app_defaults_request::intent},
    };
}

/**
 * @brief The members of put_many_app_defaults_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_app_defaults_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_app_defaults_response::result},
        utility::codec::field{"app_defaults", &put_many_app_defaults_response::app_defaults},
    };
}

/**
 * @brief The members of delete_app_default_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_app_default_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_app_default_request::removal},
        utility::codec::field{"intent", &delete_app_default_request::intent},
    };
}

/**
 * @brief The members of delete_app_default_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_app_default_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_app_default_response::result},
    };
}

/**
 * @brief The members of delete_many_app_defaults_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_many_app_defaults_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals", &delete_many_app_defaults_request::removals},
        utility::codec::field{"intent", &delete_many_app_defaults_request::intent},
    };
}

/**
 * @brief The members of delete_many_app_defaults_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_many_app_defaults_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_app_defaults_response::result},
    };
}

/**
 * @brief The members of list_by_app_id_app_defaults_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_by_app_id_app_defaults_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"app_id", &list_by_app_id_app_defaults_request::app_id},
        utility::codec::field{"scope", &list_by_app_id_app_defaults_request::scope},
        utility::codec::field{"offset", &list_by_app_id_app_defaults_request::offset},
        utility::codec::field{"limit", &list_by_app_id_app_defaults_request::limit},
        utility::codec::field{"order", &list_by_app_id_app_defaults_request::order},
        utility::codec::field{"filter", &list_by_app_id_app_defaults_request::filter},
    };
}

/**
 * @brief The members of list_by_app_id_app_defaults_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_by_app_id_app_defaults_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_by_app_id_app_defaults_response::result},
        utility::codec::field{"app_defaults", &list_by_app_id_app_defaults_response::app_defaults},
        utility::codec::field{"total", &list_by_app_id_app_defaults_response::total},
    };
}

/**
 * @brief The members of list_app_default_versions_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_app_default_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_app_default_versions_request::key},
        utility::codec::field{"offset", &list_app_default_versions_request::offset},
        utility::codec::field{"limit", &list_app_default_versions_request::limit},
        utility::codec::field{"order", &list_app_default_versions_request::order},
        utility::codec::field{"filter", &list_app_default_versions_request::filter},
    };
}

/**
 * @brief The members of list_app_default_versions_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_app_default_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_app_default_versions_response::result},
        utility::codec::field{"versions", &list_app_default_versions_response::versions},
        utility::codec::field{"total", &list_app_default_versions_response::total},
    };
}

/**
 * @brief The members of get_app_default_version_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_app_default_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_app_default_version_request::key},
    };
}

/**
 * @brief The members of get_app_default_version_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_app_default_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_app_default_version_response::result},
        utility::codec::field{"version", &get_app_default_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_key& v);
    static ores::compute::messaging::app_default_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_key& v);
    static ores::compute::messaging::app_default_key read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_write> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_write& v);
    static ores::compute::messaging::app_default_write read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_write& v);
    static ores::compute::messaging::app_default_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_change& v);
    static ores::compute::messaging::app_default_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_change& v);
    static ores::compute::messaging::app_default_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_removal> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_removal& v);
    static ores::compute::messaging::app_default_removal read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_removal& v);
    static ores::compute::messaging::app_default_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_lookup& v);
    static ores::compute::messaging::app_default_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_lookup& v);
    static ores::compute::messaging::app_default_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_defaults_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_defaults_filter& v);
    static ores::compute::messaging::app_defaults_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_defaults_filter& v);
    static ores::compute::messaging::app_defaults_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_event& v);
    static ores::compute::messaging::app_default_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_event& v);
    static ores::compute::messaging::app_default_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_version_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_version_key& v);
    static ores::compute::messaging::app_default_version_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::app_default_version_key& v);
    static ores::compute::messaging::app_default_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::app_default_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::app_default_versions_filter& v);
    static ores::compute::messaging::app_default_versions_filter read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::app_default_versions_filter& v);
    static ores::compute::messaging::app_default_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::list_app_defaults_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::list_app_defaults_request& v);
    static ores::compute::messaging::list_app_defaults_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::list_app_defaults_request& v);
    static ores::compute::messaging::list_app_defaults_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::list_app_defaults_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::list_app_defaults_response& v);
    static ores::compute::messaging::list_app_defaults_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::list_app_defaults_response& v);
    static ores::compute::messaging::list_app_defaults_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::get_app_default_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::get_app_default_request& v);
    static ores::compute::messaging::get_app_default_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::get_app_default_request& v);
    static ores::compute::messaging::get_app_default_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::get_app_default_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::get_app_default_response& v);
    static ores::compute::messaging::get_app_default_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::get_app_default_response& v);
    static ores::compute::messaging::get_app_default_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_many_app_defaults_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::get_many_app_defaults_request& v);
    static ores::compute::messaging::get_many_app_defaults_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_many_app_defaults_request& v);
    static ores::compute::messaging::get_many_app_defaults_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_many_app_defaults_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_many_app_defaults_response& v);
    static ores::compute::messaging::get_many_app_defaults_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_many_app_defaults_response& v);
    static ores::compute::messaging::get_many_app_defaults_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::put_app_default_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::put_app_default_request& v);
    static ores::compute::messaging::put_app_default_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::put_app_default_request& v);
    static ores::compute::messaging::put_app_default_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::put_app_default_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::put_app_default_response& v);
    static ores::compute::messaging::put_app_default_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::put_app_default_response& v);
    static ores::compute::messaging::put_app_default_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_many_app_defaults_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::put_many_app_defaults_request& v);
    static ores::compute::messaging::put_many_app_defaults_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::put_many_app_defaults_request& v);
    static ores::compute::messaging::put_many_app_defaults_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::put_many_app_defaults_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::put_many_app_defaults_response& v);
    static ores::compute::messaging::put_many_app_defaults_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::put_many_app_defaults_response& v);
    static ores::compute::messaging::put_many_app_defaults_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::delete_app_default_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::delete_app_default_request& v);
    static ores::compute::messaging::delete_app_default_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::delete_app_default_request& v);
    static ores::compute::messaging::delete_app_default_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::delete_app_default_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::delete_app_default_response& v);
    static ores::compute::messaging::delete_app_default_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::delete_app_default_response& v);
    static ores::compute::messaging::delete_app_default_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_many_app_defaults_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::delete_many_app_defaults_request& v);
    static ores::compute::messaging::delete_many_app_defaults_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::delete_many_app_defaults_request& v);
    static ores::compute::messaging::delete_many_app_defaults_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::delete_many_app_defaults_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::delete_many_app_defaults_response& v);
    static ores::compute::messaging::delete_many_app_defaults_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::delete_many_app_defaults_response& v);
    static ores::compute::messaging::delete_many_app_defaults_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_by_app_id_app_defaults_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_by_app_id_app_defaults_request& v);
    static ores::compute::messaging::list_by_app_id_app_defaults_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_by_app_id_app_defaults_request& v);
    static ores::compute::messaging::list_by_app_id_app_defaults_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_by_app_id_app_defaults_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_by_app_id_app_defaults_response& v);
    static ores::compute::messaging::list_by_app_id_app_defaults_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_by_app_id_app_defaults_response& v);
    static ores::compute::messaging::list_by_app_id_app_defaults_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_default_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_app_default_versions_request& v);
    static ores::compute::messaging::list_app_default_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_app_default_versions_request& v);
    static ores::compute::messaging::list_app_default_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::list_app_default_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::list_app_default_versions_response& v);
    static ores::compute::messaging::list_app_default_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::list_app_default_versions_response& v);
    static ores::compute::messaging::list_app_default_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_default_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_default_version_request& v);
    static ores::compute::messaging::get_app_default_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_app_default_version_request& v);
    static ores::compute::messaging::get_app_default_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT
    wire_traits<ores::compute::messaging::get_app_default_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::compute::messaging::get_app_default_version_response& v);
    static ores::compute::messaging::get_app_default_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::get_app_default_version_response& v);
    static ores::compute::messaging::get_app_default_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
