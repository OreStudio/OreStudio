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
#ifndef ORES_REFDATA_API_MESSAGING_DERIVATION_METHOD_NOTE_PROTOCOL_HPP
#define ORES_REFDATA_API_MESSAGING_DERIVATION_METHOD_NOTE_PROTOCOL_HPP

#include "ores.refdata.api/domain/derivation_method_note_codec.hpp"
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

struct derivation_method_note_key {
    std::string derivation_kind;
    int method_version{};

    friend bool operator==(const derivation_method_note_key&,
                           const derivation_method_note_key&) = default;
};

struct derivation_method_note_write {
    std::string derivation_kind;
    int method_version{};
    std::string name;
    std::string assumptions;
    std::string fits;
    std::string does_not_fit;
    std::string initialisation;
    std::string knowledge_page;

    friend bool operator==(const derivation_method_note_write&,
                           const derivation_method_note_write&) = default;
};

struct derivation_method_note_change {
    derivation_method_note_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const derivation_method_note_change&,
                           const derivation_method_note_change&) = default;
};

struct derivation_method_note_removal {
    derivation_method_note_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const derivation_method_note_removal&,
                           const derivation_method_note_removal&) = default;
};

struct derivation_method_note_lookup {
    derivation_method_note_key key;
    std::optional<ores::refdata::domain::derivation_method_note> derivation_method_note;

    friend bool operator==(const derivation_method_note_lookup&,
                           const derivation_method_note_lookup&) = default;
};

struct derivation_method_note_event {
    boost::uuids::uuid event_id;
    derivation_method_note_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const derivation_method_note_event&,
                           const derivation_method_note_event&) = default;
};

struct derivation_method_note_version_key {
    derivation_method_note_key derivation_method_note;
    std::uint32_t version{};

    friend bool operator==(const derivation_method_note_version_key&,
                           const derivation_method_note_version_key&) = default;
};

struct derivation_method_note_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const derivation_method_note_versions_filter&,
                           const derivation_method_note_versions_filter&) = default;
};

struct list_derivation_method_notes_request {
    using response_type = struct list_derivation_method_notes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.list";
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
    std::optional<std::string> as_of;

    friend bool operator==(const list_derivation_method_notes_request&,
                           const list_derivation_method_notes_request&) = default;
};

struct list_derivation_method_notes_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::derivation_method_note> notes;
    std::uint64_t total{};

    friend bool operator==(const list_derivation_method_notes_response&,
                           const list_derivation_method_notes_response&) = default;
};

struct get_derivation_method_note_request {
    using response_type = struct get_derivation_method_note_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    derivation_method_note_key key;

    friend bool operator==(const get_derivation_method_note_request&,
                           const get_derivation_method_note_request&) = default;
};

struct get_derivation_method_note_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::derivation_method_note> derivation_method_note;

    friend bool operator==(const get_derivation_method_note_response&,
                           const get_derivation_method_note_response&) = default;
};

struct get_many_derivation_method_notes_request {
    using response_type = struct get_many_derivation_method_notes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<derivation_method_note_key> keys;

    friend bool operator==(const get_many_derivation_method_notes_request&,
                           const get_many_derivation_method_notes_request&) = default;
};

struct get_many_derivation_method_notes_response {
    ores::utility::domain::result result;
    std::vector<derivation_method_note_lookup> entries;

    friend bool operator==(const get_many_derivation_method_notes_response&,
                           const get_many_derivation_method_notes_response&) = default;
};

struct put_derivation_method_note_request {
    using response_type = struct put_derivation_method_note_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    derivation_method_note_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_derivation_method_note_request&,
                           const put_derivation_method_note_request&) = default;
};

struct put_derivation_method_note_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::derivation_method_note> derivation_method_note;

    friend bool operator==(const put_derivation_method_note_response&,
                           const put_derivation_method_note_response&) = default;
};

struct put_many_derivation_method_notes_request {
    using response_type = struct put_many_derivation_method_notes_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<derivation_method_note_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_derivation_method_notes_request&,
                           const put_many_derivation_method_notes_request&) = default;
};

struct put_many_derivation_method_notes_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::derivation_method_note> notes;

    friend bool operator==(const put_many_derivation_method_notes_response&,
                           const put_many_derivation_method_notes_response&) = default;
};

struct delete_derivation_method_note_request {
    using response_type = struct delete_derivation_method_note_response;
    static constexpr std::string_view nats_subject = "refdata.v1.derivation_method_notes.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    derivation_method_note_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_derivation_method_note_request&,
                           const delete_derivation_method_note_request&) = default;
};

struct delete_derivation_method_note_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_derivation_method_note_response&,
                           const delete_derivation_method_note_response&) = default;
};

struct delete_many_derivation_method_notes_request {
    using response_type = struct delete_many_derivation_method_notes_response;
    static constexpr std::string_view nats_subject =
        "refdata.v1.derivation_method_notes.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<derivation_method_note_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_derivation_method_notes_request&,
                           const delete_many_derivation_method_notes_request&) = default;
};

struct delete_many_derivation_method_notes_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_derivation_method_notes_response&,
                           const delete_many_derivation_method_notes_response&) = default;
};

struct list_derivation_method_note_versions_request {
    using response_type = struct list_derivation_method_note_versions_response;
    static constexpr std::string_view nats_subject =
        "refdata.v1.derivation_method_notes_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    derivation_method_note_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<derivation_method_note_versions_filter> filter;

    friend bool operator==(const list_derivation_method_note_versions_request&,
                           const list_derivation_method_note_versions_request&) = default;
};

struct list_derivation_method_note_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::refdata::domain::derivation_method_note> versions;
    std::uint64_t total{};

    friend bool operator==(const list_derivation_method_note_versions_response&,
                           const list_derivation_method_note_versions_response&) = default;
};

struct get_derivation_method_note_version_request {
    using response_type = struct get_derivation_method_note_version_response;
    static constexpr std::string_view nats_subject =
        "refdata.v1.derivation_method_notes_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    derivation_method_note_version_key key;

    friend bool operator==(const get_derivation_method_note_version_request&,
                           const get_derivation_method_note_version_request&) = default;
};

struct get_derivation_method_note_version_response {
    ores::utility::domain::result result;
    std::optional<ores::refdata::domain::derivation_method_note> version;

    friend bool operator==(const get_derivation_method_note_version_response&,
                           const get_derivation_method_note_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace derivation_method_note_event_subjects {
inline constexpr std::string_view created = "refdata.v1.events.derivation_method_notes.created";
inline constexpr std::string_view updated = "refdata.v1.events.derivation_method_notes.updated";
inline constexpr std::string_view deleted = "refdata.v1.events.derivation_method_notes.deleted";
}
/**
 * @brief The members of derivation_method_note_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"derivation_kind", &derivation_method_note_key::derivation_kind},
        utility::codec::field{"method_version", &derivation_method_note_key::method_version},
    };
}

/**
 * @brief The members of derivation_method_note_write, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"derivation_kind", &derivation_method_note_write::derivation_kind},
        utility::codec::field{"method_version", &derivation_method_note_write::method_version},
        utility::codec::field{"name", &derivation_method_note_write::name},
        utility::codec::field{"assumptions", &derivation_method_note_write::assumptions},
        utility::codec::field{"fits", &derivation_method_note_write::fits},
        utility::codec::field{"does_not_fit", &derivation_method_note_write::does_not_fit},
        utility::codec::field{"initialisation", &derivation_method_note_write::initialisation},
        utility::codec::field{"knowledge_page", &derivation_method_note_write::knowledge_page},
    };
}

/**
 * @brief The members of derivation_method_note_change, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &derivation_method_note_change::write},
        utility::codec::field{"precondition", &derivation_method_note_change::precondition},
    };
}

/**
 * @brief The members of derivation_method_note_removal, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &derivation_method_note_removal::key},
        utility::codec::field{"precondition", &derivation_method_note_removal::precondition},
    };
}

/**
 * @brief The members of derivation_method_note_lookup, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &derivation_method_note_lookup::key},
        utility::codec::field{"derivation_method_note",
                              &derivation_method_note_lookup::derivation_method_note},
    };
}

/**
 * @brief The members of derivation_method_note_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &derivation_method_note_event::event_id},
        utility::codec::field{"key", &derivation_method_note_event::key},
        utility::codec::field{"action", &derivation_method_note_event::action},
        utility::codec::field{"version", &derivation_method_note_event::version},
        utility::codec::field{"occurred_at", &derivation_method_note_event::occurred_at},
        utility::codec::field{"correlation_id", &derivation_method_note_event::correlation_id},
    };
}

/**
 * @brief The members of derivation_method_note_version_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derivation_method_note_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"derivation_method_note",
                              &derivation_method_note_version_key::derivation_method_note},
        utility::codec::field{"version", &derivation_method_note_version_key::version},
    };
}

/**
 * @brief The members of derivation_method_note_versions_filter, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<derivation_method_note_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &derivation_method_note_versions_filter::version},
        utility::codec::field{"from_version",
                              &derivation_method_note_versions_filter::from_version},
        utility::codec::field{"to_version", &derivation_method_note_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_derivation_method_notes_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_derivation_method_notes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_derivation_method_notes_request::offset},
        utility::codec::field{"limit", &list_derivation_method_notes_request::limit},
        utility::codec::field{"order", &list_derivation_method_notes_request::order},
        utility::codec::field{"as_of", &list_derivation_method_notes_request::as_of},
    };
}

/**
 * @brief The members of list_derivation_method_notes_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_derivation_method_notes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_derivation_method_notes_response::result},
        utility::codec::field{"notes", &list_derivation_method_notes_response::notes},
        utility::codec::field{"total", &list_derivation_method_notes_response::total},
    };
}

/**
 * @brief The members of get_derivation_method_note_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_derivation_method_note_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_derivation_method_note_request::key},
    };
}

/**
 * @brief The members of get_derivation_method_note_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_derivation_method_note_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_derivation_method_note_response::result},
        utility::codec::field{"derivation_method_note",
                              &get_derivation_method_note_response::derivation_method_note},
    };
}

/**
 * @brief The members of get_many_derivation_method_notes_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_derivation_method_notes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_derivation_method_notes_request::keys},
    };
}

/**
 * @brief The members of get_many_derivation_method_notes_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_derivation_method_notes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_derivation_method_notes_response::result},
        utility::codec::field{"entries", &get_many_derivation_method_notes_response::entries},
    };
}

/**
 * @brief The members of put_derivation_method_note_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_derivation_method_note_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_derivation_method_note_request::change},
        utility::codec::field{"intent", &put_derivation_method_note_request::intent},
    };
}

/**
 * @brief The members of put_derivation_method_note_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_derivation_method_note_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_derivation_method_note_response::result},
        utility::codec::field{"derivation_method_note",
                              &put_derivation_method_note_response::derivation_method_note},
    };
}

/**
 * @brief The members of put_many_derivation_method_notes_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_derivation_method_notes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_derivation_method_notes_request::changes},
        utility::codec::field{"intent", &put_many_derivation_method_notes_request::intent},
    };
}

/**
 * @brief The members of put_many_derivation_method_notes_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_derivation_method_notes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_derivation_method_notes_response::result},
        utility::codec::field{"notes", &put_many_derivation_method_notes_response::notes},
    };
}

/**
 * @brief The members of delete_derivation_method_note_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_derivation_method_note_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_derivation_method_note_request::removal},
        utility::codec::field{"intent", &delete_derivation_method_note_request::intent},
    };
}

/**
 * @brief The members of delete_derivation_method_note_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_derivation_method_note_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_derivation_method_note_response::result},
    };
}

/**
 * @brief The members of delete_many_derivation_method_notes_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_derivation_method_notes_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals", &delete_many_derivation_method_notes_request::removals},
        utility::codec::field{"intent", &delete_many_derivation_method_notes_request::intent},
    };
}

/**
 * @brief The members of delete_many_derivation_method_notes_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_derivation_method_notes_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_derivation_method_notes_response::result},
    };
}

/**
 * @brief The members of list_derivation_method_note_versions_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_derivation_method_note_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_derivation_method_note_versions_request::key},
        utility::codec::field{"offset", &list_derivation_method_note_versions_request::offset},
        utility::codec::field{"limit", &list_derivation_method_note_versions_request::limit},
        utility::codec::field{"order", &list_derivation_method_note_versions_request::order},
        utility::codec::field{"filter", &list_derivation_method_note_versions_request::filter},
    };
}

/**
 * @brief The members of list_derivation_method_note_versions_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_derivation_method_note_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_derivation_method_note_versions_response::result},
        utility::codec::field{"versions", &list_derivation_method_note_versions_response::versions},
        utility::codec::field{"total", &list_derivation_method_note_versions_response::total},
    };
}

/**
 * @brief The members of get_derivation_method_note_version_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_derivation_method_note_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_derivation_method_note_version_request::key},
    };
}

/**
 * @brief The members of get_derivation_method_note_version_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_derivation_method_note_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_derivation_method_note_version_response::result},
        utility::codec::field{"version", &get_derivation_method_note_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::derivation_method_note_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::derivation_method_note_key& v);
    static ores::refdata::messaging::derivation_method_note_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::derivation_method_note_key& v);
    static ores::refdata::messaging::derivation_method_note_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::derivation_method_note_write> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::derivation_method_note_write& v);
    static ores::refdata::messaging::derivation_method_note_write read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_write& v);
    static ores::refdata::messaging::derivation_method_note_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::derivation_method_note_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::derivation_method_note_change& v);
    static ores::refdata::messaging::derivation_method_note_change read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_change& v);
    static ores::refdata::messaging::derivation_method_note_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::derivation_method_note_removal> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::derivation_method_note_removal& v);
    static ores::refdata::messaging::derivation_method_note_removal
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_removal& v);
    static ores::refdata::messaging::derivation_method_note_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::derivation_method_note_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::derivation_method_note_lookup& v);
    static ores::refdata::messaging::derivation_method_note_lookup read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_lookup& v);
    static ores::refdata::messaging::derivation_method_note_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::derivation_method_note_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::derivation_method_note_event& v);
    static ores::refdata::messaging::derivation_method_note_event read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_event& v);
    static ores::refdata::messaging::derivation_method_note_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::derivation_method_note_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::derivation_method_note_version_key& v);
    static ores::refdata::messaging::derivation_method_note_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_version_key& v);
    static ores::refdata::messaging::derivation_method_note_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::derivation_method_note_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::derivation_method_note_versions_filter& v);
    static ores::refdata::messaging::derivation_method_note_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::derivation_method_note_versions_filter& v);
    static ores::refdata::messaging::derivation_method_note_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_derivation_method_notes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_derivation_method_notes_request& v);
    static ores::refdata::messaging::list_derivation_method_notes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_derivation_method_notes_request& v);
    static ores::refdata::messaging::list_derivation_method_notes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_derivation_method_notes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_derivation_method_notes_response& v);
    static ores::refdata::messaging::list_derivation_method_notes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_derivation_method_notes_response& v);
    static ores::refdata::messaging::list_derivation_method_notes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_derivation_method_note_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_derivation_method_note_request& v);
    static ores::refdata::messaging::get_derivation_method_note_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_derivation_method_note_request& v);
    static ores::refdata::messaging::get_derivation_method_note_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_derivation_method_note_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_derivation_method_note_response& v);
    static ores::refdata::messaging::get_derivation_method_note_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_derivation_method_note_response& v);
    static ores::refdata::messaging::get_derivation_method_note_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_many_derivation_method_notes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::get_many_derivation_method_notes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::get_many_derivation_method_notes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_many_derivation_method_notes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::get_many_derivation_method_notes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::get_many_derivation_method_notes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_derivation_method_note_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_derivation_method_note_request& v);
    static ores::refdata::messaging::put_derivation_method_note_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_derivation_method_note_request& v);
    static ores::refdata::messaging::put_derivation_method_note_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_derivation_method_note_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_derivation_method_note_response& v);
    static ores::refdata::messaging::put_derivation_method_note_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_derivation_method_note_response& v);
    static ores::refdata::messaging::put_derivation_method_note_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_many_derivation_method_notes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::put_many_derivation_method_notes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::put_many_derivation_method_notes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::put_many_derivation_method_notes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::put_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::put_many_derivation_method_notes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::put_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::put_many_derivation_method_notes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_derivation_method_note_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_derivation_method_note_request& v);
    static ores::refdata::messaging::delete_derivation_method_note_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_derivation_method_note_request& v);
    static ores::refdata::messaging::delete_derivation_method_note_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_derivation_method_note_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_derivation_method_note_response& v);
    static ores::refdata::messaging::delete_derivation_method_note_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_derivation_method_note_response& v);
    static ores::refdata::messaging::delete_derivation_method_note_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_many_derivation_method_notes_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::delete_many_derivation_method_notes_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_many_derivation_method_notes_request& v);
    static ores::refdata::messaging::delete_many_derivation_method_notes_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::delete_many_derivation_method_notes_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::delete_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::delete_many_derivation_method_notes_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::delete_many_derivation_method_notes_response& v);
    static ores::refdata::messaging::delete_many_derivation_method_notes_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_derivation_method_note_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_derivation_method_note_versions_request& v);
    static ores::refdata::messaging::list_derivation_method_note_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_derivation_method_note_versions_request& v);
    static ores::refdata::messaging::list_derivation_method_note_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::list_derivation_method_note_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::list_derivation_method_note_versions_response& v);
    static ores::refdata::messaging::list_derivation_method_note_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::list_derivation_method_note_versions_response& v);
    static ores::refdata::messaging::list_derivation_method_note_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_derivation_method_note_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_derivation_method_note_version_request& v);
    static ores::refdata::messaging::get_derivation_method_note_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_derivation_method_note_version_request& v);
    static ores::refdata::messaging::get_derivation_method_note_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT
    wire_traits<ores::refdata::messaging::get_derivation_method_note_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::refdata::messaging::get_derivation_method_note_version_response& v);
    static ores::refdata::messaging::get_derivation_method_note_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::refdata::messaging::get_derivation_method_note_version_response& v);
    static ores::refdata::messaging::get_derivation_method_note_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
