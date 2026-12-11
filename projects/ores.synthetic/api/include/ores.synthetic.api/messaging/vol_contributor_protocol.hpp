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
#ifndef ORES_SYNTHETIC_API_MESSAGING_VOL_CONTRIBUTOR_PROTOCOL_HPP
#define ORES_SYNTHETIC_API_MESSAGING_VOL_CONTRIBUTOR_PROTOCOL_HPP

#include "ores.synthetic.api/domain/vol_contributor_codec.hpp"
#include "ores.synthetic.api/export.hpp"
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

namespace ores::synthetic::messaging {

struct vol_contributor_key {
    boost::uuids::uuid id;

    friend bool operator==(const vol_contributor_key&, const vol_contributor_key&) = default;
};

struct vol_contributor_write {
    boost::uuids::uuid id;
    std::string provider_code;
    std::string surface_kind;
    double noise{};
    double wing_widening{};
    double expiry_widening{};
    double quote_step{};
    double missing_probability{};
    double stale_probability{};
    double outlier_probability{};
    double outlier_size{};
    double bias{};

    friend bool operator==(const vol_contributor_write&, const vol_contributor_write&) = default;
};

struct vol_contributor_change {
    vol_contributor_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const vol_contributor_change&, const vol_contributor_change&) = default;
};

struct vol_contributor_removal {
    vol_contributor_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const vol_contributor_removal&,
                           const vol_contributor_removal&) = default;
};

struct vol_contributor_lookup {
    vol_contributor_key key;
    std::optional<ores::synthetic::domain::vol_contributor> vol_contributor;

    friend bool operator==(const vol_contributor_lookup&, const vol_contributor_lookup&) = default;
};

struct vol_contributors_filter {
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;

    friend bool operator==(const vol_contributors_filter&,
                           const vol_contributors_filter&) = default;
};

struct vol_contributor_event {
    boost::uuids::uuid event_id;
    vol_contributor_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const vol_contributor_event&, const vol_contributor_event&) = default;
};

struct vol_contributor_version_key {
    vol_contributor_key vol_contributor;
    std::uint32_t version{};

    friend bool operator==(const vol_contributor_version_key&,
                           const vol_contributor_version_key&) = default;
};

struct vol_contributor_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const vol_contributor_versions_filter&,
                           const vol_contributor_versions_filter&) = default;
};

struct list_vol_contributors_request {
    using response_type = struct list_vol_contributors_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.list";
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
    std::optional<vol_contributors_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_vol_contributors_request&,
                           const list_vol_contributors_request&) = default;
};

struct list_vol_contributors_response {
    ores::utility::domain::result result;
    std::vector<ores::synthetic::domain::vol_contributor> vol_contributors;
    std::uint64_t total{};

    friend bool operator==(const list_vol_contributors_response&,
                           const list_vol_contributors_response&) = default;
};

struct get_vol_contributor_request {
    using response_type = struct get_vol_contributor_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    vol_contributor_key key;

    friend bool operator==(const get_vol_contributor_request&,
                           const get_vol_contributor_request&) = default;
};

struct get_vol_contributor_response {
    ores::utility::domain::result result;
    std::optional<ores::synthetic::domain::vol_contributor> vol_contributor;

    friend bool operator==(const get_vol_contributor_response&,
                           const get_vol_contributor_response&) = default;
};

struct get_many_vol_contributors_request {
    using response_type = struct get_many_vol_contributors_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<vol_contributor_key> keys;

    friend bool operator==(const get_many_vol_contributors_request&,
                           const get_many_vol_contributors_request&) = default;
};

struct get_many_vol_contributors_response {
    ores::utility::domain::result result;
    std::vector<vol_contributor_lookup> entries;

    friend bool operator==(const get_many_vol_contributors_response&,
                           const get_many_vol_contributors_response&) = default;
};

struct put_vol_contributor_request {
    using response_type = struct put_vol_contributor_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    vol_contributor_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_vol_contributor_request&,
                           const put_vol_contributor_request&) = default;
};

struct put_vol_contributor_response {
    ores::utility::domain::result result;
    std::optional<ores::synthetic::domain::vol_contributor> vol_contributor;

    friend bool operator==(const put_vol_contributor_response&,
                           const put_vol_contributor_response&) = default;
};

struct put_many_vol_contributors_request {
    using response_type = struct put_many_vol_contributors_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<vol_contributor_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_vol_contributors_request&,
                           const put_many_vol_contributors_request&) = default;
};

struct put_many_vol_contributors_response {
    ores::utility::domain::result result;
    std::vector<ores::synthetic::domain::vol_contributor> vol_contributors;

    friend bool operator==(const put_many_vol_contributors_response&,
                           const put_many_vol_contributors_response&) = default;
};

struct delete_vol_contributor_request {
    using response_type = struct delete_vol_contributor_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    vol_contributor_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_vol_contributor_request&,
                           const delete_vol_contributor_request&) = default;
};

struct delete_vol_contributor_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_vol_contributor_response&,
                           const delete_vol_contributor_response&) = default;
};

struct delete_many_vol_contributors_request {
    using response_type = struct delete_many_vol_contributors_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<vol_contributor_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_vol_contributors_request&,
                           const delete_many_vol_contributors_request&) = default;
};

struct delete_many_vol_contributors_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_vol_contributors_response&,
                           const delete_many_vol_contributors_response&) = default;
};

struct list_vol_contributor_versions_request {
    using response_type = struct list_vol_contributor_versions_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    vol_contributor_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<vol_contributor_versions_filter> filter;

    friend bool operator==(const list_vol_contributor_versions_request&,
                           const list_vol_contributor_versions_request&) = default;
};

struct list_vol_contributor_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::synthetic::domain::vol_contributor> versions;
    std::uint64_t total{};

    friend bool operator==(const list_vol_contributor_versions_response&,
                           const list_vol_contributor_versions_response&) = default;
};

struct get_vol_contributor_version_request {
    using response_type = struct get_vol_contributor_version_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.vol_contributors_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    vol_contributor_version_key key;

    friend bool operator==(const get_vol_contributor_version_request&,
                           const get_vol_contributor_version_request&) = default;
};

struct get_vol_contributor_version_response {
    ores::utility::domain::result result;
    std::optional<ores::synthetic::domain::vol_contributor> version;

    friend bool operator==(const get_vol_contributor_version_response&,
                           const get_vol_contributor_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace vol_contributor_event_subjects {
inline constexpr std::string_view created = "synthetic.v1.events.vol_contributors.created";
inline constexpr std::string_view updated = "synthetic.v1.events.vol_contributors.updated";
inline constexpr std::string_view deleted = "synthetic.v1.events.vol_contributors.deleted";
}
/**
 * @brief The members of vol_contributor_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &vol_contributor_key::id},
    };
}

/**
 * @brief The members of vol_contributor_write, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &vol_contributor_write::id},
        utility::codec::field{"provider_code", &vol_contributor_write::provider_code},
        utility::codec::field{"surface_kind", &vol_contributor_write::surface_kind},
        utility::codec::field{"noise", &vol_contributor_write::noise},
        utility::codec::field{"wing_widening", &vol_contributor_write::wing_widening},
        utility::codec::field{"expiry_widening", &vol_contributor_write::expiry_widening},
        utility::codec::field{"quote_step", &vol_contributor_write::quote_step},
        utility::codec::field{"missing_probability", &vol_contributor_write::missing_probability},
        utility::codec::field{"stale_probability", &vol_contributor_write::stale_probability},
        utility::codec::field{"outlier_probability", &vol_contributor_write::outlier_probability},
        utility::codec::field{"outlier_size", &vol_contributor_write::outlier_size},
        utility::codec::field{"bias", &vol_contributor_write::bias},
    };
}

/**
 * @brief The members of vol_contributor_change, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &vol_contributor_change::write},
        utility::codec::field{"precondition", &vol_contributor_change::precondition},
    };
}

/**
 * @brief The members of vol_contributor_removal, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &vol_contributor_removal::key},
        utility::codec::field{"precondition", &vol_contributor_removal::precondition},
    };
}

/**
 * @brief The members of vol_contributor_lookup, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &vol_contributor_lookup::key},
        utility::codec::field{"vol_contributor", &vol_contributor_lookup::vol_contributor},
    };
}

/**
 * @brief The members of vol_contributors_filter, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributors_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id_one_of", &vol_contributors_filter::id_one_of},
    };
}

/**
 * @brief The members of vol_contributor_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &vol_contributor_event::event_id},
        utility::codec::field{"key", &vol_contributor_event::key},
        utility::codec::field{"action", &vol_contributor_event::action},
        utility::codec::field{"version", &vol_contributor_event::version},
        utility::codec::field{"occurred_at", &vol_contributor_event::occurred_at},
        utility::codec::field{"correlation_id", &vol_contributor_event::correlation_id},
    };
}

/**
 * @brief The members of vol_contributor_version_key, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"vol_contributor", &vol_contributor_version_key::vol_contributor},
        utility::codec::field{"version", &vol_contributor_version_key::version},
    };
}

/**
 * @brief The members of vol_contributor_versions_filter, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &vol_contributor_versions_filter::version},
        utility::codec::field{"from_version", &vol_contributor_versions_filter::from_version},
        utility::codec::field{"to_version", &vol_contributor_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_vol_contributors_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_vol_contributors_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_vol_contributors_request::offset},
        utility::codec::field{"limit", &list_vol_contributors_request::limit},
        utility::codec::field{"order", &list_vol_contributors_request::order},
        utility::codec::field{"filter", &list_vol_contributors_request::filter},
        utility::codec::field{"as_of", &list_vol_contributors_request::as_of},
    };
}

/**
 * @brief The members of list_vol_contributors_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_vol_contributors_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_vol_contributors_response::result},
        utility::codec::field{"vol_contributors",
                              &list_vol_contributors_response::vol_contributors},
        utility::codec::field{"total", &list_vol_contributors_response::total},
    };
}

/**
 * @brief The members of get_vol_contributor_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_vol_contributor_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_vol_contributor_request::key},
    };
}

/**
 * @brief The members of get_vol_contributor_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_vol_contributor_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_vol_contributor_response::result},
        utility::codec::field{"vol_contributor", &get_vol_contributor_response::vol_contributor},
    };
}

/**
 * @brief The members of get_many_vol_contributors_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_vol_contributors_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_vol_contributors_request::keys},
    };
}

/**
 * @brief The members of get_many_vol_contributors_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_many_vol_contributors_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_vol_contributors_response::result},
        utility::codec::field{"entries", &get_many_vol_contributors_response::entries},
    };
}

/**
 * @brief The members of put_vol_contributor_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_vol_contributor_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_vol_contributor_request::change},
        utility::codec::field{"intent", &put_vol_contributor_request::intent},
    };
}

/**
 * @brief The members of put_vol_contributor_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_vol_contributor_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_vol_contributor_response::result},
        utility::codec::field{"vol_contributor", &put_vol_contributor_response::vol_contributor},
    };
}

/**
 * @brief The members of put_many_vol_contributors_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_vol_contributors_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes", &put_many_vol_contributors_request::changes},
        utility::codec::field{"intent", &put_many_vol_contributors_request::intent},
    };
}

/**
 * @brief The members of put_many_vol_contributors_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_many_vol_contributors_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_vol_contributors_response::result},
        utility::codec::field{"vol_contributors",
                              &put_many_vol_contributors_response::vol_contributors},
    };
}

/**
 * @brief The members of delete_vol_contributor_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_vol_contributor_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_vol_contributor_request::removal},
        utility::codec::field{"intent", &delete_vol_contributor_request::intent},
    };
}

/**
 * @brief The members of delete_vol_contributor_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_vol_contributor_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_vol_contributor_response::result},
    };
}

/**
 * @brief The members of delete_many_vol_contributors_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<delete_many_vol_contributors_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals", &delete_many_vol_contributors_request::removals},
        utility::codec::field{"intent", &delete_many_vol_contributors_request::intent},
    };
}

/**
 * @brief The members of delete_many_vol_contributors_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_vol_contributors_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_many_vol_contributors_response::result},
    };
}

/**
 * @brief The members of list_vol_contributor_versions_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_vol_contributor_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_vol_contributor_versions_request::key},
        utility::codec::field{"offset", &list_vol_contributor_versions_request::offset},
        utility::codec::field{"limit", &list_vol_contributor_versions_request::limit},
        utility::codec::field{"order", &list_vol_contributor_versions_request::order},
        utility::codec::field{"filter", &list_vol_contributor_versions_request::filter},
    };
}

/**
 * @brief The members of list_vol_contributor_versions_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_vol_contributor_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_vol_contributor_versions_response::result},
        utility::codec::field{"versions", &list_vol_contributor_versions_response::versions},
        utility::codec::field{"total", &list_vol_contributor_versions_response::total},
    };
}

/**
 * @brief The members of get_vol_contributor_version_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_vol_contributor_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_vol_contributor_version_request::key},
    };
}

/**
 * @brief The members of get_vol_contributor_version_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_vol_contributor_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_vol_contributor_version_response::result},
        utility::codec::field{"version", &get_vol_contributor_version_response::version},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_key& v);
    static ores::synthetic::messaging::vol_contributor_key read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_key& v);
    static ores::synthetic::messaging::vol_contributor_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_write> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_write& v);
    static ores::synthetic::messaging::vol_contributor_write read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_write& v);
    static ores::synthetic::messaging::vol_contributor_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_change> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_change& v);
    static ores::synthetic::messaging::vol_contributor_change read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_change& v);
    static ores::synthetic::messaging::vol_contributor_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_removal> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_removal& v);
    static ores::synthetic::messaging::vol_contributor_removal read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_removal& v);
    static ores::synthetic::messaging::vol_contributor_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_lookup> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_lookup& v);
    static ores::synthetic::messaging::vol_contributor_lookup read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_lookup& v);
    static ores::synthetic::messaging::vol_contributor_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributors_filter> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributors_filter& v);
    static ores::synthetic::messaging::vol_contributors_filter read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributors_filter& v);
    static ores::synthetic::messaging::vol_contributors_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::vol_contributor_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_event& v);
    static ores::synthetic::messaging::vol_contributor_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::vol_contributor_event& v);
    static ores::synthetic::messaging::vol_contributor_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::vol_contributor_version_key> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::vol_contributor_version_key& v);
    static ores::synthetic::messaging::vol_contributor_version_key read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::vol_contributor_version_key& v);
    static ores::synthetic::messaging::vol_contributor_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::vol_contributor_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::vol_contributor_versions_filter& v);
    static ores::synthetic::messaging::vol_contributor_versions_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::vol_contributor_versions_filter& v);
    static ores::synthetic::messaging::vol_contributor_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::list_vol_contributors_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::list_vol_contributors_request& v);
    static ores::synthetic::messaging::list_vol_contributors_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::list_vol_contributors_request& v);
    static ores::synthetic::messaging::list_vol_contributors_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::list_vol_contributors_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::list_vol_contributors_response& v);
    static ores::synthetic::messaging::list_vol_contributors_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::list_vol_contributors_response& v);
    static ores::synthetic::messaging::list_vol_contributors_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_vol_contributor_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::get_vol_contributor_request& v);
    static ores::synthetic::messaging::get_vol_contributor_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_vol_contributor_request& v);
    static ores::synthetic::messaging::get_vol_contributor_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_vol_contributor_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_vol_contributor_response& v);
    static ores::synthetic::messaging::get_vol_contributor_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_vol_contributor_response& v);
    static ores::synthetic::messaging::get_vol_contributor_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_many_vol_contributors_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_many_vol_contributors_request& v);
    static ores::synthetic::messaging::get_many_vol_contributors_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_many_vol_contributors_request& v);
    static ores::synthetic::messaging::get_many_vol_contributors_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_many_vol_contributors_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_many_vol_contributors_response& v);
    static ores::synthetic::messaging::get_many_vol_contributors_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_many_vol_contributors_response& v);
    static ores::synthetic::messaging::get_many_vol_contributors_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::put_vol_contributor_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::put_vol_contributor_request& v);
    static ores::synthetic::messaging::put_vol_contributor_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::put_vol_contributor_request& v);
    static ores::synthetic::messaging::put_vol_contributor_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::put_vol_contributor_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::put_vol_contributor_response& v);
    static ores::synthetic::messaging::put_vol_contributor_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::put_vol_contributor_response& v);
    static ores::synthetic::messaging::put_vol_contributor_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::put_many_vol_contributors_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::put_many_vol_contributors_request& v);
    static ores::synthetic::messaging::put_many_vol_contributors_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::put_many_vol_contributors_request& v);
    static ores::synthetic::messaging::put_many_vol_contributors_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::put_many_vol_contributors_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::put_many_vol_contributors_response& v);
    static ores::synthetic::messaging::put_many_vol_contributors_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::put_many_vol_contributors_response& v);
    static ores::synthetic::messaging::put_many_vol_contributors_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::delete_vol_contributor_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::delete_vol_contributor_request& v);
    static ores::synthetic::messaging::delete_vol_contributor_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::delete_vol_contributor_request& v);
    static ores::synthetic::messaging::delete_vol_contributor_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::delete_vol_contributor_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::delete_vol_contributor_response& v);
    static ores::synthetic::messaging::delete_vol_contributor_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::delete_vol_contributor_response& v);
    static ores::synthetic::messaging::delete_vol_contributor_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::delete_many_vol_contributors_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::delete_many_vol_contributors_request& v);
    static ores::synthetic::messaging::delete_many_vol_contributors_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::delete_many_vol_contributors_request& v);
    static ores::synthetic::messaging::delete_many_vol_contributors_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::delete_many_vol_contributors_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::delete_many_vol_contributors_response& v);
    static ores::synthetic::messaging::delete_many_vol_contributors_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::delete_many_vol_contributors_response& v);
    static ores::synthetic::messaging::delete_many_vol_contributors_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::list_vol_contributor_versions_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::list_vol_contributor_versions_request& v);
    static ores::synthetic::messaging::list_vol_contributor_versions_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::list_vol_contributor_versions_request& v);
    static ores::synthetic::messaging::list_vol_contributor_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::list_vol_contributor_versions_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::list_vol_contributor_versions_response& v);
    static ores::synthetic::messaging::list_vol_contributor_versions_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::list_vol_contributor_versions_response& v);
    static ores::synthetic::messaging::list_vol_contributor_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_vol_contributor_version_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_vol_contributor_version_request& v);
    static ores::synthetic::messaging::get_vol_contributor_version_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_vol_contributor_version_request& v);
    static ores::synthetic::messaging::get_vol_contributor_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_vol_contributor_version_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_vol_contributor_version_response& v);
    static ores::synthetic::messaging::get_vol_contributor_version_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_vol_contributor_version_response& v);
    static ores::synthetic::messaging::get_vol_contributor_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
