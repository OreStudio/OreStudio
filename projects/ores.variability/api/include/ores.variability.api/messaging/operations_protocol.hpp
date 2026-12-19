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
#ifndef ORES_VARIABILITY_API_MESSAGING_OPERATIONS_PROTOCOL_HPP
#define ORES_VARIABILITY_API_MESSAGING_OPERATIONS_PROTOCOL_HPP

#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.variability.api/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::variability::messaging {

struct clear_bootstrap_mode_request {
    using response_type = struct clear_bootstrap_mode_response;
    static constexpr std::string_view nats_subject = "variability.v1.ops.clear_bootstrap_mode";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const clear_bootstrap_mode_request&,
                           const clear_bootstrap_mode_request&) = default;
};

struct clear_bootstrap_mode_response {
    ores::utility::domain::result result;

    friend bool operator==(const clear_bootstrap_mode_response&,
                           const clear_bootstrap_mode_response&) = default;
};

struct complete_system_onboarding_request {
    using response_type = struct complete_system_onboarding_response;
    static constexpr std::string_view nats_subject =
        "variability.v1.ops.complete_system_onboarding";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const complete_system_onboarding_request&,
                           const complete_system_onboarding_request&) = default;
};

struct complete_system_onboarding_response {
    ores::utility::domain::result result;

    friend bool operator==(const complete_system_onboarding_response&,
                           const complete_system_onboarding_response&) = default;
};

struct complete_party_onboarding_request {
    using response_type = struct complete_party_onboarding_response;
    static constexpr std::string_view nats_subject = "variability.v1.ops.complete_party_onboarding";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /*
     * The party being onboarded, which is not the caller's own party.
     */
    boost::uuids::uuid party_id;

    friend bool operator==(const complete_party_onboarding_request&,
                           const complete_party_onboarding_request&) = default;
};

struct complete_party_onboarding_response {
    ores::utility::domain::result result;

    friend bool operator==(const complete_party_onboarding_response&,
                           const complete_party_onboarding_response&) = default;
};

struct get_setting_request {
    using response_type = struct get_setting_response;
    static constexpr std::string_view nats_subject = "variability.v1.ops.get_setting";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The setting's name, which is its natural key.
     *
     * A setting is addressed by its name everywhere it is spoken about --
     * =iam.token.access_lifetime_seconds= is the setting, and nobody knows its
     * identifier -- so a caller that holds a name asks for it by name rather than
     * by looking it up in a list first.
     */
    std::string name;
    /**
     * @brief The party whose value is read, empty for the tenant's. A party with no
     * value of its own answers with the tenant's, and then the platform's.
     */
    std::string party_id = "";

    friend bool operator==(const get_setting_request&, const get_setting_request&) = default;
};

struct get_setting_response {
    ores::utility::domain::result result;
    /**
     * @brief The setting's value as text, meaningful when the outcome is ok.
     *
     * The value is text whatever the type: =data_type= says how to read it, and a
     * caller that asked for a cron expression reads it as one.
     */
    std::string value;
    /**
     * @brief The setting's declared type, an empty string when it does not exist.
     */
    std::string data_type;

    friend bool operator==(const get_setting_response&, const get_setting_response&) = default;
};

struct set_party_setting_request {
    using response_type = struct set_party_setting_response;
    static constexpr std::string_view nats_subject = "variability.v1.ops.set_party_setting";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The name of a registered setting, whose type and description the
     * service already knows.
     */
    std::string name;
    /**
     * @brief The party that takes the value, which can differ from the session's.
     */
    boost::uuids::uuid party_id;
    std::string value;

    friend bool operator==(const set_party_setting_request&,
                           const set_party_setting_request&) = default;
};

struct set_party_setting_response {
    ores::utility::domain::result result;

    friend bool operator==(const set_party_setting_response&,
                           const set_party_setting_response&) = default;
};

/**
 * @brief The members of clear_bootstrap_mode_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<clear_bootstrap_mode_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of clear_bootstrap_mode_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<clear_bootstrap_mode_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &clear_bootstrap_mode_response::result},
    };
}

/**
 * @brief The members of complete_system_onboarding_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_system_onboarding_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of complete_system_onboarding_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_system_onboarding_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &complete_system_onboarding_response::result},
    };
}

/**
 * @brief The members of complete_party_onboarding_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_party_onboarding_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &complete_party_onboarding_request::party_id},
    };
}

/**
 * @brief The members of complete_party_onboarding_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_party_onboarding_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &complete_party_onboarding_response::result},
    };
}

/**
 * @brief The members of get_setting_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_setting_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &get_setting_request::name},
        ::ores::utility::codec::field{"party_id", &get_setting_request::party_id},
    };
}

/**
 * @brief The members of get_setting_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_setting_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_setting_response::result},
        ::ores::utility::codec::field{"value", &get_setting_response::value},
        ::ores::utility::codec::field{"data_type", &get_setting_response::data_type},
    };
}

/**
 * @brief The members of set_party_setting_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<set_party_setting_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &set_party_setting_request::name},
        ::ores::utility::codec::field{"party_id", &set_party_setting_request::party_id},
        ::ores::utility::codec::field{"value", &set_party_setting_request::value},
    };
}

/**
 * @brief The members of set_party_setting_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<set_party_setting_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &set_party_setting_response::result},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::clear_bootstrap_mode_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::clear_bootstrap_mode_request& v);
    static ores::variability::messaging::clear_bootstrap_mode_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::clear_bootstrap_mode_request& v);
    static ores::variability::messaging::clear_bootstrap_mode_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::clear_bootstrap_mode_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::clear_bootstrap_mode_response& v);
    static ores::variability::messaging::clear_bootstrap_mode_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::clear_bootstrap_mode_response& v);
    static ores::variability::messaging::clear_bootstrap_mode_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::complete_system_onboarding_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::complete_system_onboarding_request& v);
    static ores::variability::messaging::complete_system_onboarding_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::complete_system_onboarding_request& v);
    static ores::variability::messaging::complete_system_onboarding_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::complete_system_onboarding_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::complete_system_onboarding_response& v);
    static ores::variability::messaging::complete_system_onboarding_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::complete_system_onboarding_response& v);
    static ores::variability::messaging::complete_system_onboarding_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::complete_party_onboarding_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::complete_party_onboarding_request& v);
    static ores::variability::messaging::complete_party_onboarding_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::complete_party_onboarding_request& v);
    static ores::variability::messaging::complete_party_onboarding_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::complete_party_onboarding_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::complete_party_onboarding_response& v);
    static ores::variability::messaging::complete_party_onboarding_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::complete_party_onboarding_response& v);
    static ores::variability::messaging::complete_party_onboarding_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT wire_traits<ores::variability::messaging::get_setting_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::variability::messaging::get_setting_request& v);
    static ores::variability::messaging::get_setting_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::variability::messaging::get_setting_request& v);
    static ores::variability::messaging::get_setting_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT wire_traits<ores::variability::messaging::get_setting_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::variability::messaging::get_setting_response& v);
    static ores::variability::messaging::get_setting_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::variability::messaging::get_setting_response& v);
    static ores::variability::messaging::get_setting_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::set_party_setting_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::variability::messaging::set_party_setting_request& v);
    static ores::variability::messaging::set_party_setting_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::set_party_setting_request& v);
    static ores::variability::messaging::set_party_setting_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VARIABILITY_API_EXPORT
    wire_traits<ores::variability::messaging::set_party_setting_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::variability::messaging::set_party_setting_response& v);
    static ores::variability::messaging::set_party_setting_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::variability::messaging::set_party_setting_response& v);
    static ores::variability::messaging::set_party_setting_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
