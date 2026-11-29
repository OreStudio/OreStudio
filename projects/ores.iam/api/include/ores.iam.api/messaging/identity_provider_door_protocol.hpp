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
#ifndef ORES_IAM_API_MESSAGING_IDENTITY_PROVIDER_DOOR_PROTOCOL_HPP
#define ORES_IAM_API_MESSAGING_IDENTITY_PROVIDER_DOOR_PROTOCOL_HPP

#include "ores.iam.api/domain/identity_provider.hpp"
#include "ores.iam.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::iam::messaging {

struct identity_providers_by_host_request {
    using response_type = struct identity_providers_by_host_response;
    static constexpr std::string_view nats_subject = "iam.v1.ops.identity_providers_by_host";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief The address the browser was served at.
     *
     * The tenant is resolved from it, and the providers that tenant enables are
     * what the answer carries.
     */
    std::string hostname;

    friend bool operator==(const identity_providers_by_host_request&,
                           const identity_providers_by_host_request&) = default;
};

struct identity_providers_by_host_response {
    bool success = false;
    std::string message;
    /**
     * @brief The stable code a client branches on.
     *
     * Empty when the read answered. @c no_tenant means the address named no
     * tenant this deployment serves, which is a refusal rather than an empty
     * door: the browser is at an address ORE does not know.
     */
    std::string error_code;
    /**
     * @brief The providers the tenant enables, in the order its rows name them.
     *
     * Empty when the tenant enables none, which is a deployment with a password
     * alone and not a failure. What travels is the row: the issuer the browser is
     * sent to, the client ORE registered, the scopes it asks for and the name of
     * the secret in the vault that holds the client's secret. The value is not a
     * column, so there is nothing else to withhold.
     */
    std::vector<ores::iam::domain::identity_provider> providers;

    friend bool operator==(const identity_providers_by_host_response&,
                           const identity_providers_by_host_response&) = default;
};

/**
 * @brief The members of identity_providers_by_host_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<identity_providers_by_host_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"hostname", &identity_providers_by_host_request::hostname},
    };
}

/**
 * @brief The members of identity_providers_by_host_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<identity_providers_by_host_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &identity_providers_by_host_response::success},
        ::ores::utility::codec::field{"message", &identity_providers_by_host_response::message},
        ::ores::utility::codec::field{"error_code",
                                      &identity_providers_by_host_response::error_code},
        ::ores::utility::codec::field{"providers", &identity_providers_by_host_response::providers},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::identity_providers_by_host_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::iam::messaging::identity_providers_by_host_request& v);
    static ores::iam::messaging::identity_providers_by_host_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::iam::messaging::identity_providers_by_host_request& v);
    static ores::iam::messaging::identity_providers_by_host_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::identity_providers_by_host_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::iam::messaging::identity_providers_by_host_response& v);
    static ores::iam::messaging::identity_providers_by_host_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::iam::messaging::identity_providers_by_host_response& v);
    static ores::iam::messaging::identity_providers_by_host_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
