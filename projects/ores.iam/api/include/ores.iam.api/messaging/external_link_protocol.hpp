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
#ifndef ORES_IAM_API_MESSAGING_EXTERNAL_LINK_PROTOCOL_HPP
#define ORES_IAM_API_MESSAGING_EXTERNAL_LINK_PROTOCOL_HPP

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

/**
 * @brief One provider account a person signs in with.
 *
 * The provider is named by its code and not by its row, because a screen draws
 * the door's own name for it. The address is the one the provider stated when
 * the link was made: evidence of what the person linked, never a lookup key.
 */
struct external_link {
    std::string id;
    std::string provider_code;
    std::string issuer;
    std::string email;
    std::string linked_at;
    std::string last_used_at;

    friend bool operator==(const external_link&, const external_link&) = default;
};

/**
 * @brief Proves the caller's own password, without changing anything.
 *
 * The strongest thing a person holds is the password they type, so the acts
 * that widen their account ask for it again: a stolen session must not be
 * enough to attach another provider account to the person it was stolen from.
 * A password is never kept after the answer, and the attempt counts against
 * the account's lockout as a sign-in attempt does.
 */
struct verify_my_password_request {
    using response_type = struct verify_my_password_response;
    static constexpr std::string_view nats_subject = "iam.v1.ops.verify_my_password";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string password;

    friend bool operator==(const verify_my_password_request&,
                           const verify_my_password_request&) = default;
};

struct verify_my_password_response {
    bool success = false;
    std::string message;
    /**
     * @brief The stable code a client branches on.
     *
     * Empty when the password was right. @c password_refused means it was not, and
     * is the same answer for a wrong password and for an account that holds none,
     * so the refusal says nothing about which accounts have passwords.
     */
    std::string error_code;

    friend bool operator==(const verify_my_password_response&,
                           const verify_my_password_response&) = default;
};

/**
 * @brief Attaches a provider account the gateway has already proved to the
 * caller's own account.
 *
 * The issuer and subject are the pair the provider's ID token carried, already
 * validated by the gateway against the provider's published keys. The account
 * is the caller's, named by the token and never by the request, which is what
 * makes a link an act of the person rather than of a caller.
 */
struct link_external_account_request {
    using response_type = struct link_external_account_response;
    static constexpr std::string_view nats_subject = "iam.v1.ops.link_external_account";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string issuer;
    std::string subject;
    std::string email;
    bool email_verified = false;

    friend bool operator==(const link_external_account_request&,
                           const link_external_account_request&) = default;
};

struct link_external_account_response {
    bool success = false;
    std::string message;
    /**
     * @brief The stable code a client branches on.
     *
     * @c provider_not_offered is a provider this tenant does not enable,
     * @c address_unverified an address the provider has not confirmed,
     * @c already_linked the pair already attached to this account, and
     * @c another_account the pair already attached to somebody else. The last is
     * the one that matters: a link belongs to one account in a tenant, and moving
     * it is never done by following an address.
     */
    std::string error_code;
    std::string link_id;

    friend bool operator==(const link_external_account_response&,
                           const link_external_account_response&) = default;
};

struct list_external_links_request {
    using response_type = struct list_external_links_response;
    static constexpr std::string_view nats_subject = "iam.v1.ops.list_external_links";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const list_external_links_request&,
                           const list_external_links_request&) = default;
};

struct list_external_links_response {
    bool success = false;
    std::string message;
    /**
     * @brief The stable code a client branches on, empty when the links were read.
     *
     * @c unauthorized says the session this read travelled with is no longer one
     * IAM accepts, which is a different answer from a read that failed: the gateway
     * tells the browser to sign in again rather than that its links are unreadable.
     */
    std::string error_code;
    std::vector<external_link> links;

    friend bool operator==(const list_external_links_response&,
                           const list_external_links_response&) = default;
};

/**
 * @brief Removes one of the caller's own links.
 *
 * Refused when it is the last way in: an account with no password credential
 * and no other link would be reachable by nobody, so the removal is answered
 * rather than done.
 */
struct unlink_external_account_request {
    using response_type = struct unlink_external_account_response;
    static constexpr std::string_view nats_subject = "iam.v1.ops.unlink_external_account";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string link_id;

    friend bool operator==(const unlink_external_account_request&,
                           const unlink_external_account_request&) = default;
};

struct unlink_external_account_response {
    bool success = false;
    std::string message;
    /**
     * @brief The stable code a client branches on.
     *
     * @c not_found is a link this account does not hold, which is also the answer
     * for a link that belongs to somebody else. @c last_way_in is a removal the
     * deployment refused because it would leave the account with no way to sign
     * in.
     */
    std::string error_code;

    friend bool operator==(const unlink_external_account_response&,
                           const unlink_external_account_response&) = default;
};

/**
 * @brief The members of external_link, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<external_link>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &external_link::id},
        ::ores::utility::codec::field{"provider_code", &external_link::provider_code},
        ::ores::utility::codec::field{"issuer", &external_link::issuer},
        ::ores::utility::codec::field{"email", &external_link::email},
        ::ores::utility::codec::field{"linked_at", &external_link::linked_at},
        ::ores::utility::codec::field{"last_used_at", &external_link::last_used_at},
    };
}

/**
 * @brief The members of verify_my_password_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<verify_my_password_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"password", &verify_my_password_request::password},
    };
}

/**
 * @brief The members of verify_my_password_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<verify_my_password_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &verify_my_password_response::success},
        ::ores::utility::codec::field{"message", &verify_my_password_response::message},
        ::ores::utility::codec::field{"error_code", &verify_my_password_response::error_code},
    };
}

/**
 * @brief The members of link_external_account_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<link_external_account_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"issuer", &link_external_account_request::issuer},
        ::ores::utility::codec::field{"subject", &link_external_account_request::subject},
        ::ores::utility::codec::field{"email", &link_external_account_request::email},
        ::ores::utility::codec::field{"email_verified",
                                      &link_external_account_request::email_verified},
    };
}

/**
 * @brief The members of link_external_account_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<link_external_account_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &link_external_account_response::success},
        ::ores::utility::codec::field{"message", &link_external_account_response::message},
        ::ores::utility::codec::field{"error_code", &link_external_account_response::error_code},
        ::ores::utility::codec::field{"link_id", &link_external_account_response::link_id},
    };
}

/**
 * @brief The members of list_external_links_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_external_links_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of list_external_links_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_external_links_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &list_external_links_response::success},
        ::ores::utility::codec::field{"message", &list_external_links_response::message},
        ::ores::utility::codec::field{"error_code", &list_external_links_response::error_code},
        ::ores::utility::codec::field{"links", &list_external_links_response::links},
    };
}

/**
 * @brief The members of unlink_external_account_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<unlink_external_account_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"link_id", &unlink_external_account_request::link_id},
    };
}

/**
 * @brief The members of unlink_external_account_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<unlink_external_account_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &unlink_external_account_response::success},
        ::ores::utility::codec::field{"message", &unlink_external_account_response::message},
        ::ores::utility::codec::field{"error_code", &unlink_external_account_response::error_code},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::external_link> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::external_link& v);
    static ores::iam::messaging::external_link read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::external_link& v);
    static ores::iam::messaging::external_link read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::verify_my_password_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::verify_my_password_request& v);
    static ores::iam::messaging::verify_my_password_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::verify_my_password_request& v);
    static ores::iam::messaging::verify_my_password_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::verify_my_password_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::verify_my_password_response& v);
    static ores::iam::messaging::verify_my_password_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::verify_my_password_response& v);
    static ores::iam::messaging::verify_my_password_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::link_external_account_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::link_external_account_request& v);
    static ores::iam::messaging::link_external_account_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::link_external_account_request& v);
    static ores::iam::messaging::link_external_account_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::link_external_account_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::link_external_account_response& v);
    static ores::iam::messaging::link_external_account_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::link_external_account_response& v);
    static ores::iam::messaging::link_external_account_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::list_external_links_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::list_external_links_request& v);
    static ores::iam::messaging::list_external_links_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::list_external_links_request& v);
    static ores::iam::messaging::list_external_links_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::list_external_links_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::list_external_links_response& v);
    static ores::iam::messaging::list_external_links_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::iam::messaging::list_external_links_response& v);
    static ores::iam::messaging::list_external_links_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::unlink_external_account_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::unlink_external_account_request& v);
    static ores::iam::messaging::unlink_external_account_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::iam::messaging::unlink_external_account_request& v);
    static ores::iam::messaging::unlink_external_account_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_IAM_API_EXPORT wire_traits<ores::iam::messaging::unlink_external_account_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::iam::messaging::unlink_external_account_response& v);
    static ores::iam::messaging::unlink_external_account_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::iam::messaging::unlink_external_account_response& v);
    static ores::iam::messaging::unlink_external_account_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
