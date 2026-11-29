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
#ifndef ORES_MARKETDATA_API_MESSAGING_SET_WITHDRAWAL_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_SET_WITHDRAWAL_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::marketdata::messaging {

/**
 * @brief Takes a published set out of use, as a new version of its record.
 *
 * A set already withdrawn, a set a later publish replaced, and a set that was
 * never published are refused, and the refusal says which it found.
 */
struct withdraw_set_request {
    using response_type = struct withdraw_set_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.withdraw_set";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The kind of set being withdrawn: `forward` or `surface`.
     *
     * Both kinds are published sets and one apply serves them, because what differs
     * between them is the table the record is read from and the reason code the
     * withdrawal writes. The code names the kind because a screen states which set
     * it is showing, and a caller that named the wrong kind must be told rather than
     * served a set of another kind.
     */
    std::string kind;
    /**
     * @brief The publish record that leaves use.
     */
    std::string publish_id;
    /**
     * @brief Why the set leaves use, in the catalogue's words.
     *
     * An empty reason is refused: a withdrawal that said nothing would leave the
     * next reader to guess whether the set was wrong, stale or replaced.
     */
    std::string reason_code;
    /**
     * @brief What the withdrawing account wants its readers to know.
     */
    std::string comment = "";
    /**
     * @brief The approval request that permitted the act, or empty when none did.
     *
     * A tenant may let a trader withdraw alone or require a second pair of eyes,
     * as it may for a publish. Empty means the tenant let the trader act alone; a
     * named request must be an approved withdrawal request, and one that already
     * ended a set ends nothing else.
     */
    std::string approval_request_id = "";

    friend bool operator==(const withdraw_set_request&, const withdraw_set_request&) = default;
};

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 *
 * The answer states the withdrawal the record now carries, so the screen that
 * asked draws the new state without a second read.
 */
struct withdraw_set_response {
    /**
     * @brief The record that left use.
     */
    std::string publish_id;
    /**
     * @brief The instant the withdrawal's version carries, when the act succeeded.
     */
    std::optional<std::chrono::system_clock::time_point> withdrawn_at;
    /**
     * @brief The account that withdrew the set, when the act succeeded.
     */
    std::string withdrawn_by;
    bool success = false;
    /**
     * @brief The reason a withdrawal was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const withdraw_set_response&, const withdraw_set_response&) = default;
};

/**
 * @brief The members of withdraw_set_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_set_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &withdraw_set_request::kind},
        ::ores::utility::codec::field{"publish_id", &withdraw_set_request::publish_id},
        ::ores::utility::codec::field{"reason_code", &withdraw_set_request::reason_code},
        ::ores::utility::codec::field{"comment", &withdraw_set_request::comment},
        ::ores::utility::codec::field{"approval_request_id",
                                      &withdraw_set_request::approval_request_id},
    };
}

/**
 * @brief The members of withdraw_set_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_set_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"publish_id", &withdraw_set_response::publish_id},
        ::ores::utility::codec::field{"withdrawn_at", &withdraw_set_response::withdrawn_at},
        ::ores::utility::codec::field{"withdrawn_by", &withdraw_set_response::withdrawn_by},
        ::ores::utility::codec::field{"success", &withdraw_set_response::success},
        ::ores::utility::codec::field{"message", &withdraw_set_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::withdraw_set_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::withdraw_set_request& v);
    static ores::marketdata::messaging::withdraw_set_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::withdraw_set_request& v);
    static ores::marketdata::messaging::withdraw_set_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::withdraw_set_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::withdraw_set_response& v);
    static ores::marketdata::messaging::withdraw_set_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::withdraw_set_response& v);
    static ores::marketdata::messaging::withdraw_set_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
