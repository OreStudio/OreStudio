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
#ifndef ORES_TRADING_API_MESSAGING_SCHEDULE_GENERATION_PROTOCOL_HPP
#define ORES_TRADING_API_MESSAGING_SCHEDULE_GENERATION_PROTOCOL_HPP

#include "ores.trading.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::trading::messaging {

/**
 * @brief One leg whose schedule was not generated, and why.
 *
 * What an earlier run stored for the leg stays, marked stale.
 */
struct schedule_generation_refusal {
    boost::uuids::uuid trade_id;
    std::string owner_role;
    int owner_number = 0;
    std::string reason;

    friend bool operator==(const schedule_generation_refusal&,
                           const schedule_generation_refusal&) = default;
};

/**
 * @brief Generates and stores the period dates of the swap legs of a batch
 * of trades.
 *
 * The run of a batch is one transaction. A leg generated before is replaced.
 * A leg that cannot be generated is named in the response with a reason, and
 * the other legs are still written. The calendars are read as the caller.
 *
 * A request holds at most 1,000 trades.
 */
struct generate_schedules_request {
    using response_type = struct generate_schedules_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.generate_schedules";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<boost::uuids::uuid> trade_ids;

    friend bool operator==(const generate_schedules_request&,
                           const generate_schedules_request&) = default;
};

struct generate_schedules_response {
    bool success = false;
    std::string message;
    std::uint32_t schedules_written = 0;
    std::uint32_t dates_written = 0;
    std::uint32_t dates_retired = 0;
    std::uint32_t schedules_marked_stale = 0;
    std::vector<schedule_generation_refusal> refusals;

    friend bool operator==(const generate_schedules_response&,
                           const generate_schedules_response&) = default;
};

/**
 * @brief The members of schedule_generation_refusal, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<schedule_generation_refusal>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_id", &schedule_generation_refusal::trade_id},
        ::ores::utility::codec::field{"owner_role", &schedule_generation_refusal::owner_role},
        ::ores::utility::codec::field{"owner_number", &schedule_generation_refusal::owner_number},
        ::ores::utility::codec::field{"reason", &schedule_generation_refusal::reason},
    };
}

/**
 * @brief The members of generate_schedules_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generate_schedules_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_ids", &generate_schedules_request::trade_ids},
    };
}

/**
 * @brief The members of generate_schedules_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generate_schedules_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &generate_schedules_response::success},
        ::ores::utility::codec::field{"message", &generate_schedules_response::message},
        ::ores::utility::codec::field{"schedules_written",
                                      &generate_schedules_response::schedules_written},
        ::ores::utility::codec::field{"dates_written", &generate_schedules_response::dates_written},
        ::ores::utility::codec::field{"dates_retired", &generate_schedules_response::dates_retired},
        ::ores::utility::codec::field{"schedules_marked_stale",
                                      &generate_schedules_response::schedules_marked_stale},
        ::ores::utility::codec::field{"refusals", &generate_schedules_response::refusals},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::schedule_generation_refusal> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::schedule_generation_refusal& v);
    static ores::trading::messaging::schedule_generation_refusal read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::schedule_generation_refusal& v);
    static ores::trading::messaging::schedule_generation_refusal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generate_schedules_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generate_schedules_request& v);
    static ores::trading::messaging::generate_schedules_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::generate_schedules_request& v);
    static ores::trading::messaging::generate_schedules_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::generate_schedules_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::generate_schedules_response& v);
    static ores::trading::messaging::generate_schedules_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::generate_schedules_response& v);
    static ores::trading::messaging::generate_schedules_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
