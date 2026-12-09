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
#ifndef ORES_REFDATA_API_MESSAGING_BUSINESS_DAY_PROTOCOL_HPP
#define ORES_REFDATA_API_MESSAGING_BUSINESS_DAY_PROTOCOL_HPP

#include "ores.refdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::refdata::messaging {

/**
 * @brief The business days of one calendar expression over a horizon.
 *
 * A set bit is a business day. Day horizon_first is bit zero of the first
 * word, and the bits past horizon_last are zero: the layout of the quant
 * component's business_day_mask, so a caller builds one with no conversion.
 *
 * An expression that could not be resolved has resolved false, a reason that
 * names what failed, and no words.
 */
struct business_day_calendar {
    std::string expression;
    bool resolved = false;
    std::string reason;
    std::chrono::year_month_day horizon_first;
    std::chrono::year_month_day horizon_last;
    std::vector<std::uint64_t> words;
    std::vector<std::string> calendar_codes;

    friend bool operator==(const business_day_calendar&, const business_day_calendar&) = default;
};

/**
 * @brief Asks for the business days of several calendar expressions, as the
 * party of the caller sees them.
 *
 * An expression is one calendar code, or several joined by commas. A day of
 * a join is a business day when it is one in every member. The code
 * NullCalendar names the calendar that never closes; alone, it answers over
 * the years 1900 to 2199, which is about 1,700 words.
 *
 * A request holds at most 1,000 expressions.
 *
 * The answer of one expression does not depend on the others: an expression
 * that cannot be resolved is answered as such, and the rest are still
 * answered.
 */
struct get_business_days_request {
    using response_type = struct get_business_days_response;
    static constexpr std::string_view nats_subject = "refdata.v1.ops.get_business_days";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<std::string> expressions;

    friend bool operator==(const get_business_days_request&,
                           const get_business_days_request&) = default;
};

struct get_business_days_response {
    bool success = false;
    std::string message;
    std::vector<business_day_calendar> calendars;

    friend bool operator==(const get_business_days_response&,
                           const get_business_days_response&) = default;
};

/**
 * @brief The members of business_day_calendar, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<business_day_calendar>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expression", &business_day_calendar::expression},
        ::ores::utility::codec::field{"resolved", &business_day_calendar::resolved},
        ::ores::utility::codec::field{"reason", &business_day_calendar::reason},
        ::ores::utility::codec::field{"horizon_first", &business_day_calendar::horizon_first},
        ::ores::utility::codec::field{"horizon_last", &business_day_calendar::horizon_last},
        ::ores::utility::codec::field{"words", &business_day_calendar::words},
        ::ores::utility::codec::field{"calendar_codes", &business_day_calendar::calendar_codes},
    };
}

/**
 * @brief The members of get_business_days_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_business_days_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expressions", &get_business_days_request::expressions},
    };
}

/**
 * @brief The members of get_business_days_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_business_days_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_business_days_response::success},
        ::ores::utility::codec::field{"message", &get_business_days_response::message},
        ::ores::utility::codec::field{"calendars", &get_business_days_response::calendars},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::business_day_calendar> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::business_day_calendar& v);
    static ores::refdata::messaging::business_day_calendar read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::business_day_calendar& v);
    static ores::refdata::messaging::business_day_calendar
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::get_business_days_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::get_business_days_request& v);
    static ores::refdata::messaging::get_business_days_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::get_business_days_request& v);
    static ores::refdata::messaging::get_business_days_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::messaging::get_business_days_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::messaging::get_business_days_response& v);
    static ores::refdata::messaging::get_business_days_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::refdata::messaging::get_business_days_response& v);
    static ores::refdata::messaging::get_business_days_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
