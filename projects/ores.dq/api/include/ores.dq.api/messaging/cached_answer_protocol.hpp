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
#ifndef ORES_DQ_API_MESSAGING_CACHED_ANSWER_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_CACHED_ANSWER_PROTOCOL_HPP

#include "ores.dq.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::dq::messaging {

/**
 * @brief Asks for the first answer of a cache dataset that holds a day of a window.
 */
struct cached_answer_request {
    using response_type = struct cached_answer_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.cached_answer";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The cache dataset to read.
     */
    std::string dataset_code;
    /**
     * @brief The first day of the window: the answer's last day is on or after it.
     */
    std::chrono::year_month_day from = {};
    /**
     * @brief The last day of the window: the answer's first day is on or before it.
     */
    std::chrono::year_month_day to = {};

    friend bool operator==(const cached_answer_request&, const cached_answer_request&) = default;
};

/**
 * @brief The first answer that holds a day of the window, or why there is none.
 */
struct cached_answer_response {
    /**
     * @brief Whether the dataset could be read. A refused licence is a failure.
     */
    bool success = false;
    /**
     * @brief Why the dataset could not be read, naming the licence and its terms page when
     * the terms were not accepted.
     */
    std::string message;
    /**
     * @brief Whether an answer holds a day of the window. None does past the last answer.
     */
    bool found = false;
    /**
     * @brief The request that produced the answer, as it was sent to the publisher.
     */
    std::string request;
    /**
     * @brief The first day the answer holds a value of.
     */
    std::chrono::year_month_day first_date = {};
    /**
     * @brief The last day the answer holds a value of.
     */
    std::chrono::year_month_day last_date = {};
    /**
     * @brief The answer's body, byte for byte as the publisher sent it.
     */
    std::string body;
    /**
     * @brief The sha256 of the body, in lower-case hex, as the download recorded it.
     */
    std::string sha256;

    friend bool operator==(const cached_answer_response&, const cached_answer_response&) = default;
};

/**
 * @brief The members of cached_answer_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<cached_answer_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"dataset_code", &cached_answer_request::dataset_code},
        ::ores::utility::codec::field{"from", &cached_answer_request::from},
        ::ores::utility::codec::field{"to", &cached_answer_request::to},
    };
}

/**
 * @brief The members of cached_answer_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<cached_answer_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &cached_answer_response::success},
        ::ores::utility::codec::field{"message", &cached_answer_response::message},
        ::ores::utility::codec::field{"found", &cached_answer_response::found},
        ::ores::utility::codec::field{"request", &cached_answer_response::request},
        ::ores::utility::codec::field{"first_date", &cached_answer_response::first_date},
        ::ores::utility::codec::field{"last_date", &cached_answer_response::last_date},
        ::ores::utility::codec::field{"body", &cached_answer_response::body},
        ::ores::utility::codec::field{"sha256", &cached_answer_response::sha256},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::cached_answer_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::cached_answer_request& v);
    static ores::dq::messaging::cached_answer_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::cached_answer_request& v);
    static ores::dq::messaging::cached_answer_request read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::cached_answer_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::cached_answer_response& v);
    static ores::dq::messaging::cached_answer_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::cached_answer_response& v);
    static ores::dq::messaging::cached_answer_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
