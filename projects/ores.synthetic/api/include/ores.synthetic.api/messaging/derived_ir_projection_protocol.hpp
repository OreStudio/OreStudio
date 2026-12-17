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
#ifndef ORES_SYNTHETIC_API_MESSAGING_DERIVED_IR_PROJECTION_PROTOCOL_HPP
#define ORES_SYNTHETIC_API_MESSAGING_DERIVED_IR_PROJECTION_PROTOCOL_HPP

#include "ores.synthetic.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::synthetic::messaging {

/**
 * @brief One quote of a cell's smile: a strike level of the ladder and the volatility at it.
 */
struct derived_ir_strike_quote {
    /** @brief The strike level, such as =ATM= or =+1=, a standardised distance from the money. */
    std::string strike;
    /** @brief The normal volatility at the strike, in the series' unit a year. */
    double volatility = 0.0;

    friend bool operator==(const derived_ir_strike_quote&,
                           const derived_ir_strike_quote&) = default;
};

/**
 * @brief One swaption cell of a derived surface, with every step its quotes were made by, in the
 * order the derivation takes them.
 */
struct derived_ir_cell {
    /** @brief The option's expiry, such as =1Y=. */
    std::string expiry;
    /** @brief The underlying swap's term, such as =5Y=. */
    std::string term;
    /** @brief How many returns of the term's history the level was measured over. */
    std::int32_t window = 0;
    /** @brief The realised normal volatility of the term's rate over the window: the physical
     * level. */
    double level = 0.0;
    /** @brief What the short-rate model multiplied the level by to carry it to the expiry; zero
     * when the level is zero. */
    double expiry_factor = 0.0;
    /** @brief The physical at-the-money volatility the model carried the level to, before the
     * premium. */
    double atm = 0.0;
    /** @brief The premium the at-the-money volatility was lifted by, as a fraction. */
    double risk_premium = 0.0;
    /** @brief The risk-neutral at-the-money volatility the smile is placed on. */
    double implied_atm = 0.0;
    /** @brief The normal SABR alpha, pinned to the risk-neutral at-the-money volatility. */
    double alpha = 0.0;
    /** @brief The normal SABR skew. */
    double rho = 0.0;
    /** @brief The normal SABR volatility of volatility. */
    double nu = 0.0;
    /** @brief The quote at each strike level of the ladder, in the ladder's order. */
    std::vector<derived_ir_strike_quote> quotes;

    friend bool operator==(const derived_ir_cell&, const derived_ir_cell&) = default;
};

/**
 * @brief How far one co-terminal triple of the surface breaks the triangle: a measured diagnostic,
 * never a refusal.
 */
struct derived_ir_co_terminal_residual {
    /** @brief The long swaption's expiry. */
    std::string expiry;
    /** @brief The long swaption's term. */
    std::string term;
    /** @brief The term of the first leg, at the same expiry. */
    std::string first_term;
    /** @brief The expiry of the second leg: the end of the first term. */
    std::string second_expiry;
    /** @brief The term of the second leg: the rest of the long term. */
    std::string second_term;
    /** @brief The at-the-money normal volatility outside the triangle, in the series' unit a year;
     * zero inside it. */
    double residual = 0.0;

    friend bool operator==(const derived_ir_co_terminal_residual&,
                           const derived_ir_co_terminal_residual&) = default;
};

/**
 * @brief Request how a currency's derived swaption surface was projected from its history, as of a
 * day.
 */
struct get_derived_ir_projection_request {
    using response_type = struct get_derived_ir_projection_response;
    static constexpr std::string_view nats_subject = "synthetic.v1.ops.get_derived_ir_projection";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The currency of the surface, such as =USD=. */
    std::string ccy;
    /** @brief The day to replay the surface at, as =YYYY-MM-DD=; empty for the newest day the
     * history reaches. */
    std::string as_of;

    friend bool operator==(const get_derived_ir_projection_request&,
                           const get_derived_ir_projection_request&) = default;
};

/**
 * @brief How a currency's derived swaption surface was projected, and why there is none when the
 * read was refused.
 */
struct get_derived_ir_projection_response {
    /** @brief Whether the read was answered. */
    bool success = false;
    /** @brief Why the read was refused; empty otherwise. */
    std::string message;
    /** @brief The currency of the surface. */
    std::string ccy;
    /** @brief The day the quotes are stated at, as =YYYY-MM-DD=: the newest day the history reaches
     * up to the day asked for. */
    std::string as_of;
    /** @brief The version of the derivation that made the quotes, as the series stamps it. */
    std::int32_t method_version = 0;
    /** @brief The short-rate model that carried each level to its expiry. */
    std::string model;
    /** @brief The model's mean reversion, in inverse years. */
    double mean_reversion = 0.0;
    /** @brief The expiry ladder, shortest first. */
    std::vector<std::string> expiries;
    /** @brief The terms the history holds, shortest first. */
    std::vector<std::string> terms;
    /** @brief Every cell the derivation stated, with its chain. */
    std::vector<derived_ir_cell> cells;
    /** @brief Every term and cell the derivation refused, in the words it refused them with. */
    std::vector<std::string> refusals;
    /** @brief Every co-terminal triple the quoted cells hold, with how far it breaks the triangle.
     */
    std::vector<derived_ir_co_terminal_residual> co_terminals;

    friend bool operator==(const get_derived_ir_projection_response&,
                           const get_derived_ir_projection_response&) = default;
};

/**
 * @brief The members of derived_ir_strike_quote, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derived_ir_strike_quote>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"strike", &derived_ir_strike_quote::strike},
        ::ores::utility::codec::field{"volatility", &derived_ir_strike_quote::volatility},
    };
}

/**
 * @brief The members of derived_ir_cell, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derived_ir_cell>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &derived_ir_cell::expiry},
        ::ores::utility::codec::field{"term", &derived_ir_cell::term},
        ::ores::utility::codec::field{"window", &derived_ir_cell::window},
        ::ores::utility::codec::field{"level", &derived_ir_cell::level},
        ::ores::utility::codec::field{"expiry_factor", &derived_ir_cell::expiry_factor},
        ::ores::utility::codec::field{"atm", &derived_ir_cell::atm},
        ::ores::utility::codec::field{"risk_premium", &derived_ir_cell::risk_premium},
        ::ores::utility::codec::field{"implied_atm", &derived_ir_cell::implied_atm},
        ::ores::utility::codec::field{"alpha", &derived_ir_cell::alpha},
        ::ores::utility::codec::field{"rho", &derived_ir_cell::rho},
        ::ores::utility::codec::field{"nu", &derived_ir_cell::nu},
        ::ores::utility::codec::field{"quotes", &derived_ir_cell::quotes},
    };
}

/**
 * @brief The members of derived_ir_co_terminal_residual, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<derived_ir_co_terminal_residual>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"expiry", &derived_ir_co_terminal_residual::expiry},
        ::ores::utility::codec::field{"term", &derived_ir_co_terminal_residual::term},
        ::ores::utility::codec::field{"first_term", &derived_ir_co_terminal_residual::first_term},
        ::ores::utility::codec::field{"second_expiry",
                                      &derived_ir_co_terminal_residual::second_expiry},
        ::ores::utility::codec::field{"second_term", &derived_ir_co_terminal_residual::second_term},
        ::ores::utility::codec::field{"residual", &derived_ir_co_terminal_residual::residual},
    };
}

/**
 * @brief The members of get_derived_ir_projection_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_derived_ir_projection_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"ccy", &get_derived_ir_projection_request::ccy},
        ::ores::utility::codec::field{"as_of", &get_derived_ir_projection_request::as_of},
    };
}

/**
 * @brief The members of get_derived_ir_projection_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_derived_ir_projection_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_derived_ir_projection_response::success},
        ::ores::utility::codec::field{"message", &get_derived_ir_projection_response::message},
        ::ores::utility::codec::field{"ccy", &get_derived_ir_projection_response::ccy},
        ::ores::utility::codec::field{"as_of", &get_derived_ir_projection_response::as_of},
        ::ores::utility::codec::field{"method_version",
                                      &get_derived_ir_projection_response::method_version},
        ::ores::utility::codec::field{"model", &get_derived_ir_projection_response::model},
        ::ores::utility::codec::field{"mean_reversion",
                                      &get_derived_ir_projection_response::mean_reversion},
        ::ores::utility::codec::field{"expiries", &get_derived_ir_projection_response::expiries},
        ::ores::utility::codec::field{"terms", &get_derived_ir_projection_response::terms},
        ::ores::utility::codec::field{"cells", &get_derived_ir_projection_response::cells},
        ::ores::utility::codec::field{"refusals", &get_derived_ir_projection_response::refusals},
        ::ores::utility::codec::field{"co_terminals",
                                      &get_derived_ir_projection_response::co_terminals},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::derived_ir_strike_quote> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::derived_ir_strike_quote& v);
    static ores::synthetic::messaging::derived_ir_strike_quote read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::derived_ir_strike_quote& v);
    static ores::synthetic::messaging::derived_ir_strike_quote
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::messaging::derived_ir_cell> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::synthetic::messaging::derived_ir_cell& v);
    static ores::synthetic::messaging::derived_ir_cell read_json(std::string_view text);
    static std::string write_msgpack(const ores::synthetic::messaging::derived_ir_cell& v);
    static ores::synthetic::messaging::derived_ir_cell
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::derived_ir_co_terminal_residual> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::derived_ir_co_terminal_residual& v);
    static ores::synthetic::messaging::derived_ir_co_terminal_residual
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::derived_ir_co_terminal_residual& v);
    static ores::synthetic::messaging::derived_ir_co_terminal_residual
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_derived_ir_projection_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_derived_ir_projection_request& v);
    static ores::synthetic::messaging::get_derived_ir_projection_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_derived_ir_projection_request& v);
    static ores::synthetic::messaging::get_derived_ir_projection_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_SYNTHETIC_API_EXPORT
    wire_traits<ores::synthetic::messaging::get_derived_ir_projection_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::synthetic::messaging::get_derived_ir_projection_response& v);
    static ores::synthetic::messaging::get_derived_ir_projection_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::synthetic::messaging::get_derived_ir_projection_response& v);
    static ores::synthetic::messaging::get_derived_ir_projection_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
