/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
/**
 * @brief One quote of a cell's smile: a strike level of the ladder and the volatility at it.
 */
export interface DerivedIrStrikeQuote {
    /** @brief The strike level, such as =ATM= or =+1=, a standardised distance from the money. */
    strike: string;
    /** @brief The normal volatility at the strike, in the series' unit a year. */
    volatility: number;
}

/**
 * @brief One swaption cell of a derived surface, with every step its quotes were made by, in the order the derivation takes them.
 */
export interface DerivedIrCell {
    /** @brief The option's expiry, such as =1Y=. */
    expiry: string;
    /** @brief The underlying swap's term, such as =5Y=. */
    term: string;
    /** @brief How many returns of the term's history the level was measured over. */
    window: number;
    /** @brief The realised normal volatility of the term's rate over the window: the physical level. */
    level: number;
    /** @brief What the short-rate model multiplied the level by to carry it to the expiry; zero when the level is zero. */
    expiry_factor: number;
    /** @brief The physical at-the-money volatility the model carried the level to, before the premium. */
    atm: number;
    /** @brief The premium the at-the-money volatility was lifted by, as a fraction. */
    risk_premium: number;
    /** @brief The risk-neutral at-the-money volatility the smile is placed on. */
    implied_atm: number;
    /** @brief The normal SABR alpha, pinned to the risk-neutral at-the-money volatility. */
    alpha: number;
    /** @brief The normal SABR skew. */
    rho: number;
    /** @brief The normal SABR volatility of volatility. */
    nu: number;
    /** @brief The quote at each strike level of the ladder, in the ladder's order. */
    quotes: DerivedIrStrikeQuote[];
}

/**
 * @brief How far one co-terminal triple of the surface breaks the triangle: a measured diagnostic, never a refusal.
 */
export interface DerivedIrCoTerminalResidual {
    /** @brief The long swaption's expiry. */
    expiry: string;
    /** @brief The long swaption's term. */
    term: string;
    /** @brief The term of the first leg, at the same expiry. */
    first_term: string;
    /** @brief The expiry of the second leg: the end of the first term. */
    second_expiry: string;
    /** @brief The term of the second leg: the rest of the long term. */
    second_term: string;
    /** @brief The at-the-money normal volatility outside the triangle, in the series' unit a year; zero inside it. */
    residual: number;
}

/**
 * @brief Request how a currency's derived swaption surface was projected from its history, as of a day.
 */
export interface GetDerivedIrProjectionRequest {
    /** @brief The currency of the surface, such as =USD=. */
    ccy: string;
    /** @brief The day to replay the surface at, as =YYYY-MM-DD=; empty for the newest day the history reaches. */
    as_of: string;
}

/**
 * @brief How a currency's derived swaption surface was projected, and why there is none when the read was refused.
 */
export interface GetDerivedIrProjectionResponse {
    /** @brief Whether the read was answered. */
    success: boolean;
    /** @brief Why the read was refused; empty otherwise. */
    message: string;
    /** @brief The currency of the surface. */
    ccy: string;
    /** @brief The day the quotes are stated at, as =YYYY-MM-DD=: the newest day the history reaches up to the day asked for. */
    as_of: string;
    /** @brief The version of the derivation that made the quotes, as the series stamps it. */
    method_version: number;
    /** @brief The short-rate model that carried each level to its expiry. */
    model: string;
    /** @brief The model's mean reversion, in inverse years. */
    mean_reversion: number;
    /** @brief The expiry ladder, shortest first. */
    expiries: string[];
    /** @brief The terms the history holds, shortest first. */
    terms: string[];
    /** @brief Every cell the derivation stated, with its chain. */
    cells: DerivedIrCell[];
    /** @brief Every term and cell the derivation refused, in the words it refused them with. */
    refusals: string[];
    /** @brief Every co-terminal triple the quoted cells hold, with how far it breaks the triangle. */
    co_terminals: DerivedIrCoTerminalResidual[];
}

export const subjects = {
    get_derived_ir_projection_request: 'synthetic.v1.ops.get_derived_ir_projection',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_derived_ir_projection_request: true,
} as const;
