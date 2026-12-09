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
 * @brief The business days of one calendar expression over a horizon.
 *
 * A set bit is a business day. Day horizon_first is bit zero of the first
 * word, and the bits past horizon_last are zero: the layout of the quant
 * component's business_day_mask, so a caller builds one with no conversion.
 *
 * An expression that could not be resolved has resolved false, a reason that
 * names what failed, and no words.
 */
export interface BusinessDayCalendar {
    expression: string;
    resolved: boolean;
    reason: string;
    horizon_first: string;
    horizon_last: string;
    words: number[];
    calendar_codes: string[];
}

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
export interface GetBusinessDaysRequest {
    expressions: string[];
}

export interface GetBusinessDaysResponse {
    success: boolean;
    message: string;
    calendars: BusinessDayCalendar[];
}

export const subjects = {
    get_business_days_request: 'refdata.v1.ops.get_business_days',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_business_days_request: true,
} as const;
