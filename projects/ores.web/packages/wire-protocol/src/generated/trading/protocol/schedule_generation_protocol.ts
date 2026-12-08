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
 * @brief One leg whose schedule was not generated, and why.
 *
 * What an earlier run stored for the leg stays, marked stale.
 */
export interface ScheduleGenerationRefusal {
    trade_id: string;
    owner_role: string;
    owner_number: number;
    reason: string;
}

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
export interface GenerateSchedulesRequest {
    trade_ids: string[];
}

export interface GenerateSchedulesResponse {
    success: boolean;
    message: string;
    schedules_written: number;
    dates_written: number;
    dates_retired: number;
    schedules_marked_stale: number;
    refusals: ScheduleGenerationRefusal[];
}

export const subjects = {
    generate_schedules_request: 'trading.v1.ops.generate_schedules',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    generate_schedules_request: true,
} as const;
