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
 * @brief Asks for the first answer of a cache dataset that holds a day of a window.
 */
export interface CachedAnswerRequest {
    /**
     * @brief The cache dataset to read.
     */
    dataset_code: string;
    /**
     * @brief The first day of the window: the answer's last day is on or after it.
     */
    from: string;
    /**
     * @brief The last day of the window: the answer's first day is on or before it.
     */
    to: string;
}

/**
 * @brief The first answer that holds a day of the window, or why there is none.
 */
export interface CachedAnswerResponse {
    /**
     * @brief Whether the dataset could be read. A refused licence is a failure.
     */
    success: boolean;
    /**
     * @brief Why the dataset could not be read, naming the licence and its terms page when
     * the terms were not accepted.
     */
    message: string;
    /**
     * @brief Whether an answer holds a day of the window. None does past the last answer.
     */
    found: boolean;
    /**
     * @brief The request that produced the answer, as it was sent to the publisher.
     */
    request: string;
    /**
     * @brief The first day the answer holds a value of.
     */
    first_date: string;
    /**
     * @brief The last day the answer holds a value of.
     */
    last_date: string;
    /**
     * @brief The answer's body, byte for byte as the publisher sent it.
     */
    body: string;
    /**
     * @brief The sha256 of the body, in lower-case hex, as the download recorded it.
     */
    sha256: string;
}

export const subjects = {
    cached_answer_request: 'dq.v1.ops.cached_answer',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    cached_answer_request: true,
} as const;
