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
 * @brief Asks for one staged row, by the identity a page read hands out.
 */
export interface DatasetRowRequest {
    /**
     * @brief The dataset whose row to read.
     */
    dataset_code: string;
    /**
     * @brief The table the row is staged in, as the contents read named it.
     */
    table_name: string;
    /**
     * @brief The row's identity, as the contents read answered it.
     */
    row_id: string;
}

/**
 * @brief Corrects one staged row, stating why it changed.
 *
 * The answer is the row as it now stands, so a caller reads back what the store
 * wrote rather than what it asked for.
 */
export interface DatasetRowUpdateRequest {
    /**
     * @brief The dataset whose row to correct.
     */
    dataset_code: string;
    /**
     * @brief The table the row is staged in.
     */
    table_name: string;
    /**
     * @brief The row's identity.
     */
    row_id: string;
    /**
     * @brief The columns to change and their new values, as a JSON object.
     *
     * An image column travels as the image's code, because that is how the contents
     * read answers it and how a screen draws it.
     */
    changes: string;
    /**
     * @brief The change reason the store's vocabulary holds for this correction.
     */
    change_reason_code: string;
    /**
     * @brief The commentary the correction carries, which its reason may require.
     */
    change_commentary: string;
}

/**
 * @brief Reports one staged row, or why it could not be read or written.
 */
export interface DatasetRowResponse {
    /**
     * @brief Whether the row was read or written.
     */
    success: boolean;
    /**
     * @brief Why it could not be, when it could not.
     */
    error_message: string;
    /**
     * @brief The table's own columns, as JSON: each one's name, type and kind.
     */
    columns: string;
    /**
     * @brief The row as JSON: its values, its identity, its version, and the
     * provenance its last correction stamped.
     */
    row: string;
}

export const subjects = {
    dataset_row_request: 'dq.v1.ops.dataset_row',
    dataset_row_update_request: 'dq.v1.ops.dataset_row_update',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    dataset_row_request: true,
    dataset_row_update_request: true,
} as const;
