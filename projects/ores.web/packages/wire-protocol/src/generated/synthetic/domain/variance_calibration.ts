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
 * Template: domain_types.ts.mustache
 * To modify, update the template and regenerate.
 */
/**
 * The variance calibration wire shape.
 *
 * Field names are the C++ member names, because they are the keys the codec
 * writes. Renaming them breaks the wire silently, so they are not renamed.
 *
 * See the sibling protocol module for the messages that carry this type.
 */
export interface VarianceCalibration {
    version: number;
    tenant_id: string;
    id: string;
    party_id: string;
    base_currency_code: string;
    quote_currency_code: string;
    input_id: string | null;
    method: string;
    method_version: number;
    alpha: number | null;
    gamma: number | null;
    beta: number | null;
    persistence: number | null;
    long_run_persistence: number | null;
    long_run_reaction: number | null;
    long_run_variance: number | null;
    starting_variance_ratio: number | null;
    starting_level_ratio: number | null;
    log_likelihood: number | null;
    returns_used: number;
    starts: number;
    starts_agreed: boolean;
    state: string;
    state_reason: string;
    modified_by: string;
    performed_by: string;
    change_reason_code: string;
    change_commentary: string;
    recorded_at: string;
}
