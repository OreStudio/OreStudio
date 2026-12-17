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
 * The IR curve generation config wire shape.
 *
 * Field names are the C++ member names, because they are the keys the codec
 * writes. Renaming them breaks the wire silently, so they are not renamed.
 *
 * See the sibling protocol module for the messages that carry this type.
 */
export interface IrCurveGenerationConfig {
    version: number;
    tenant_id: string;
    id: string;
    party_id: string;
    config_id: string;
    currency_code: string;
    index_family: string;
    tenor: string;
    role: string;
    process_type: string;
    ticks_per_hour: number;
    enabled: boolean;
    auto_start: boolean;
    price_source: string;
    rate_source: string;
    derived_spread_basis_points: number;
    derived_spread_source: string;
    xccy_basis_basis_points: number;
    xccy_basis_source: string;
    description: string;
    fixed_leg_payment_frequency_code: string;
    source_name: string;
    folder_id: string | null;
    asset_class_code: string;
    arrival_mode: string;
    branching_ratio: number;
    decay: number;
    sensitivity: number;
    modified_by: string;
    performed_by: string;
    change_reason_code: string;
    change_commentary: string;
    recorded_at: string;
}
