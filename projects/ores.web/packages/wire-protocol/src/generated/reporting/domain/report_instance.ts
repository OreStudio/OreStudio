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
 * The report instance wire shape.
 *
 * Field names are the C++ member names, because they are the keys the codec
 * writes. Renaming them breaks the wire silently, so they are not renamed.
 *
 * See the sibling protocol module for the messages that carry this type.
 */
export interface ReportInstance {
    version: number;
    tenant_id: string;
    id: string;
    name: string;
    description: string;
    party_id: string;
    definition_id: string;
    kind: string;
    run_grant_id: string | null;
    fsm_state_id: string | null;
    trigger_id: string;
    output_message: string;
    output_storage_key: string;
    started_at: string | null;
    completed_at: string | null;
    priced_at: string | null;
    price_note: string;
    engine_settings_id: string | null;
    engine_settings_version: number | null;
    cut_id: string | null;
    cut_label: string | null;
    cut_kind_code: string | null;
    cut_timepoint: string | null;
    app_version_id: string | null;
    device: string | null;
    parent_instance_id: string | null;
    member_role: string | null;
    modified_by: string;
    performed_by: string;
    change_reason_code: string;
    change_commentary: string;
    recorded_at: string;
}
