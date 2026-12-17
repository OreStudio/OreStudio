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
 * The book change wire shape.
 *
 * Field names are the C++ member names, because they are the keys the codec
 * writes. Renaming them breaks the wire silently, so they are not renamed.
 *
 * See the sibling protocol module for the messages that carry this type.
 */
export interface BookChange {
    version: number;
    tenant_id: string;
    id: string;
    request_id: string;
    line_no: number;
    operation: string;
    base_version: number;
    applied: boolean;
    entity_id: string;
    party_id: string;
    name: string;
    description: string;
    parent_portfolio_id: string;
    owner_unit_id: string | null;
    functional_currency: string;
    gl_account_ref: string;
    cost_center: string;
    book_status: string;
    regulatory_book_type: string;
    book_purpose_type: string;
    ledger_feed_type: string;
    valuation_route: string;
    is_sweepable: boolean;
    restricts_product_types: boolean;
    rates_centre_code: string;
    sandbox_id: string | null;
    modified_by: string;
    performed_by: string;
    change_reason_code: string;
    change_commentary: string;
    recorded_at: string;
}
