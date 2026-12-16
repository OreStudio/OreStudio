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
import type { ReportMember } from '../domain/report_member.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface ReportMemberKey {
    composite_definition_id: string;
    member_definition_id: string;
}

export interface ReportMemberWrite {
    composite_definition_id: string;
    member_definition_id: string;
    member_role: string;
    mode: string;
    maximum_age_seconds: number;
}

export interface ReportMemberChange {
    write: ReportMemberWrite;
    precondition: Precondition;
}

export interface ReportMemberRemoval {
    key: ReportMemberKey;
    precondition: Precondition;
}

export interface ReportMemberLookup {
    key: ReportMemberKey;
    report_member: ReportMember | null;
}

export interface ReportMembersFilter {
    composite_definition_id: string | null;
    composite_definition_id_one_of: string[] | null;
}

export interface ListReportMembersRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: ReportMembersFilter | null;
}

export interface ListReportMembersResponse {
    result: Result;
    report_members: ReportMember[];
    total: number;
}

export interface GetReportMemberRequest {
    key: ReportMemberKey;
}

export interface GetReportMemberResponse {
    result: Result;
    report_member: ReportMember | null;
}

export interface GetManyReportMembersRequest {
    keys: ReportMemberKey[];
}

export interface GetManyReportMembersResponse {
    result: Result;
    entries: ReportMemberLookup[];
}

export interface PutReportMemberRequest {
    change: ReportMemberChange;
    intent: ChangeIntent;
}

export interface PutReportMemberResponse {
    result: Result;
    report_member: ReportMember | null;
}

export interface PutManyReportMembersRequest {
    changes: ReportMemberChange[];
    intent: ChangeIntent;
}

export interface PutManyReportMembersResponse {
    result: Result;
    report_members: ReportMember[];
}

export interface DeleteReportMemberRequest {
    removal: ReportMemberRemoval;
    intent: ChangeIntent;
}

export interface DeleteReportMemberResponse {
    result: Result;
}

export interface DeleteManyReportMembersRequest {
    removals: ReportMemberRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyReportMembersResponse {
    result: Result;
}

export interface ListByCompositeDefinitionIdReportMembersRequest {
    composite_definition_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: ReportMembersFilter | null;
}

export interface ListByCompositeDefinitionIdReportMembersResponse {
    result: Result;
    report_members: ReportMember[];
    total: number;
}

export const subjects = {
    list_report_members_request: 'reporting.v1.report_members.list',
    get_report_member_request: 'reporting.v1.report_members.get',
    get_many_report_members_request: 'reporting.v1.report_members.get_many',
    put_report_member_request: 'reporting.v1.report_members.put',
    put_many_report_members_request: 'reporting.v1.report_members.put_many',
    delete_report_member_request: 'reporting.v1.report_members.delete',
    delete_many_report_members_request: 'reporting.v1.report_members.delete_many',
    list_by_composite_definition_id_report_members_request:
        'reporting.v1.report_members.list_by_composite_definition_id',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_report_members_request: true,
    get_report_member_request: true,
    get_many_report_members_request: true,
    put_report_member_request: true,
    put_many_report_members_request: true,
    delete_report_member_request: true,
    delete_many_report_members_request: true,
    list_by_composite_definition_id_report_members_request: true,
} as const;
