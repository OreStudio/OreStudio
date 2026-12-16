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
export interface CompositeMemberRun {
    member_role: string;
    definition_id: string;
    definition_name: string;
    mode: string;
    app_version_id: string;
    engine_version: string;
    cut_id: string;
    report_instance_id: string;
}

export interface ResolveMembersRequest {
    report_instance_id: string;
    tenant_id: string;
    correlation_id: string;
    definition_id: string;
}

export interface CompositeMembersResult {
    success: boolean;
    message: string;
    members: CompositeMemberRun[];
}

export interface LaunchMembersRequest {
    report_instance_id: string;
    tenant_id: string;
    correlation_id: string;
    kind: string;
    members: CompositeMemberRun[];
}

export interface AwaitMembersRequest {
    report_instance_id: string;
    tenant_id: string;
    correlation_id: string;
    members: CompositeMemberRun[];
}

export interface CombineMembersRequest {
    report_instance_id: string;
    tenant_id: string;
    correlation_id: string;
    definition_id: string;
    members: CompositeMemberRun[];
}

export const subjects = {
    resolve_members_request: 'reporting.v1.ops.resolve_members',
    launch_members_request: 'reporting.v1.ops.launch_members',
    await_members_request: 'reporting.v1.ops.await_members',
    combine_members_request: 'reporting.v1.ops.combine_members',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    resolve_members_request: true,
    launch_members_request: true,
    await_members_request: true,
    combine_members_request: true,
} as const;
