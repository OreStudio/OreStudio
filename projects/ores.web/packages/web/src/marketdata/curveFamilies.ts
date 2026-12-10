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

import type { CurveFamilyMember, PublishedCurveSet } from '../api/client.js';

/** What a member's last build and publish left, in one word the screen colours. */
export type MemberState = 'published' | 'candidate' | 'failed' | 'blocked' | 'never';

export function memberStateOf(member: CurveFamilyMember): MemberState {
    if (member.blocked_by !== '') return 'blocked';
    if (member.candidate_failure !== '') return 'failed';
    if (member.published_as_of !== null) {
        const candidateIsNewer =
            member.candidate_as_of !== null && member.candidate_as_of > member.published_as_of;
        return candidateIsNewer ? 'candidate' : 'published';
    }
    if (member.candidate_as_of !== null) return 'candidate';
    return 'never';
}

/** The members of the family an anchor names: the anchor, then its projections by tenor. */
export function membersOf(
    members: readonly CurveFamilyMember[],
    anchorId: string,
): readonly CurveFamilyMember[] {
    const anchor = members.filter((m) => m.config_id === anchorId);
    const projections = members
        .filter((m) => m.discount_config_id === anchorId)
        .sort((a, b) => tenorDays(a.index_tenor) - tenorDays(b.index_tenor));
    return [...anchor, ...projections];
}

/** The projections of the currency that could join the family an anchor names. */
export function addableSources(
    members: readonly CurveFamilyMember[],
    anchorId: string,
): readonly CurveFamilyMember[] {
    return members.filter(
        (m) => m.curve_family_role === 'PROJECTION' && m.discount_config_id !== anchorId,
    );
}

/**
 * The length of a tenor such as `1W` or `6M`, in days, for ordering only. A
 * tenor the screen cannot read sorts last, in its own order.
 */
export function tenorDays(tenor: string): number {
    const match = /^(\d+)([DWMY])$/.exec(tenor.toUpperCase());
    if (match === null) return tenor === '' ? -1 : Number.MAX_SAFE_INTEGER;
    const count = Number(match[1]);
    const unit = { D: 1, W: 7, M: 30, Y: 365 }[match[2] as 'D' | 'W' | 'M' | 'Y'];
    return count * unit;
}

/**
 * The grid of one family: one row per pillar any member publishes, in tenor
 * order, and one cell per member. A member that publishes no point at a pillar
 * has an empty cell; nothing is interpolated from its neighbours.
 */
export function familyGrid(sets: readonly (PublishedCurveSet | undefined)[]): {
    readonly pillars: readonly string[];
    readonly cells: readonly (readonly string[])[];
} {
    const pillars = [
        ...new Set(sets.flatMap((set) => (set?.points ?? []).map((p) => p.pillar))),
    ].sort((a, b) => tenorDays(a) - tenorDays(b));
    const cells = pillars.map((pillar) =>
        sets.map((set) => set?.points.find((p) => p.pillar === pillar)?.value ?? ''),
    );
    return { pillars, cells };
}
