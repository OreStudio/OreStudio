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
 *
 */

/*
 * A timeline is one subject's whole story in one stream: every row any
 * component wrote for it, newest first, whether the row was a field change or
 * an act that changed no field.
 *
 * The shape is not a person's, and it is not a request's. A person and a
 * request are two subjects of the same stream, and the difference between them
 * is the producer that fills it, not the stream. So the entry model lives here
 * rather than beside either of them: a second copy would drift, and a screen
 * would then have to know which copy it was reading.
 *
 * Two things make the stream honest about itself. An entry names the row it
 * came from, so a screen can pair the entries of one entity and diff them. And
 * the stream carries its own gaps: a source that has no read, or that refused
 * this caller, is stated as a gap rather than left out, because a story that
 * quietly omits a chapter reads as though the chapter never happened.
 */

import { z } from 'zod';
import { wireTimestampSchema, type WireTimestamp } from './time.js';

/** One field of one entry in a timeline, as a screen draws it. */
export const timelineFieldSchema = z.object({
    name: z.string().default(''),
    value: z.string().default(''),
});

export type TimelineField = z.infer<typeof timelineFieldSchema>;

/**
 * One thing that happened to a subject, drawn as a row of its stream.
 *
 * `entityType` and `entityId` name the row the entry came from, so the screen
 * can pair consecutive entries of the same entity and diff them. `kind` is what
 * the entry is, already decided: raising a record, changing it, asking for a
 * role, granting one, signing in. The screen names and tints from it rather
 * than working it out again.
 */
export const timelineEventSchema = z.object({
    entityType: z.string().default(''),
    entityId: z.string().default(''),
    kind: z.string().default(''),
    at: wireTimestampSchema,
    actor: z.string().default(''),
    version: z.int().nonnegative().default(0),
    reasonCode: z.string().default(''),
    commentary: z.string().default(''),
    fields: z.array(timelineFieldSchema).default([]),
});

export type TimelineEvent = z.infer<typeof timelineEventSchema>;

/**
 * A source the stream could not draw from, and why.
 *
 * A gap is part of the answer rather than a failure of it. A source this caller
 * may not read, a record with no history provider, a window that has aged out: each
 * is a fact about what the product can say, and a reader who is not told it
 * will read the stream as complete.
 */
export const timelineGapSchema = z.object({
    entity: z.string().default(''),
    reason: z.string().default(''),
});

/** One subject's story: what happened, and what the stream cannot show. */
export const timelineSchema = z.object({
    subject: z.string().default(''),
    id: z.string().default(''),
    events: z.array(timelineEventSchema).default([]),
    gaps: z.array(timelineGapSchema).default([]),
});

export type Timeline = z.infer<typeof timelineSchema>;

/**
 * How late in a second an entry of each kind lands.
 *
 * The timestamps on the wire carry whole seconds, and a record is raised,
 * changed, asked for and told about inside one of them. Ties are therefore the
 * common case rather than the exception, and the order among them is chosen to
 * read as the order the acts happened in: a request is raised, its roles are
 * recorded, notices go out, an answer is given, the role is applied. A person
 * signs in or out at the top of their own second, because the sign-in is what
 * the rest of the second is done under.
 */
const KIND_RANK: Readonly<Record<string, number>> = {
    raised: 10,
    changed: 20,
    asked: 30,
    told: 40,
    decided: 50,
    granted: 60,
    signed_in: 70,
    closed: 80,
    sign_in_failed: 70,
    signed_out: 70,
    refreshed: 70,
    noticed: 70,
};

/** Newest first, and within one second, the later act first. */
export function orderTimeline(events: readonly TimelineEvent[]): TimelineEvent[] {
    return [...events].sort((left, right) => {
        if (left.at !== right.at) return left.at < right.at ? 1 : -1;
        const rank = (KIND_RANK[right.kind] ?? 0) - (KIND_RANK[left.kind] ?? 0);
        if (rank !== 0) return rank;
        if (left.entityId !== right.entityId) return left.entityId < right.entityId ? -1 : 1;
        return right.version - left.version;
    });
}

/**
 * The field names the history layer stamps on every version.
 *
 * They are provenance rather than the record's own state, so a screen shows
 * them as the entry's own facts and keeps them out of the value diff. The names
 * are constants on the server side and travel as ordinary fields.
 */
export const TIMELINE_PROVENANCE_FIELDS: ReadonlySet<string> = new Set([
    'Modified By',
    'Performed By',
    'Change Reason Code',
    'Change Commentary',
    'Recorded At',
]);
const REASON_CODE_FIELD = 'Change Reason Code';
const COMMENTARY_FIELD = 'Change Commentary';

/** One field's value, or the empty string when the version does not carry it. */
export function fieldValue(fields: readonly TimelineField[], name: string): string {
    return fields.find((field) => field.name === name)?.value ?? '';
}

/**
 * The entries one versioned record's history makes.
 *
 * Every record counts its versions from its own first one, and the history
 * numbers them newest first, so the version number goes on the entry as it
 * arrived. The reason and the commentary are stamped on the version as fields,
 * which is why they are read back out of them here.
 */
export function recordEvents(
    entityType: string,
    entityId: string,
    versions: readonly {
        readonly version: number;
        readonly modifiedBy: string;
        readonly recordedAt: WireTimestamp;
        readonly fields: readonly TimelineField[];
    }[],
): readonly TimelineEvent[] {
    return versions.map((version) => ({
        entityType,
        entityId,
        kind: version.version === 1 ? 'raised' : 'changed',
        at: version.recordedAt,
        actor: version.modifiedBy,
        version: version.version,
        reasonCode: fieldValue(version.fields, REASON_CODE_FIELD),
        commentary: fieldValue(version.fields, COMMENTARY_FIELD),
        fields: [...version.fields],
    }));
}
