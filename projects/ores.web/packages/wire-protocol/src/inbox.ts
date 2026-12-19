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

import { z } from 'zod';
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';
import { timelineEventSchema, type TimelineEvent } from './timeline.js';

const wireNotificationArgumentSchema = z.object({
    name: z.string().default(''),
    value: z.string().default(''),
});

/** One role a request asks for, as a screen draws it. */
export const inboxRequestRoleViewSchema = z.object({
    roleId: z.string().default(''),
    name: z.string().default(''),
    description: z.string().default(''),
});

/**
 * What was decided about a request, as the person who asked reads it.
 *
 * The decider is named by username when the join could read the account, and
 * by account id when it could not.
 */
export const inboxRequestDecisionViewSchema = z.object({
    decisionCode: z.string().default(''),
    decidedBy: z.string().default(''),
    decidedAt: wireTimestampSchema,
    comment: z.string().default(''),
});

/**
 * Where one part of a request stands, as a screen draws it.
 *
 * A request that needs several functions to approve lists one of these for
 * each. `stateCode` is approved or refused once the part has answered, waiting
 * when its turn has come, and later when an earlier part must answer first.
 * `decidedBy` is the account's username when the join could read it.
 */
export const inboxRequestPartViewSchema = z.object({
    code: z.string().default(''),
    name: z.string().default(''),
    answerOrder: z.int().nonnegative().default(0),
    stateCode: z.string().default(''),
    decidedBy: z.string().default(''),
    decidedAt: nullableWireTimestampSchema,
    comment: z.string().default(''),
});

/**
 * One approval request as a screen draws it.
 *
 * `kindCode` and `stateCode` are the server's own codes, and the screen
 * translates them: what a kind is called, and which states are open, are the
 * interface's business and not this module's. `requestedBy` is the account's
 * username when the join could read it and the account's id when it could
 * not, because a plain member may not read the account list.
 */
/**
 * The record a request is about, when it is about one.
 *
 * A trading authorisation names a trade through the trading component's own
 * join, so the request carries no id of its own; the label is the identifier a
 * person recognises, and the id is what the link needs.
 */
export const inboxRequestSubjectSchema = z.object({
    tradeId: z.uuid(),
    tradeVersion: z.int().nonnegative().default(0),
    label: z.string().default(''),
});

/**
 * What a curve publish request authorises, joined from the market data
 * component's own read.
 *
 * A publish request is about a curve, a party and an as-of, and the request
 * header names none of them: the subject lives in the market data component's
 * detail row, keyed by the request's id. The queue and the request page read it
 * there, so a kind's subject is the component's answer and not a copy of it in
 * the generic inbox.
 */
export const inboxPublishedSubjectSchema = z.object({
    publish_id: z.string().default(''),
    curve: z.string().default(''),
    party: z.string().default(''),
    party_id: z.string().default(''),
    series_id: z.string().default(''),
    as_of: wireTimestampSchema,
    point_count: z.int().nonnegative().default(0),
    state_code: z.string().default(''),
    published_at: nullableWireTimestampSchema,
});

/**
 * What a cut-authorisation request authorises, joined from the reporting
 * component's own reads.
 *
 * The counts are the detail row's, taken when the body was frozen, so a decider
 * reads the size of the population the take fixed rather than the store's size
 * today. The state and the label are derived by the reporting service and stored
 * nowhere, so the request page draws the same words the cut's own page draws.
 *
 * It is declared before the request view that carries it, because a `const` is in
 * its temporal dead zone until its own statement runs.
 */
export const inboxCutSubjectSchema = z.object({
    cut_id: z.string().default(''),
    label: z.string().default(''),
    kind_code: z.string().default(''),
    kind_name: z.string().default(''),
    timepoint: wireTimestampSchema,
    timepoint_timezone: z.string().default(''),
    scope_code: z.string().default(''),
    business_centre_code: z.string().default(''),
    state: z.string().default(''),
    deal_count: z.int().nonnegative().default(0),
    market_data_set_count: z.int().nonnegative().default(0),
    gap_count: z.int().nonnegative().default(0),
    applied_by: z.string().default(''),
    applied_at: nullableWireTimestampSchema,
});

/**
 * The party fixing a request is about: the fixing a statement states, or the
 * fixing a withdrawal asks to take out of force.
 *
 * The value is the party's and reaches its trades alone. The platform's value of
 * the same day stands beside it, null where the platform holds none, with what
 * the day reads for the party now, so a decider sees what an approval replaces or
 * what a withdrawal leaves.
 */
export const inboxFixingSubjectSchema = z.object({
    fixing_request_id: z.string().default(''),
    party_id: z.string().default(''),
    party: z.string().default(''),
    oresmd_uri: z.string().default(''),
    asset_class: z.string().default(''),
    fixing_date: z.string().default(''),
    value: z.string().default(''),
    reason_code: z.string().default(''),
    explanation: z.string().default(''),
    stated_by: z.string().default(''),
    state: z.string().default(''),
    platform_value: z.string().nullable().default(null),
    reads_value: z.string().nullable().default(null),
    reads_source: z.enum(['party', 'platform']).nullable().default(null),
    withdrawal_reason_code: z.string().nullable().default(null),
    withdrawal_explanation: z.string().nullable().default(null),
});

export const inboxRequestViewSchema = z.object({
    id: z.string().default(''),
    version: z.int().nonnegative().default(0),
    kindCode: z.string().default(''),
    stateCode: z.string().default(''),
    /**
     * The rule that closed this request without a person, or empty when a person
     * decided it or nobody has yet.
     *
     * `deployment`, `system_tenant` and `every_request` are the three rules. The
     * screen says which, so an auto-approved act never reads as one somebody
     * signed, and a person reading the queue knows why it is already answered.
     */
    autoApprovalCode: z.string().default(''),
    requestedBy: z.string().default(''),
    requestedAt: wireTimestampSchema,
    reason: z.string().default(''),
    expiresAt: nullableWireTimestampSchema,
    roles: z.array(inboxRequestRoleViewSchema).default([]),
    decision: inboxRequestDecisionViewSchema.nullable().default(null),
    // The parts are read for one request, not for a page, so a list draws none.
    parts: z.array(inboxRequestPartViewSchema).default([]),
    /** The trades this request asks about; empty for a kind that names none. */
    subjects: z.array(inboxRequestSubjectSchema).default([]),
    /**
     * The curve publish this request authorises, for that kind only.
     *
     * Null for every other kind, for a publish request whose subject the reader
     * may not read, and for a request the market data component has no record of.
     */
    publishedSubject: inboxPublishedSubjectSchema.nullable().optional(),
    /**
     * Why a publish request carries no subject: `refused` is a read this reader
     * may not make, and `missing` is a read that came back and found no set. The
     * two are different facts and the screen says each in its own words.
     */
    publishedSubjectState: z.enum(['refused', 'missing']).optional(),
    /**
     * The cut a cut-authorisation request authorises, joined from the reporting
     * component's own read.
     *
     * A cut's authorisation is about one frozen body, and the request header
     * names neither the body nor the occasion: the subject lives in the
     * reporting component's detail row, keyed by the request's id, and the cut
     * itself holds the label, the kind, the instant, the scope and the counts of
     * the parts the decider is asked to sign.
     */
    cutSubject: inboxCutSubjectSchema.nullable().optional(),
    /** Why a cut request carries no subject: the same two facts as a publish's. */
    cutSubjectState: z.enum(['refused', 'missing']).optional(),
    /** The party fixing a statement or a withdrawal is about, for those kinds only. */
    fixingSubject: inboxFixingSubjectSchema.nullable().optional(),
    /** Why such a request carries no subject: the same two facts as a publish's. */
    fixingSubjectState: z.enum(['refused', 'missing']).optional(),
});

/**
 * One notification as the bell draws it.
 *
 * The message is a key and the values its wording names, not prose: the
 * interface renders it in the reader's language. An empty `readAt` is what
 * makes it unread.
 */
export const inboxNotificationViewSchema = z.object({
    id: z.string().default(''),
    kindCode: z.string().default(''),
    messageKey: z.string().default(''),
    raisedBy: z.string().default(''),
    raisedAt: wireTimestampSchema,
    linkRoute: z.string().default(''),
    linkId: z.string().default(''),
    arguments: z.array(wireNotificationArgumentSchema).default([]),
    readAt: nullableWireTimestampSchema,
    count: z.int().nonnegative().default(1),
    ids: z.array(z.string()).default([]),
});

/** One page of anything, with the size of the whole so a screen can page. */
export interface InboxPage<Item> {
    readonly items: readonly Item[];
    readonly total: number;
}

/**
 * The queue: what is waiting, and what was answered and is still in view.
 *
 * An answered request leaves the open list the moment it is answered, so the
 * notice that links back to what happened would open a request the queue no
 * longer holds. The answered tail is the server's, bounded by the installation's
 * window, and is not part of `total`: nobody acts on it.
 */
export interface InboxRequestQueue {
    readonly items: readonly InboxRequestView[];
    readonly total: number;
    readonly answered: readonly InboxRequestView[];
}

/** The page a screen parses, built from the item schema it holds. */
export function inboxPageSchema<Item extends z.ZodType>(item: Item) {
    return z.object({
        items: z.array(item).default([]),
        total: z.int().nonnegative().default(0),
    });
}

export const inboxRequestPageSchema = inboxPageSchema(inboxRequestViewSchema);
export const inboxNotificationPageSchema = inboxPageSchema(inboxNotificationViewSchema);

/** The queue a screen parses: the open page, its size, and the answered tail. */
export const inboxRequestQueueSchema = z.object({
    items: z.array(inboxRequestViewSchema).default([]),
    total: z.int().nonnegative().default(0),
    answered: z.array(inboxRequestViewSchema).default([]),
});
export const inboxStoryEventSchema = timelineEventSchema;

/** One request's whole story, newest first. */
export const inboxRequestStorySchema = z.object({
    requestId: z.string().default(''),
    events: z.array(inboxStoryEventSchema).default([]),
});
export type InboxStoryEvent = TimelineEvent;
export type InboxRequestStory = z.infer<typeof inboxRequestStorySchema>;
export type InboxRequestPartView = z.infer<typeof inboxRequestPartViewSchema>;
export type InboxRequestView = z.infer<typeof inboxRequestViewSchema>;
export type InboxNotificationView = z.infer<typeof inboxNotificationViewSchema>;
