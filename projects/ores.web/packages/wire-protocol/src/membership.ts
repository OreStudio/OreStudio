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

/**
 * The membership read path: the parties the caller's own account works in.
 *
 * The association read answers with a party identifier and nothing on the
 * browser's path turns one into a name, so the server names them here. The
 * request names no account, because the session names it, so the read cannot
 * answer about anybody else and it needs no permission.
 */

/** One party the caller works in, as the member's own screen reads it. */
export const myPartySchema = z.object({
    partyId: z.string(),
    /** The party's registered name. Empty when the server cannot name it. */
    name: z.string(),
    shortCode: z.string(),
    partyCategory: z.string(),
    businessCenterCode: z.string(),
});

export type MyParty = z.infer<typeof myPartySchema>;

export const myPartiesSchema = z.object({
    /** The party quick sign-in uses, or empty when the account stores none. */
    defaultPartyId: z.string(),
    parties: z.array(myPartySchema),
});

export type MyParties = z.infer<typeof myPartiesSchema>;

/** The reporting-line write, as the gateway takes it from the browser. */
export const reportingLineRequestSchema = z.object({
    /** The manager's account id, or empty to clear the line. */
    reportsToAccountId: z.string(),
    /** The account version the screen read, or empty for no precondition. */
    expectedVersion: z.string().default(''),
    reasonCode: z.string().default(''),
    commentary: z.string().default(''),
});

export type ReportingLineWrite = z.infer<typeof reportingLineRequestSchema>;

/** One account in a reporting shape, as the screen reads it. */
export const reportingTreeNodeSchema = z.object({
    accountId: z.string(),
    username: z.string(),
    fullName: z.string(),
    jobTitle: z.string(),
    /** =user= for a person, otherwise the kind of service account. */
    accountType: z.string(),
    /** The picture's id, or null: a reader draws the person without reading the account. */
    imageId: z.string().nullable(),
    /** The manager, or null when the account is a root or the manager is out of view. */
    reportsToAccountId: z.string().nullable(),
    /** Whether the person has a manager the reader may not see, which is not the same as none. */
    reportsOutsideScope: z.boolean(),
    /** Managers between this account and a root, or -1 when it reaches none. */
    depth: z.int(),
    directReports: z.int(),
    /** The parties in the answer that this person works in. */
    partyIds: z.array(z.string()),
});

/** One party the shape is drawn under. */
export const reportingTreePartySchema = z.object({
    partyId: z.string(),
    name: z.string(),
    shortCode: z.string(),
    /** The party above this one when it is in the answer too, or null. */
    parentPartyId: z.string().nullable(),
});

export const reportingTreeSchema = z.object({
    /** How many accounts reach no root, so the screen can state the gap. */
    unrooted: z.int(),
    nodes: z.array(reportingTreeNodeSchema),
    parties: z.array(reportingTreePartySchema),
});

export type ReportingTree = z.infer<typeof reportingTreeSchema>;
export type ReportingTreeNode = z.infer<typeof reportingTreeNodeSchema>;
export type ReportingTreeParty = z.infer<typeof reportingTreePartySchema>;
