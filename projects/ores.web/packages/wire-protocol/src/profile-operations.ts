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
import { accountContactInformationSchema, accountSchema } from './domain.js';
import { decidedResultSchema } from './operations.js';

/**
 * The profile write path: the account and the contact record a person owns.
 *
 * Each operation is a thin, typed wrapper over one subject. The self writes
 * name no account, because the session names it, so a caller cannot reach
 * another account's record. The administered writes name the account the
 * screen shows, and the server refuses a caller without the permission.
 *
 * A refusal a panel must draw travels as a reply rather than as a thrown
 * error: the self writes and the contact put answer with the shared result,
 * field failures whole. A read that the server did not decide is thrown.
 */

/** The profile fields a write owns, and the reason for it. */
export const profileWriteSchema = z.object({
    fullName: z.string().default(''),
    jobTitle: z.string().default(''),
    /** The id of an uploaded image, or empty for no picture. */
    imageId: z.string().default(''),
    reasonCode: z.string().default(''),
    commentary: z.string().default(''),
    /** The version the screen read; a record saved since is refused as a conflict. */
    expectedVersion: z.string().optional(),
});

export type ProfileWrite = z.infer<typeof profileWriteSchema>;

/** The contact fields a write owns, and the reason for it. */
export const contactWriteSchema = z.object({
    streetLine1: z.string().default(''),
    streetLine2: z.string().default(''),
    city: z.string().default(''),
    state: z.string().default(''),
    countryCode: z.string().default(''),
    postalCode: z.string().default(''),
    phone: z.string().default(''),
    /** The address colleagues use. Not the account's sign-in address. */
    email: z.string().default(''),
    webPage: z.string().default(''),
    reasonCode: z.string().default(''),
    commentary: z.string().default(''),
});

export type ContactWrite = z.infer<typeof contactWriteSchema>;

/**
 * The same contact write with the claim an administrator's panel states.
 *
 * The version is the one the panel read, so a record that moved since the
 * panel was drawn is refused by the store rather than overwritten. A null
 * version says the panel showed no record, which is the claim that no current
 * row exists.
 */
export const claimedContactWriteSchema = contactWriteSchema.extend({
    version: z.int().nonnegative().nullable().default(null),
});

export type ClaimedContactWrite = z.infer<typeof claimedContactWriteSchema>;

/*
 * The same answers as the gateway serves them, in the camelCase the browser reads.
 *
 * The wire replies above translate snake_case on the way in, so parsing their
 * own output would fail; these are the shapes the browser parses instead. The
 * gateway serialises them from the wire replies after the helpers translated them.
 */

/** The self account write's answer: the result, and the account as written. */
export const accountWriteViewSchema = z.object({
    result: decidedResultSchema,
    account: accountSchema.nullable().default(null),
});

export type AccountWriteView = z.infer<typeof accountWriteViewSchema>;

/** The contact write's answer: the result, and the record as written. */
export const contactWriteViewSchema = z.object({
    result: decidedResultSchema,
    contact: accountContactInformationSchema.nullable().default(null),
});

export type ContactWriteView = z.infer<typeof contactWriteViewSchema>;

/** The contact read's answer: the record, or nothing when the account has none. */
export const contactViewSchema = z.object({
    contact: accountContactInformationSchema.nullable().default(null),
});
