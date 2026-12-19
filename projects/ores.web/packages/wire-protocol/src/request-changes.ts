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
 * What a request proposes, and what running it again says, for any kind.
 *
 * The web draws every kind of request with the same screens, so a kind answers
 * in one shape. A line names the operation, the thing it is about, and each
 * field beside the value it would replace. The kind decides where the lines are
 * kept: a book change keeps typed lines of its own, and a role request keeps
 * the roles it asks for. A kind this module does not know has no lines, which a
 * screen draws as a request with nothing to show.
 */

/** One field of a line beside the value it would replace. */
export interface RequestFieldChange {
    readonly name: string;
    readonly before: string;
    readonly after: string;
    readonly changed: boolean;
}

/** One line of a request, as a decider reads it. */
export interface RequestChange {
    readonly lineNo: number;
    /** put, delete or grant: what the line does to its subject. */
    readonly operation: string;
    readonly subjectId: string;
    /** The version of the subject the maker read; zero for a new one. */
    readonly baseVersion: number;
    readonly applied: boolean;
    readonly fields: readonly RequestFieldChange[];
}

/** What running one line through the real write again said. */
export interface RequestCheck {
    readonly lineNo: number;
    readonly operation: string;
    readonly subjectId: string;
    /** Empty when the write would stand. */
    readonly refusal: string;
}

export interface RequestChecks {
    readonly lines: readonly RequestCheck[];
    /** The parts the policy needs for the lines as they stand now. */
    readonly partCodes: readonly string[];
}

/*
 * What the gateway answers the browser with, parsed by the schemas below. The
 * interfaces above are the shapes the functions return, and these are the same
 * shapes as the browser reads them.
 */

const requestFieldChangeViewSchema = z.object({
    name: z.string(),
    before: z.string().default(''),
    after: z.string().default(''),
    changed: z.boolean().default(false),
});

export const requestChangesViewSchema = z.object({
    requestId: z.string(),
    kindCode: z.string().default(''),
    changes: z
        .array(
            z.object({
                lineNo: z.int().nonnegative(),
                operation: z.string(),
                subjectId: z.string().default(''),
                baseVersion: z.int().nonnegative().default(0),
                applied: z.boolean().default(false),
                fields: z.array(requestFieldChangeViewSchema).default([]),
            }),
        )
        .default([]),
});

const requestCheckViewSchema = z.object({
    lineNo: z.int().nonnegative(),
    operation: z.string(),
    subjectId: z.string().default(''),
    refusal: z.string().default(''),
});

export const requestChecksViewSchema = z.object({
    requestId: z.string(),
    lines: z.array(requestCheckViewSchema).default([]),
    partCodes: z.array(z.string()).default([]),
});

export const bookPreviewViewSchema = z.object({
    lines: z
        .array(
            requestCheckViewSchema.extend({
                columns: z.array(z.string()).default([]),
                partCodes: z.array(z.string()).default([]),
            }),
        )
        .default([]),
    partCodes: z.array(z.string()).default([]),
});

export const bookRaiseViewSchema = bookPreviewViewSchema.extend({
    requestId: z.string().nullable().default(null),
    refusalCode: z.string().default(''),
    refusalMessage: z.string().default(''),
});

/**
 * One book as the maker states it: the columns the person edits, and the
 * version they read.
 *
 * A base version of zero says the book is new.
 */
export interface BookLineInput {
    readonly operation: 'put' | 'delete';
    readonly entityId: string;
    readonly baseVersion: number;
    readonly partyId: string;
    readonly name: string;
    readonly description: string;
    readonly parentPortfolioId: string;
    readonly ownerUnitId: string | null;
    readonly functionalCurrency: string;
    readonly glAccountRef: string;
    readonly costCenter: string;
    readonly bookStatus: string;
    readonly regulatoryBookType: string;
    readonly bookPurposeType: string;
    readonly ledgerFeedType: string;
    readonly valuationRoute: string;
    readonly isSweepable: boolean;
    readonly restrictsProductTypes: boolean;
    readonly ratesCentreCode: string;
    readonly sandboxId: string | null;
}

/**
 * One portfolio as the maker states it: the columns the person edits, and the
 * version they read.
 *
 * A base version of zero says the portfolio is new.
 */
export interface PortfolioLineInput {
    readonly operation: 'put' | 'delete';
    readonly entityId: string;
    readonly baseVersion: number;
    readonly partyId: string;
    readonly name: string;
    readonly description: string;
    readonly parentPortfolioId: string | null;
    readonly ownerUnitId: string | null;
    readonly purposeType: string;
    readonly aggregationCcy: string;
    readonly isVirtual: boolean;
    readonly status: string;
    readonly sandboxId: string | null;
}

/** The answer to a preview of book changes. */
export interface BookPreview {
    readonly lines: readonly (RequestCheck & {
        readonly columns: readonly string[];
        /** The parts the policy names for this line alone. */
        readonly partCodes: readonly string[];
    })[];
    readonly partCodes: readonly string[];
}

/** The answer to a raise of book changes. */
export interface BookRaise extends BookPreview {
    /** Set when the request was raised. */
    readonly requestId: string | null;
    /** Why nothing was raised, when it was not. */
    readonly refusalCode: string;
    readonly refusalMessage: string;
}
