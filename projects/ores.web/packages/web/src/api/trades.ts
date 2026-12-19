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
import { request } from './transport.js';

/**
 * The blotter's trade list.
 *
 * The gateway reads the trade summary read model and enriches each page, so this
 * module states only the HTTP path the screen calls and the shape it parses.
 * A field name is the C++ member name, because that is the key the server
 * serialises.
 */

/** The fields the server can order the read model by. */
export const TRADE_SORTS = ['trade_date', 'instrument_type', 'status', 'row_kind'] as const;

/** One row of the list: a trade or a structure, and what the page adds to it. */
export interface TradeRow {
    readonly id: string;
    readonly row_kind: string;
    readonly party_id: string;
    readonly counterparty_id: string | null;
    readonly book_id: string | null;
    readonly instrument_type: string;
    readonly status: string | null;
    readonly authorisation_status: string;
    readonly trade_date: string | null;
    readonly trade_count: number;
    readonly search_text: string;
    readonly identifier: string;
    readonly counterparty_name: string;
    readonly book_name: string;
    readonly version: number | null;
    readonly external_version: number | null;
}

/** The filters one page is read with, in the words the screen uses. */
export interface TradePageQuery {
    readonly offset: number;
    readonly limit: number;
    readonly search: string;
    readonly sort: string;
    readonly descending: boolean;
    readonly status: string;
    readonly type: string;
}

/** One identifier a trade carries. */
export interface TradeIdentifier {
    readonly id: string;
    readonly trade_id: string;
    readonly id_type: string;
    readonly id_value: string;
    readonly issuing_party_id: string | null;
    readonly version: number;
}

/** One party role the trade was written with. */
export interface TradePartyRole {
    readonly trade_id: string;
    readonly party_id: string;
    readonly role_type: string;
    readonly version: number;
}

/** The trade's booking terms. */
export interface TradeBooking {
    readonly trade_id: string;
    readonly trade_date: string | null;
    readonly execution_timestamp: string | null;
    readonly version: number;
}

/** One link, seen from the trade the page is on. */
export interface TradeLink {
    readonly from_trade_id: string;
    readonly to_trade_id: string;
    readonly link_type: string;
    /** The identifier of the trade at the other end, or empty when it has none. */
    readonly other_label: string;
}

/** The structure a trade is a leg of, with the role it takes there. */
export interface TradeStructure {
    readonly structure_id: string;
    /** The reference the structure is known by, or empty when it has none. */
    readonly reference: string;
    readonly role: string;
    readonly sequence_number: number;
    /** The version of the membership, which is the record its history holds. */
    readonly version: number;
}

/** One version of the trade, newest first. */
export interface TradeVersion {
    readonly version: number;
}

/** One trade, as its page reads it. */
export interface TradePageRecord {
    readonly trade: TradeRow;
    /** Whether the trade's type is routed to an instrument table at all. */
    readonly routed: boolean;
    /** Whether the read of those terms was refused, so the tab can say so. */
    readonly refused: boolean;
    /** The row of the table the trade's type routes to; null when the table has no row. */
    readonly terms: Readonly<Record<string, unknown>> | null;
    /** Every other row the trade's instrument holds, such as its legs, one array per table. */
    readonly parts: Readonly<Record<string, readonly Readonly<Record<string, unknown>>[]>>;
    readonly identifiers: readonly TradeIdentifier[];
    readonly roles: readonly TradePartyRole[];
    readonly booking: TradeBooking | null;
    readonly links: { readonly from: readonly TradeLink[]; readonly to: readonly TradeLink[] };
    /** The structure this trade is a leg of, when it is one. */
    readonly structures: readonly TradeStructure[];
    readonly history: readonly TradeVersion[];
}

/** One page of trades and the total the filter matches. */
export interface TradePage {
    readonly rows: readonly TradeRow[];
    readonly total: number;
}

const tradeRowSchema: z.ZodType<TradeRow> = z.object({
    id: z.string(),
    row_kind: z.string(),
    party_id: z.string(),
    counterparty_id: z.string().nullable(),
    book_id: z.string().nullable(),
    instrument_type: z.string(),
    status: z.string().nullable(),
    authorisation_status: z.string(),
    trade_date: z.string().nullable(),
    trade_count: z.coerce.number().int(),
    search_text: z.string().default(''),
    identifier: z.string().default(''),
    counterparty_name: z.string().default(''),
    book_name: z.string().default(''),
    version: z.coerce.number().int().nullable().default(null),
    external_version: z.coerce.number().int().nullable().default(null),
});

const tradePageRecordSchema = z.object({
    trade: tradeRowSchema,
    routed: z.boolean().default(false),
    refused: z.boolean().default(false),
    terms: z.looseObject({}).nullable().default(null),
    parts: z.record(z.string(), z.array(z.looseObject({}))).default({}),
    identifiers: z.array(
        z.looseObject({
            id: z.string().default(''),
            trade_id: z.string().default(''),
            id_type: z.string().default(''),
            id_value: z.string().default(''),
            // The domain allows an identifier no party issues, so the read answers null.
            issuing_party_id: z.string().nullable().default(null),
            version: z.coerce.number().int().default(0),
        }),
    ),
    roles: z.array(
        z.looseObject({
            trade_id: z.string().default(''),
            party_id: z.string().default(''),
            role_type: z.string().default(''),
            version: z.coerce.number().int().default(0),
        }),
    ),
    booking: z
        .looseObject({
            trade_date: z.string().nullable().default(null),
            execution_timestamp: z.string().nullable().default(null),
            version: z.coerce.number().int().default(0),
        })
        .nullable()
        .default(null),
    links: z.object({
        from: z.array(
            z.looseObject({
                from_trade_id: z.string(),
                to_trade_id: z.string(),
                link_type: z.string(),
                other_label: z.string().default(''),
            }),
        ),
        to: z.array(
            z.looseObject({
                from_trade_id: z.string(),
                to_trade_id: z.string(),
                link_type: z.string(),
                other_label: z.string().default(''),
            }),
        ),
    }),
    structures: z
        .array(
            z.looseObject({
                structure_id: z.string(),
                reference: z.string().default(''),
                role: z.string().default(''),
                sequence_number: z.coerce.number().int().default(0),
                version: z.coerce.number().int().default(0),
            }),
        )
        .default([]),
    history: z.array(z.looseObject({ version: z.coerce.number().int() })),
});

export const trades = {
    /** One trade with everything its page shows: identifiers, roles, booking, links and history. */
    async one(id: string): Promise<TradePageRecord> {
        const parsed = tradePageRecordSchema.parse(
            await request(`/api/trades/${encodeURIComponent(id)}`, { method: 'GET' }),
        );
        return parsed as TradePageRecord;
    },

    /** The securities and identifier schemes the booking form offers. */
    async bookingOptions(): Promise<BookingOptions> {
        return bookingOptionsSchema.parse(
            await request('/api/trades/new', { method: 'GET' }),
        ) as BookingOptions;
    },

    /** The reasons a trade may be captured as a draft with. */
    async draftReasons(): Promise<readonly DraftReason[]> {
        const answer = draftReasonsSchema.parse(
            await request('/api/draft-reasons', { method: 'GET' }),
        );
        return answer.reasons.filter((reason) => reason.code !== '');
    },

    /** The link types a person can record between two trades. */
    async linkTypes(): Promise<readonly { readonly code: string; readonly description: string }[]> {
        const answer = z
            .object({
                rows: z
                    .array(
                        z.looseObject({
                            code: z.string().default(''),
                            description: z.string().default(''),
                        }),
                    )
                    .default([]),
            })
            .parse(await request('/api/trade-link-types', { method: 'GET' }));
        return answer.rows;
    },

    /** Records a link from one trade to another, by its type. */
    async addLink(id: string, linkType: string, otherTradeId: string): Promise<void> {
        await request(`/api/trades/${encodeURIComponent(id)}/links`, {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ linkType, otherTradeId }),
        });
    },

    /** Books a trade, and answers the one it made. */
    async book(body: BookingRequest): Promise<string> {
        const reply = bookedTradeSchema.parse(
            await request('/api/trades', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify(body),
            }),
        );
        return reply.id;
    },

    /** One page of trades, searched, filtered and ordered on the server. */
    async page(query: TradePageQuery): Promise<TradePage> {
        const params = new URLSearchParams({
            offset: String(query.offset),
            limit: String(query.limit),
            search: query.search,
            sort: query.sort === '' ? 'trade_date' : query.sort,
            descending: String(query.descending),
            status: query.status,
            type: query.type,
        });
        return z
            .object({ rows: z.array(tradeRowSchema), total: z.int().nonnegative() })
            .parse(await request(`/api/trades?${params.toString()}`, { method: 'GET' }));
    },
};

/** A security a bond trade can name, as the booking form offers it. */
export const bookableIssueSchema = z.looseObject({
    issue_id: z.uuid().optional(),
    security_id: z.string().default(''),
    calendar: z.string().nullable().default(null),
});

/** An identifier scheme the tenant knows. */
export const idTypeSchema = z.looseObject({
    code: z.string().default(''),
});

/** What the booking form offers, read in one call. */
export const bookingOptionsSchema = z.object({
    books: z.array(z.looseObject({ id: z.uuid(), name: z.string().default('') })).default([]),
    issues: z.array(bookableIssueSchema).default([]),
    idTypes: z.array(idTypeSchema).default([]),
});

export type BookingOptions = z.infer<typeof bookingOptionsSchema>;
export type BookableIssue = z.infer<typeof bookableIssueSchema>;

/** What a person states when booking a trade. */
export interface BookingRequest {
    readonly bookId: string;
    readonly counterpartyId: string;
    readonly tradeDate: string;
    readonly issueId: string;
    readonly notional: string;
    readonly identifierType: string;
    readonly identifierValue: string;
    /** Why the deal is a draft. Absent, the booking goes live at once. */
    readonly draftReasonCode?: string;
}

/** A reason a trade may be captured as a draft with. */
export interface DraftReason {
    readonly code: string;
    readonly description: string;
    readonly responsibleRole: string;
}

const draftReasonsSchema = z.object({
    reasons: z
        .array(
            z.object({
                code: z.string().default(''),
                description: z.string().default(''),
                responsibleRole: z.string().default(''),
            }),
        )
        .default([]),
});

/** The trade a booking made. */
const bookedTradeSchema = z.object({ id: z.uuid() });
