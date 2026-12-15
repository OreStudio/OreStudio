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

import type { FastifyInstance, FastifyRequest } from 'fastify';
import { z } from 'zod';
import { recordResource } from '@ores/wire-protocol';
import { subjects as accountSubjects } from '@ores/wire-protocol/generated/iam/protocol/account_protocol';
import { subjects as bookPurposeSubjects } from '@ores/wire-protocol/generated/refdata/protocol/book_purpose_type_protocol';
import { subjects as bookStatusSubjects } from '@ores/wire-protocol/generated/refdata/protocol/book_status_protocol';
import { subjects as bookSubjects } from '@ores/wire-protocol/generated/refdata/protocol/book_protocol';
import { subjects as businessUnitSubjects } from '@ores/wire-protocol/generated/refdata/protocol/business_unit_protocol';
import { subjects as ledgerFeedSubjects } from '@ores/wire-protocol/generated/refdata/protocol/ledger_feed_type_protocol';
import { subjects as valuationRouteSubjects } from '@ores/wire-protocol/generated/refdata/protocol/valuation_route_protocol';
import { subjects as portfolioRightSubjects } from '@ores/wire-protocol/generated/refdata/protocol/portfolio_right_protocol';
import { subjects as portfolioSubjects } from '@ores/wire-protocol/generated/refdata/protocol/portfolio_protocol';
import { subjects as approvalSubjects } from '@ores/wire-protocol/generated/refdata/protocol/product_approval_operations_protocol';
import { subjects as purposeSubjects } from '@ores/wire-protocol/generated/refdata/protocol/purpose_type_protocol';
import { subjects as productTypeSubjects } from '@ores/wire-protocol/generated/trading/protocol/product_type_protocol';
import { subjects as regulatoryTypeSubjects } from '@ores/wire-protocol/generated/refdata/protocol/regulatory_book_type_protocol';
import { notFound } from './errors.js';
import { invalidRequest } from './errors.js';
import {
    idSchema,
    input,
    intentSchema,
    paramId,
    readAll,
    refusal,
    resultSchema,
    row,
    text,
} from './refdata-calls.js';
import type { LiveSession } from './sessions.js';

/**
 * A write of a book or a portfolio: the row, and the version the person read.
 *
 * No version claims the row is new. A version claims the row is still the one
 * read, so a write made meanwhile is refused instead of lost.
 */
const writeBodySchema = z.object({
    intent: intentSchema,
    version: z.int().nonnegative().nullable(),
    write: z.looseObject({
        id: idSchema,
        party_id: idSchema,
        name: z.string().trim().min(1).max(200),
    }),
});

const PICK_LISTS = [
    {
        key: 'bookStatuses',
        subject: bookStatusSubjects.list_book_statuses_request,
        rows: 'statuses',
    },
    {
        key: 'regulatoryBookTypes',
        subject: regulatoryTypeSubjects.list_regulatory_book_types_request,
        rows: 'types',
    },
    {
        key: 'bookPurposeTypes',
        subject: bookPurposeSubjects.list_book_purpose_types_request,
        rows: 'types',
    },
    {
        key: 'ledgerFeedTypes',
        subject: ledgerFeedSubjects.list_ledger_feed_types_request,
        rows: 'types',
    },
    {
        key: 'valuationRoutes',
        subject: valuationRouteSubjects.list_valuation_routes_request,
        rows: 'types',
    },
    { key: 'purposeTypes', subject: purposeSubjects.list_purpose_types_request, rows: 'types' },
] as const;

async function putRow(
    session: LiveSession,
    subject: string,
    field: 'book' | 'portfolio',
    body: z.infer<typeof writeBodySchema>,
): Promise<{ readonly result: z.infer<typeof resultSchema>; readonly row: unknown }> {
    const reply = await session.client.callAuthenticated(
        subject,
        {
            change: {
                write: body.write,
                precondition:
                    body.version === null
                        ? { kind: 'must_not_exist', version: null }
                        : { kind: 'must_match_version', version: body.version },
            },
            intent: body.intent,
        },
        z.looseObject({ result: resultSchema }),
    );
    return { result: reply.result, row: reply[field] ?? null };
}

/**
 * The book structure routes: the tree, the pick lists, the rights at a node,
 * and the book and portfolio writes.
 *
 * The rights are read only. The server addresses a right by its code alone, so
 * a grant of a code another account already holds would collide and a removal
 * would reach whichever account's row it found first. Granting and removing
 * wait for the server to address a right by account, portfolio and code.
 */
export function registerBookRoutes(
    server: FastifyInstance,
    requireSession: (request: FastifyRequest) => LiveSession,
): void {
    server.get('/api/books/tree', async (request) => {
        const session = requireSession(request);
        return {
            portfolios: await readAll(
                session,
                portfolioSubjects.list_portfolios_request,
                'portfolios',
                {
                    filter: null,
                    as_of: null,
                },
            ),
            books: await readAll(session, bookSubjects.list_books_request, 'books', {
                filter: null,
                as_of: null,
            }),
        };
    });

    /**
     * One book, as its own page reads it: the book and the portfolio it sits in.
     *
     * A book names a portfolio by id and no more, so the portfolio's name is
     * read by key here rather than left for the screen to look up.
     */
    server.get('/api/books/:id', async (request) => {
        const session = requireSession(request);
        const { id } = input(z.object({ id: z.uuid() }), request.params);
        const found = await readAll(session, bookSubjects.list_books_request, 'books', {
            filter: { id_one_of: [id] },
        });
        const book = found[0];
        if (book === undefined) {
            throw notFound('No book has that id.');
        }
        const portfolioId = text(book['parent_portfolio_id']);
        const portfolio =
            portfolioId === ''
                ? null
                : ((
                      await readAll(
                          session,
                          portfolioSubjects.list_portfolios_request,
                          'portfolios',
                          { filter: { id_one_of: [portfolioId] } },
                      )
                  )[0] ?? null);
        return { book, portfolio };
    });

    server.get('/api/books/:id/product-approvals', async (request) => {
        const session = requireSession(request);
        const id = paramId(request);
        const reply = await session.client.callAuthenticated(
            approvalSubjects.get_book_product_approvals_request,
            { book_ids: [id] },
            z.looseObject({
                result: resultSchema,
                approvals: z
                    .array(
                        z.looseObject({
                            book_id: idSchema,
                            allowed_product_types: z.array(z.string()).nullable(),
                            inherited_product_types: z.array(z.string()).nullable(),
                        }),
                    )
                    .default([]),
            }),
        );
        if (reply.result.outcome !== 'ok') {
            throw refusal(reply.result);
        }
        const found = reply.approvals.find((a) => a.book_id === id);
        if (found === undefined) {
            throw notFound('The book names no approval.');
        }
        return {
            allowed_product_types: found.allowed_product_types,
            inherited_product_types: found.inherited_product_types,
        };
    });

    /**
     * The product type catalogue, as the panels that state a set name it.
     *
     * A set names a code and the screen shows the name beside it, so the two
     * read as one list. The catalogue belongs to the trading component, so the
     * refdata service never reads it; the page does.
     */
    server.get('/api/product-types', async (request) => {
        const session = requireSession(request);
        const rows = await readAll(
            session,
            productTypeSubjects.list_product_types_request,
            'types',
            { filter: null },
        );
        return {
            rows: rows.map((row) => ({
                code: String(row['code'] ?? ''),
                name: String(row['name'] ?? ''),
            })),
        };
    });

    server.get('/api/books/pick-lists', async (request) => {
        const session = requireSession(request);
        const lists: Record<string, readonly Record<string, unknown>[]> = {};
        for (const list of PICK_LISTS) {
            lists[list.key] = await readAll(session, list.subject, list.rows, { filter: null });
        }
        for (const [key, resource] of [
            ['currencies', recordResource('currencies')],
            ['businessCentres', recordResource('business-centres')],
        ] as const) {
            if (resource === undefined) {
                throw invalidRequest(`The ${key} list is not registered.`);
            }
            lists[key] = await readAll(session, resource.subjects.list, resource.rows, {
                filter: null,
                ...(resource.asOf ? { as_of: null } : {}),
            });
        }
        lists['businessUnits'] = await readAll(
            session,
            businessUnitSubjects.list_business_units_request,
            'business_units',
            { filter: null, as_of: null },
        );
        return lists;
    });

    server.get('/api/books/portfolios/:id/rights', async (request) => {
        const session = requireSession(request);
        const id = paramId(request);
        return {
            rights: await readAll(
                session,
                portfolioRightSubjects.list_by_portfolio_id_portfolio_rights_request,
                'portfolio_rights',
                { portfolio_id: id, scope: 'direct', filter: null },
            ),
            accounts: await readAll(session, accountSubjects.list_accounts_request, 'accounts', {
                filter: null,
                as_of: null,
            }),
        };
    });

    server.put('/api/books/books', async (request) => {
        const session = requireSession(request);
        const body = input(writeBodySchema, request.body);
        const { result, row: written } = await putRow(
            session,
            bookSubjects.put_book_request,
            'book',
            body,
        );
        return { result, book: written };
    });

    server.put('/api/books/portfolios', async (request) => {
        const session = requireSession(request);
        const body = input(writeBodySchema, request.body);
        const { result, row: written } = await putRow(
            session,
            portfolioSubjects.put_portfolio_request,
            'portfolio',
            body,
        );
        return { result, portfolio: written };
    });
}
