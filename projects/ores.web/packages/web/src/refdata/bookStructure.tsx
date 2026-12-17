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

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import { api, type RecordRow } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { useActingPartyId } from '../session/SessionProvider.js';
import { bookPath, portfolioPath } from '../shell/paths.js';
import { Tag } from '../ui/Primitives.js';
import { MY_PARTIES_QUERY_KEY } from './partyScope.js';
import { show, useRecords, type FieldSpec } from './records.js';

export const BOOKS = 'books';
export const PORTFOLIOS = 'portfolios';
export const BOOK_ENTITY = 'ores.refdata.book';
export const PORTFOLIO_ENTITY = 'ores.refdata.portfolio';

const UNITS = {
    kind: 'record',
    resource: 'business-units',
    value: 'id',
    label: 'unit_name',
} as const;
const CURRENCIES = {
    kind: 'record',
    resource: 'currencies',
    value: 'iso_code',
    label: 'name',
} as const;
const PARENT = { kind: 'record', resource: PORTFOLIOS, value: 'id', label: 'name' } as const;

/** The fields of a book, in the order a reader looks for them. */
export const BOOK_FIELDS: readonly FieldSpec[] = [
    { field: 'name', history: 'Name', kind: { kind: 'text' }, fixed: true },
    { field: 'description', history: 'Description', kind: { kind: 'text' }, blank: true },
    {
        field: 'parent_portfolio_id',
        history: 'Parent Portfolio ID',
        kind: PARENT,
        pathOf: portfolioPath,
    },
    { field: 'owner_unit_id', history: 'Owner Unit ID', kind: UNITS, optional: true },
    {
        field: 'book_status',
        history: 'Book Status',
        kind: { kind: 'classification', list: 'book-status' },
    },
    {
        field: 'book_purpose_type',
        history: 'Book Purpose Type',
        kind: { kind: 'classification', list: 'book-purpose-type' },
    },
    {
        field: 'regulatory_book_type',
        history: 'Regulatory Book Type',
        kind: { kind: 'classification', list: 'regulatory-book-type' },
    },
    {
        field: 'functional_currency',
        history: 'Functional Currency',
        kind: CURRENCIES,
        flag: 'currency',
    },
    {
        field: 'ledger_feed_type',
        history: 'Ledger Feed Type',
        kind: { kind: 'classification', list: 'ledger-feed-type' },
    },
    {
        field: 'valuation_route',
        history: 'Valuation Route',
        kind: { kind: 'classification', list: 'valuation-route' },
    },
    { field: 'gl_account_ref', history: 'Gl Account Ref', kind: { kind: 'text' }, blank: true },
    { field: 'cost_center', history: 'Cost Center', kind: { kind: 'text' }, blank: true },
    {
        field: 'rates_centre_code',
        history: 'Rates Centre Code',
        kind: { kind: 'text' },
        blank: true,
    },
    { field: 'is_sweepable', history: 'Is Sweepable', kind: { kind: 'bool' } },
];

/** The fields of a portfolio, in the order a reader looks for them. */
export const PORTFOLIO_FIELDS: readonly FieldSpec[] = [
    { field: 'name', history: 'Name', kind: { kind: 'text' } },
    { field: 'description', history: 'Description', kind: { kind: 'text' }, blank: true },
    {
        field: 'parent_portfolio_id',
        history: 'Parent Portfolio ID',
        kind: PARENT,
        optional: true,
        pathOf: portfolioPath,
    },
    { field: 'owner_unit_id', history: 'Owner Unit ID', kind: UNITS, optional: true },
    {
        field: 'purpose_type',
        history: 'Purpose Type',
        kind: { kind: 'classification', list: 'purpose-type' },
    },
    {
        field: 'aggregation_ccy',
        history: 'Aggregation Ccy',
        kind: CURRENCIES,
        flag: 'currency',
    },
    { field: 'status', history: 'Status', kind: { kind: 'text' } },
    { field: 'is_virtual', history: 'Is Virtual', kind: { kind: 'bool' } },
];

/** What a book reads from its portfolio and never copies. */
export const INHERITED_FIELDS: readonly FieldSpec[] = PORTFOLIO_FIELDS.filter((spec) =>
    ['purpose_type', 'aggregation_ccy', 'owner_unit_id', 'status'].includes(spec.field),
);

/** The name of the party the session acts in, as a sentence names it. */
export function usePartyWords(): string {
    const { t } = useTranslation();
    const acting = useActingPartyId();
    const parties = useQuery({ queryKey: MY_PARTIES_QUERY_KEY, queryFn: api.myParties });
    return (
        parties.data?.parties.find((one) => one.partyId === acting)?.name ??
        t('refdata.books.yourParty')
    );
}

/** The portfolios the session reads, by id, so a row names its parent without a read of its own. */
export function usePortfolioNames(): (id: string) => string {
    const portfolios = useRecords(PORTFOLIOS);
    const names = new Map(
        (portfolios.data ?? []).map((row) => [show(row['id']), show(row['name'])] as const),
    );
    return (id) => names.get(id) ?? '';
}

/**
 * A record's name inside a row that itself opens a page. The click stays with
 * the link, so the row's own page is not opened in its place.
 */
export function RecordLink({
    to,
    children,
}: {
    readonly to: string;
    readonly children: ReactNode;
}): ReactNode {
    return (
        <Link
            to={to}
            onClick={(event) => event.stopPropagation()}
            className="rounded-sm text-accent hover:text-accent-bright hover:underline focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/40"
        >
            {children}
        </Link>
    );
}

/** A status as a tag: the status in force stands out, every other is muted. */
export function StatusTag({ status }: { readonly status: string }): ReactNode {
    if (status === '') return null;
    return <Tag tone={status === 'Active' ? 'up' : 'muted'}>{status}</Tag>;
}

/** The link to a portfolio by its id, or nothing when the row names none. */
export function PortfolioLink({
    id,
    nameOf,
}: {
    readonly id: string;
    readonly nameOf: (id: string) => string;
}): ReactNode {
    if (id === '') return null;
    const name = nameOf(id);
    return <RecordLink to={portfolioPath(id)}>{name === '' ? id : name}</RecordLink>;
}

/** The link to a book. */
export function BookLink({ row }: { readonly row: RecordRow }): ReactNode {
    return <RecordLink to={bookPath(show(row['id']))}>{show(row['name'])}</RecordLink>;
}
