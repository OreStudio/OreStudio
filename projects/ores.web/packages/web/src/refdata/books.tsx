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

import { useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import type { HistoryVersion } from '@ores/wire-protocol/browser';
import { useParams } from 'react-router';
import type { Book } from '@ores/wire-protocol/generated/refdata/domain/book';
import { useHolds } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { api, type RecordRow } from '../api/client.js';
import { books } from '../api/books.js';
import { productApprovals } from '../api/productApprovals.js';
import { productPath } from '../api/products.js';
import { useEntityChanges } from '../events/useEntityChanges.js';
import { useLoadState } from '../events/useLoadState.js';
import { useTranslation } from '../i18n/Provider.js';
import { useActingPartyId } from '../session/SessionProvider.js';
import { useAreaRoot } from '../shell/AreaTrail.js';
import { PATHS, bookPath, portfolioPath } from '../shell/paths.js';
import { WorkflowMenu } from '../shell/WorkflowMenu.js';
import { Notice } from '../ui/Primitives.js';
import {
    BOOKS,
    BOOK_ENTITY,
    BOOK_FIELDS,
    INHERITED_FIELDS,
    PORTFOLIOS,
    PortfolioLink,
    RecordLink,
    StatusTag,
    usePartyWords,
    usePortfolioNames,
} from './bookStructure.js';
import { BookStructureProposals, ProposalRaised, useMayPropose } from './proposals.js';
import { ProductSubsetPanel, writeProductSet } from './ProductSetPanel.js';
import { RecordList, auditColumns, useRecordSource, type ListColumn } from './RecordList.js';
import { RecordTimeline } from './RecordTimeline.js';
import {
    ClassifiedValue,
    RecordDetails,
    RecordDialog,
    RecordGate,
    RecordHeader,
    RemoveRecordDialog,
    RevertDialog,
    markStale,
    show,
    useRecord,
    useRecordPermissions,
    useRecordTabs,
    useRecords,
    useRegistry,
} from './records.js';
import { useRecordStore } from './store.js';

/** Why an approval changes: the person corrected what the book may carry. */
const RECTIFICATION = 'common.rectification';

/**
 * What a book may carry: the set its desk or its party permits, and the subset
 * the book states of it.
 *
 * A book that states no set follows its parent, so the table marks every type as
 * carried. Stating a set narrows it, and the database refuses a type outside its
 * parent's set, which reaches the panel under the table.
 */
function BookProductTypes({ book }: { readonly book: Book }): ReactNode {
    const { t } = useTranslation();
    const store = useRecordStore();
    const queries = useQueryClient();
    const mayWriteSet = useRecordPermissions('book-product-types').write;
    const mayWriteBook = useHolds()(PERMISSION.booksWrite);
    const sets = useRecords('book-product-types');
    const rows = (sets.data ?? []).filter((row) => show(row['book_id']) === book.id);
    const catalogue = useQuery({
        queryKey: ['product-types'],
        queryFn: productApprovals.productTypes,
    });
    const permitted = useQuery({
        queryKey: ['books', book.id, 'product-approvals'],
        queryFn: () => productApprovals.inheritedProductTypes(book.id),
    });

    // The chain resolves the ceiling from the desk where the book names one, and
    // from the party where it names none. The panel names the level it read.
    const level =
        book.owner_unit_id === null
            ? {
                  name: t('refdata.books.productTypes.levelParty'),
                  of: t('refdata.books.productTypes.permittedByParty'),
              }
            : {
                  name: t('refdata.books.productTypes.levelDesk'),
                  of: t('refdata.books.productTypes.permittedByDesk'),
              };

    if (catalogue.isPending || permitted.isPending) {
        return (
            <p className="text-sm text-ink-muted" role="status">
                {t('common.loading')}
            </p>
        );
    }
    if (catalogue.isError) {
        return <Notice tone="error">{catalogue.error.message}</Notice>;
    }
    if (permitted.isError) {
        return <Notice tone="error">{permitted.error.message}</Notice>;
    }

    return (
        <ProductSubsetPanel
            title={t('refdata.books.productTypes.title')}
            lead={t('refdata.books.productTypes.lead')}
            catalogue={catalogue.data}
            rows={rows}
            childField="product_type_code"
            restricts={book.restricts_product_types}
            permitted={permitted.data}
            headers={{
                permitted: level.of,
                carried: t('refdata.books.productTypes.carried'),
            }}
            mayWrite={mayWriteSet && mayWriteBook}
            words={{
                all: t('refdata.books.productTypes.follows', { level: level.name }),
                set: t('refdata.books.productTypes.narrows', { level: level.name }),
            }}
            pathOf={productPath}
            empty={t('refdata.books.productTypes.empty')}
            hint={t('refdata.books.productTypes.hint', { level: level.name })}
            onSave={async (change) => {
                await writeProductSet(store, {
                    junction: 'book-product-types',
                    parentField: 'book_id',
                    parent: book.id,
                    childField: 'product_type_code',
                    reason: { reasonCode: RECTIFICATION, commentary: '' },
                    change,
                    flipsFlag: change.restrict !== book.restricts_product_types,
                    writeFlag: async () => {
                        await store.save(BOOKS, {
                            write: { ...book, restricts_product_types: change.restrict },
                            version: book.version,
                            reasonCode: RECTIFICATION,
                            commentary: '',
                        });
                    },
                });
                markStale(queries, [
                    ['records', 'book-product-types'],
                    ['books', book.id],
                    ['books', book.id, 'product-approvals'],
                ]);
            }}
        />
    );
}

/**
 * The columns of a table of books: the name, the portfolio, the status and
 * what the book is for. The Books list and a portfolio's Books tab draw the
 * same columns, so a book reads the same wherever it is listed.
 */
export function useBookColumns(): readonly ListColumn<RecordRow>[] {
    const { t } = useTranslation();
    const portfolioName = usePortfolioNames();
    return [
        {
            id: 'name',
            header: t('refdata.fields.name'),
            cell: (row) => show(row['name']),
            sort: 'name',
        },
        {
            id: 'parent_portfolio_id',
            header: t('refdata.books.portfolioColumn'),
            cell: (row) => (
                <PortfolioLink id={show(row['parent_portfolio_id'])} nameOf={portfolioName} />
            ),
        },
        {
            id: 'book_status',
            header: t('refdata.fields.book_status'),
            cell: (row) => <StatusTag status={show(row['book_status'])} />,
            sort: 'book_status',
        },
        {
            id: 'book_purpose_type',
            header: t('refdata.fields.book_purpose_type'),
            cell: (row) => (
                <ClassifiedValue list="book-purpose-type" code={show(row['book_purpose_type'])} />
            ),
        },
        {
            id: 'functional_currency',
            header: t('refdata.fields.functional_currency'),
            cell: (row) => show(row['functional_currency']),
            mono: true,
            flag: { source: 'currency', code: (row) => show(row['functional_currency']) },
        },
        {
            id: 'regulatory_book_type',
            header: t('refdata.fields.regulatory_book_type'),
            cell: (row) => show(row['regulatory_book_type']),
            hidden: true,
        },
        {
            id: 'cost_center',
            header: t('refdata.fields.cost_center'),
            cell: (row) => show(row['cost_center']),
            mono: true,
            hidden: true,
        },
        {
            id: 'gl_account_ref',
            header: t('refdata.fields.gl_account_ref'),
            cell: (row) => show(row['gl_account_ref']),
            mono: true,
            hidden: true,
        },
        {
            id: 'description',
            header: t('refdata.fields.description'),
            cell: (row) => show(row['description']),
            hidden: true,
        },
    ];
}

/** What the book's form does not ask and a change to the book must carry. */
const BOOK_KEEPS = ['id', 'party_id', 'restricts_product_types', 'sandbox_id'] as const;

/** The form of a new book. The book gets its identifier here, and its party is the one the session acts in. */
function AddBook({ onClose }: { readonly onClose: () => void }): ReactNode {
    const { t } = useTranslation();
    const partyId = useActingPartyId();
    const [id] = useState(() => crypto.randomUUID());
    return (
        <RecordDialog
            title={t('refdata.books.addTitle')}
            resource={BOOKS}
            specs={BOOK_FIELDS}
            row={undefined}
            given={{ id, party_id: partyId, restricts_product_types: false, sandbox_id: null }}
            onClose={onClose}
        />
    );
}

/** The books of the party the session acts in, one page at a time. */
export function BooksPage(): ReactNode {
    return (
        <BookStructureProposals>
            <BooksList />
        </BookStructureProposals>
    );
}

function BooksList(): ReactNode {
    const { t } = useTranslation();
    const may = useMayPropose(BOOKS);
    const [adding, setAdding] = useState(false);
    const party = usePartyWords();
    const source = useRecordSource(BOOKS);
    const statuses = useQuery({
        queryKey: ['classifications', 'book-status'],
        queryFn: () => api.classificationRows('book-status'),
    });
    const columns = useBookColumns();
    return (
        <>
            <ProposalRaised />
            <RecordList
                source={{
                    ...source,
                    mayAdd: may.write,
                    filters: [
                        {
                            kind: 'choice',
                            id: 'book_status',
                            label: t('refdata.books.statusFilter'),
                            all: t('refdata.books.allStatuses'),
                            choices: (statuses.data ?? []).map((row) => ({
                                value: row.code,
                                label: row.name === '' ? row.code : row.name,
                            })),
                        },
                    ],
                }}
                title={t('refdata.books.listTitle')}
                lead={t('refdata.books.listLead', { party })}
                crumbs={[...useAreaRoot('refdata'), { label: t('refdata.books.listTitle') }]}
                keyOf={(row) => show(row['id'])}
                pathOf={(row) => bookPath(show(row['id']))}
                actions={<WorkflowMenu on="books" />}
                addLabel={t('refdata.books.add')}
                onAdd={() => setAdding(true)}
                columns={[
                    ...columns,
                    ...auditColumns<RecordRow>(t, (row, field) =>
                        field === 'version' ? row.version : row[field],
                    ),
                ]}
            />
            {adding && <AddBook onClose={() => setAdding(false)} />}
        </>
    );
}

/** One book: its fields, the product types it may carry, and its history. */
export function BookPage(): ReactNode {
    const { id } = useParams();
    return (
        <BookStructureProposals>
            <RecordGate resource={BOOKS} recordKey={id ?? ''} listPath={PATHS.books}>
                {(row) => <BookBody key={show(row['id'])} row={row} />}
            </RecordGate>
        </BookStructureProposals>
    );
}

/**
 * What a book reads from its portfolio. The book copies none of these, so the
 * page names the portfolio they come from and where they are changed.
 */
function InheritedFromPortfolio({ portfolioId }: { readonly portfolioId: string }): ReactNode {
    const { t } = useTranslation();
    const portfolio = useRecord(PORTFOLIOS, portfolioId);
    if (portfolio.data === undefined) return null;
    const name = show(portfolio.data['name']);
    return (
        <section className="space-y-3 rounded-md border border-line p-4">
            <div>
                <h2 className="text-sm font-medium text-ink">
                    {t('refdata.books.inheritsTitle', { name })}
                </h2>
                <p className="text-sm text-ink-muted">
                    {t('refdata.books.inheritsLead')}{' '}
                    <RecordLink to={portfolioPath(portfolioId)}>{name}</RecordLink>
                </p>
            </div>
            <RecordDetails specs={INHERITED_FIELDS} row={portfolio.data} />
        </section>
    );
}

/** The Product types tab reads the book as the approval panel types it. */
function BookProductTypesTab({ id }: { readonly id: string }): ReactNode {
    const { t } = useTranslation();
    const open = useQuery({ queryKey: ['books', id], queryFn: () => books.one(id) });
    if (open.isPending) {
        return (
            <p className="text-sm text-ink-muted" role="status">
                {t('common.loading')}
            </p>
        );
    }
    if (open.isError) {
        return <Notice tone="error">{open.error.message}</Notice>;
    }
    return <BookProductTypes book={open.data.book} />;
}

function BookBody({ row }: { readonly row: RecordRow }): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const registry = useRegistry();
    const id = show(row['id']);
    const name = show(row['name']);
    const portfolioId = show(row['parent_portfolio_id']);
    const may = useMayPropose(BOOKS);
    const loadedAt = useRecord(BOOKS, id).dataUpdatedAt;
    const [editing, setEditing] = useState(false);
    const [removing, setRemoving] = useState(false);
    const [reverting, setReverting] = useState<HistoryVersion | null>(null);
    const { tab, bar } = useRecordTabs({
        label: name,
        tabs: ['details', 'productTypes', 'history'],
    });
    // The page never reloads by itself: a change the server tells of turns Refresh gold (ES-REFRESH-15).
    const pageKeys = [
        ['records', BOOKS, 'key', id],
        ['records', PORTFOLIOS, 'key', portfolioId],
        ['records', 'book-product-types'],
        ['books', id],
        ['history', BOOK_ENTITY, name],
    ];
    const load = useLoadState(pageKeys);
    const watches = (registry.data ?? [])
        .filter((entry) => [BOOKS, PORTFOLIOS, 'book-product-types'].includes(entry.key))
        .flatMap((entry) => (entry.events === undefined ? [] : [entry.events]));
    const news = useEntityChanges(watches, load);
    const refresh = (): void => {
        for (const key of pageKeys) {
            void queries.invalidateQueries({ queryKey: key });
        }
    };

    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={[
                    ...useAreaRoot('refdata'),
                    { label: t('refdata.books.listTitle'), to: PATHS.books },
                    { label: name },
                ]}
                title={name}
                recordKey={id}
                subdued
                version={row.version}
                refresh={{ onClick: refresh, load, news }}
                onEdit={may.write ? () => setEditing(true) : undefined}
                onDelete={may.remove ? () => setRemoving(true) : undefined}
            />
            <ProposalRaised />
            {bar}
            {tab === 'details' && (
                <div className="space-y-6">
                    <RecordDetails specs={BOOK_FIELDS} row={row} />
                    {portfolioId !== '' && <InheritedFromPortfolio portfolioId={portfolioId} />}
                </div>
            )}
            {tab === 'productTypes' && <BookProductTypesTab id={id} />}
            {/* The server keys the history of a book by its name, which never changes. */}
            {tab === 'history' && (
                <RecordTimeline
                    entityType={BOOK_ENTITY}
                    entityId={name}
                    {...(may.write ? { onRevert: setReverting } : {})}
                />
            )}
            {editing && (
                <RecordDialog
                    title={t('refdata.records.editTitle', { code: name })}
                    resource={BOOKS}
                    specs={BOOK_FIELDS}
                    row={row}
                    keep={BOOK_KEEPS}
                    loadedAt={loadedAt}
                    onClose={() => setEditing(false)}
                />
            )}
            {removing && (
                <RemoveRecordDialog
                    resource={BOOKS}
                    title={t('refdata.records.deleteTitle', { code: name })}
                    warning={t('refdata.books.removeWarning')}
                    recordKey={{ id }}
                    version={row.version}
                    onClose={() => setRemoving(false)}
                    onRemoved={() => setRemoving(false)}
                />
            )}
            {reverting !== null && (
                <RevertDialog
                    resource={BOOKS}
                    specs={BOOK_FIELDS}
                    row={row}
                    version={reverting}
                    keep={BOOK_KEEPS}
                    onClose={() => setReverting(null)}
                />
            )}
        </div>
    );
}
