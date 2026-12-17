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

import { useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import type { HistoryVersion } from '@ores/wire-protocol/browser';
import { useParams } from 'react-router';
import type { RecordRow } from '../api/client.js';
import { useEntityChanges } from '../events/useEntityChanges.js';
import { useLoadState } from '../events/useLoadState.js';
import { useTranslation } from '../i18n/Provider.js';
import { useActingPartyId } from '../session/SessionProvider.js';
import { useAreaRoot } from '../shell/AreaTrail.js';
import { PATHS, bookPath, portfolioPath } from '../shell/paths.js';
import { Button, Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { RefreshQueries } from '../ui/RefreshButton.js';
import {
    BOOKS,
    BOOK_ENTITY,
    PORTFOLIOS,
    PORTFOLIO_ENTITY,
    PORTFOLIO_FIELDS,
    PortfolioLink,
    RecordLink,
    StatusTag,
    usePartyWords,
    usePortfolioNames,
} from './bookStructure.js';
import { useBookColumns } from './books.js';
import { BookStructureProposals, ProposalRaised, useMayPropose } from './proposals.js';
import {
    RecordList,
    RecordTable,
    auditColumns,
    localSource,
    useRecordSource,
    type ListColumn,
} from './RecordList.js';
import { RecordTimeline } from './RecordTimeline.js';
import {
    ClassifiedValue,
    RecordDetails,
    RecordDialog,
    RecordGate,
    RecordHeader,
    RemoveRecordDialog,
    RevertDialog,
    show,
    useRecord,
    useRecordTabs,
    useRecords,
    useRegistry,
} from './records.js';
import { Crumbs } from './shared.js';

const byName = (left: RecordRow, right: RecordRow): number =>
    show(left['name']).localeCompare(show(right['name']));

/** The columns of a table of portfolios, on the list and on a portfolio's Portfolios tab. */
function usePortfolioColumns(): readonly ListColumn<RecordRow>[] {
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
            header: t('refdata.fields.parent_portfolio_id'),
            cell: (row) => (
                <PortfolioLink id={show(row['parent_portfolio_id'])} nameOf={portfolioName} />
            ),
        },
        {
            id: 'purpose_type',
            header: t('refdata.fields.purpose_type'),
            cell: (row) => <ClassifiedValue list="purpose-type" code={show(row['purpose_type'])} />,
        },
        {
            id: 'aggregation_ccy',
            header: t('refdata.fields.aggregation_ccy'),
            cell: (row) => show(row['aggregation_ccy']),
            mono: true,
            flag: { source: 'currency', code: (row) => show(row['aggregation_ccy']) },
        },
        {
            id: 'status',
            header: t('refdata.fields.status'),
            cell: (row) => <StatusTag status={show(row['status'])} />,
            sort: 'status',
        },
        {
            id: 'is_virtual',
            header: t('refdata.fields.is_virtual'),
            cell: (row) =>
                t(row['is_virtual'] === true ? 'refdata.records.yes' : 'refdata.records.no'),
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

/** What the portfolio's form does not ask and a change to the portfolio must carry. */
const PORTFOLIO_KEEPS = ['id', 'party_id', 'sandbox_id'] as const;

/** The form of a new portfolio. It gets its identifier here, and its party is the one the session acts in. */
function AddPortfolio({ onClose }: { readonly onClose: () => void }): ReactNode {
    const { t } = useTranslation();
    const partyId = useActingPartyId();
    const [id] = useState(() => crypto.randomUUID());
    return (
        <RecordDialog
            title={t('refdata.portfolios.addTitle')}
            resource={PORTFOLIOS}
            specs={PORTFOLIO_FIELDS}
            row={undefined}
            given={{ id, party_id: partyId, sandbox_id: null }}
            onClose={onClose}
        />
    );
}

/** The portfolios of the party the session acts in, flat, one page at a time. */
export function PortfoliosPage(): ReactNode {
    return (
        <BookStructureProposals>
            <PortfoliosList />
        </BookStructureProposals>
    );
}

function PortfoliosList(): ReactNode {
    const { t } = useTranslation();
    const may = useMayPropose(PORTFOLIOS);
    const [adding, setAdding] = useState(false);
    const party = usePartyWords();
    const source = useRecordSource(PORTFOLIOS);
    const columns = usePortfolioColumns();
    return (
        <>
            <ProposalRaised />
            <RecordList
                source={{ ...source, mayAdd: may.write }}
                addLabel={t('refdata.portfolios.add')}
                onAdd={() => setAdding(true)}
                title={t('refdata.portfolios.title')}
                lead={t('refdata.portfolios.lead', { party })}
                crumbs={[...useAreaRoot('refdata'), { label: t('refdata.portfolios.title') }]}
                keyOf={(row) => show(row['id'])}
                pathOf={(row) => portfolioPath(show(row['id']))}
                columns={[
                    ...columns,
                    ...auditColumns<RecordRow>(t, (row, field) =>
                        field === 'version' ? row.version : row[field],
                    ),
                ]}
            />
            {adding && <AddPortfolio onClose={() => setAdding(false)} />}
        </>
    );
}

/** One portfolio: its fields, the books and the portfolios directly under it, and its history. */
export function PortfolioPage(): ReactNode {
    const { id } = useParams();
    return (
        <BookStructureProposals>
            <RecordGate resource={PORTFOLIOS} recordKey={id ?? ''} listPath={PATHS.portfolios}>
                {(row) => <PortfolioBody key={show(row['id'])} row={row} />}
            </RecordGate>
        </BookStructureProposals>
    );
}

function PortfolioBody({ row }: { readonly row: RecordRow }): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const registry = useRegistry();
    const id = show(row['id']);
    const name = show(row['name']);
    const may = useMayPropose(PORTFOLIOS);
    const loadedAt = useRecord(PORTFOLIOS, id).dataUpdatedAt;
    const [editing, setEditing] = useState(false);
    const [removing, setRemoving] = useState(false);
    const [reverting, setReverting] = useState<HistoryVersion | null>(null);
    const { tab, bar } = useRecordTabs({
        label: name,
        tabs: ['details', 'books', 'portfolios', 'history'],
    });
    const books = useRecords(BOOKS, id);
    const portfolios = useRecords(PORTFOLIOS);
    const bookColumns = useBookColumns();
    const portfolioColumns = usePortfolioColumns();
    const held = books.data ?? [];
    const children = (portfolios.data ?? []).filter(
        (candidate) => show(candidate['parent_portfolio_id']) === id,
    );
    // The page never reloads by itself: a change the server tells of turns Refresh gold (ES-REFRESH-15).
    const pageKeys = [
        ['records', PORTFOLIOS, 'key', id],
        ['records', PORTFOLIOS],
        ['records', BOOKS, id],
        ['history', PORTFOLIO_ENTITY, id],
    ];
    const load = useLoadState(pageKeys);
    const watches = (registry.data ?? [])
        .filter((entry) => [BOOKS, PORTFOLIOS].includes(entry.key))
        .flatMap((entry) => (entry.events === undefined ? [] : [entry.events]));
    const news = useEntityChanges(watches, load);
    const refresh = (): void => {
        for (const key of pageKeys) {
            void queries.invalidateQueries({ queryKey: key });
        }
    };
    const revisionOf = (rows: readonly RecordRow[]): string =>
        rows.map((one) => `${show(one['id'])}:${one.version}`).join(',');

    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={[
                    ...useAreaRoot('refdata'),
                    { label: t('refdata.portfolios.title'), to: PATHS.portfolios },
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
            {tab === 'details' && <RecordDetails specs={PORTFOLIO_FIELDS} row={row} />}
            {tab === 'books' &&
                (books.isError ? (
                    <Notice tone="error">{books.error.message}</Notice>
                ) : (
                    <RecordTable
                        source={localSource({
                            key: `portfolio-books-${id}`,
                            rows: held,
                            revision: revisionOf(held),
                            searchOf: (book) => show(book['name']),
                            orderOf: byName,
                        })}
                        plural={t('refdata.books.listTitle')}
                        columns={bookColumns.filter(
                            (column) => column.id !== 'parent_portfolio_id',
                        )}
                        keyOf={(book) => show(book['id'])}
                        pathOf={(book) => bookPath(show(book['id']))}
                    />
                ))}
            {tab === 'portfolios' &&
                (portfolios.isError ? (
                    <Notice tone="error">{portfolios.error.message}</Notice>
                ) : (
                    <RecordTable
                        source={localSource({
                            key: `portfolio-portfolios-${id}`,
                            rows: children,
                            revision: revisionOf(children),
                            searchOf: (child) => show(child['name']),
                            orderOf: byName,
                        })}
                        plural={t('refdata.portfolios.title')}
                        columns={portfolioColumns.filter(
                            (column) => column.id !== 'parent_portfolio_id',
                        )}
                        keyOf={(child) => show(child['id'])}
                        pathOf={(child) => portfolioPath(show(child['id']))}
                    />
                ))}
            {tab === 'history' && (
                <RecordTimeline
                    entityType={PORTFOLIO_ENTITY}
                    entityId={id}
                    parts={[
                        {
                            entityType: BOOK_ENTITY,
                            rows: held,
                            name: (book) => show(book['name']),
                            id: (book) => show(book['name']),
                        },
                    ]}
                    {...(may.write ? { onRevert: setReverting } : {})}
                />
            )}
            {editing && (
                <RecordDialog
                    title={t('refdata.records.editTitle', { code: name })}
                    resource={PORTFOLIOS}
                    specs={PORTFOLIO_FIELDS}
                    row={row}
                    keep={PORTFOLIO_KEEPS}
                    loadedAt={loadedAt}
                    onClose={() => setEditing(false)}
                />
            )}
            {removing && (
                <RemoveRecordDialog
                    resource={PORTFOLIOS}
                    title={t('refdata.records.deleteTitle', { code: name })}
                    warning={t('refdata.portfolios.removeWarning')}
                    recordKey={{ id }}
                    version={row.version}
                    onClose={() => setRemoving(false)}
                    onRemoved={() => setRemoving(false)}
                />
            )}
            {reverting !== null && (
                <RevertDialog
                    resource={PORTFOLIOS}
                    specs={PORTFOLIO_FIELDS}
                    row={row}
                    version={reverting}
                    keep={PORTFOLIO_KEEPS}
                    onClose={() => setReverting(null)}
                />
            )}
        </div>
    );
}

/** One line of the tree: a portfolio or a book, at the depth it sits at. */
interface TreeLine {
    readonly kind: 'portfolio' | 'book';
    readonly row: RecordRow;
    readonly depth: number;
    readonly branches: boolean;
}

/**
 * The lines of the tree, depth first: a portfolio, then the portfolios under
 * it, then its books. A portfolio whose parent the session cannot read stands
 * at the root. Portfolios that name each other as parent have no root, so the
 * first of them by name stands at the root too. No portfolio is lost from the
 * tree. A closed portfolio keeps its own line and hides what is under it.
 */
export function treeLines(
    portfolios: readonly RecordRow[],
    books: readonly RecordRow[],
    closed: ReadonlySet<string>,
): readonly TreeLine[] {
    const ids = new Set(portfolios.map((row) => show(row['id'])));
    const under = (parent: string): readonly RecordRow[] =>
        portfolios.filter((row) => show(row['parent_portfolio_id']) === parent).sort(byName);
    const booksOf = (parent: string): readonly RecordRow[] =>
        books.filter((row) => show(row['parent_portfolio_id']) === parent).sort(byName);
    const roots = portfolios
        .filter((row) => !ids.has(show(row['parent_portfolio_id'])))
        .sort(byName);
    const lines: TreeLine[] = [];
    const walk = (row: RecordRow, depth: number, seen: ReadonlySet<string>): void => {
        const id = show(row['id']);
        const childPortfolios = under(id).filter((child) => !seen.has(show(child['id'])));
        const childBooks = booksOf(id);
        lines.push({
            kind: 'portfolio',
            row,
            depth,
            branches: childPortfolios.length + childBooks.length > 0,
        });
        if (closed.has(id)) return;
        const next = new Set([...seen, id]);
        for (const child of childPortfolios) walk(child, depth + 1, next);
        for (const book of childBooks) {
            lines.push({ kind: 'book', row: book, depth: depth + 1, branches: false });
        }
    };
    const reached = new Set<string>();
    const reach = (row: RecordRow): void => {
        const id = show(row['id']);
        if (reached.has(id)) return;
        reached.add(id);
        for (const child of under(id)) reach(child);
    };
    for (const root of roots) reach(root);
    const stranded: RecordRow[] = [];
    for (const row of [...portfolios].sort(byName)) {
        if (reached.has(show(row['id']))) continue;
        stranded.push(row);
        reach(row);
    }
    for (const root of [...roots, ...stranded]) walk(root, 0, new Set());
    return lines;
}

/**
 * Every portfolio of the party the session acts in, with the portfolios and
 * the books under it. The tree is for reading: a name opens the record's page,
 * and nothing is changed here.
 */
export function PortfolioTreePage(): ReactNode {
    const { t } = useTranslation();
    const party = usePartyWords();
    const portfolios = useRecords(PORTFOLIOS);
    const books = useRecords(BOOKS);
    const [closed, setClosed] = useState<ReadonlySet<string>>(new Set());
    const crumbs = [...useAreaRoot('refdata'), { label: t('refdata.portfolios.tree.title') }];
    const all = portfolios.data ?? [];
    const lines = treeLines(all, books.data ?? [], closed);
    const toggle = (id: string): void => {
        const next = new Set(closed);
        if (!next.delete(id)) next.add(id);
        setClosed(next);
    };
    const failure = portfolios.error ?? books.error;

    return (
        <div className="space-y-4">
            <div>
                <Crumbs parts={crumbs} />
                <PageHeader
                    title={t('refdata.portfolios.tree.title')}
                    description={t('refdata.portfolios.tree.lead', { party })}
                    actions={
                        <div className="flex flex-wrap items-start justify-end gap-2">
                            <Button onClick={() => setClosed(new Set())}>
                                {t('refdata.portfolios.tree.openAll')}
                            </Button>
                            <Button
                                onClick={() =>
                                    setClosed(new Set(all.map((row) => show(row['id']))))
                                }
                            >
                                {t('refdata.portfolios.tree.closeAll')}
                            </Button>
                            <RefreshQueries
                                keys={[
                                    ['records', PORTFOLIOS],
                                    ['records', BOOKS],
                                ]}
                            />
                        </div>
                    }
                />
            </div>
            {failure !== null && <Notice tone="error">{failure.message}</Notice>}
            {failure === null && (portfolios.isPending || books.isPending) && (
                <p className="text-sm text-ink-muted" role="status">
                    {t('common.loading')}
                </p>
            )}
            {failure === null && !portfolios.isPending && !books.isPending && all.length === 0 && (
                <Notice tone="info">{t('refdata.portfolios.tree.empty')}</Notice>
            )}
            {failure === null && all.length > 0 && !books.isPending && (
                <>
                    <div className="overflow-x-auto rounded-md border border-line">
                        <table className="w-full text-left text-sm">
                            <caption className="sr-only">
                                {t('refdata.portfolios.tree.caption')}
                            </caption>
                            <thead>
                                <tr className="border-b border-line bg-surface-2 text-xs uppercase tracking-wide text-ink-faint">
                                    <th className="px-3 py-2 font-medium">
                                        {t('refdata.portfolios.tree.name')}
                                    </th>
                                    <th className="px-3 py-2 font-medium">
                                        {t('refdata.portfolios.tree.kind')}
                                    </th>
                                    <th className="px-3 py-2 font-medium">
                                        {t('refdata.fields.status')}
                                    </th>
                                    <th className="px-3 py-2 font-medium">
                                        {t('refdata.fields.purpose_type')}
                                    </th>
                                </tr>
                            </thead>
                            <tbody>
                                {lines.map((line) => (
                                    <TreeRow
                                        key={`${line.kind}-${show(line.row['id'])}`}
                                        line={line}
                                        open={!closed.has(show(line.row['id']))}
                                        onToggle={toggle}
                                    />
                                ))}
                            </tbody>
                        </table>
                    </div>
                    <p className="text-sm text-ink-muted">
                        {t('refdata.portfolios.tree.count', {
                            portfolios: all.length,
                            books: (books.data ?? []).length,
                        })}
                    </p>
                </>
            )}
        </div>
    );
}

function TreeRow({
    line,
    open,
    onToggle,
}: {
    readonly line: TreeLine;
    readonly open: boolean;
    readonly onToggle: (id: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    const id = show(line.row['id']);
    const name = show(line.row['name']);
    const portfolio = line.kind === 'portfolio';
    return (
        <tr className="border-b border-line last:border-0">
            <td className="px-3 py-2">
                <span
                    className="inline-flex items-center gap-2"
                    style={{ paddingLeft: `${line.depth * 1.5}rem` }}
                >
                    {line.branches ? (
                        <button
                            type="button"
                            aria-expanded={open}
                            aria-label={t(
                                open
                                    ? 'refdata.portfolios.tree.close'
                                    : 'refdata.portfolios.tree.open',
                                { name },
                            )}
                            onClick={() => onToggle(id)}
                            className="inline-flex h-5 w-5 items-center justify-center rounded-sm text-ink-muted hover:text-ink focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/40"
                        >
                            {open ? '▾' : '▸'}
                        </button>
                    ) : (
                        <span aria-hidden className="inline-block h-5 w-5" />
                    )}
                    <RecordLink to={portfolio ? portfolioPath(id) : bookPath(id)}>
                        {name}
                    </RecordLink>
                </span>
            </td>
            <td className="px-3 py-2">
                <Tag tone={portfolio ? 'accent' : 'neutral'}>
                    {t(
                        portfolio
                            ? 'refdata.portfolios.tree.kindPortfolio'
                            : 'refdata.portfolios.tree.kindBook',
                    )}
                </Tag>
            </td>
            <td className="px-3 py-2">
                <StatusTag status={show(line.row[portfolio ? 'status' : 'book_status'])} />
            </td>
            <td className="px-3 py-2 text-ink">
                {portfolio ? (
                    <ClassifiedValue list="purpose-type" code={show(line.row['purpose_type'])} />
                ) : (
                    <ClassifiedValue
                        list="book-purpose-type"
                        code={show(line.row['book_purpose_type'])}
                    />
                )}
            </td>
        </tr>
    );
}
