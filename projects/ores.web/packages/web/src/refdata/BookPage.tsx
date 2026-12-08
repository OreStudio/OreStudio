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
import type { ReactNode } from 'react';
import { Link, useParams } from 'react-router';
import type { Book } from '@ores/wire-protocol/generated/refdata/domain/book';
import { useHolds } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { books } from '../api/books.js';
import { productApprovals } from '../api/productApprovals.js';
import { productPath } from '../api/products.js';
import { useTranslation } from '../i18n/Provider.js';
import { Crumbs } from './shared.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { useAreaParts } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import { ProductSubsetPanel, writeProductSet } from './ProductSetPanel.js';
import { markStale, show, useRecordPermissions, useRecords } from './records.js';
import { useRecordStore } from './store.js';
import { Fact, Notice, Tag } from '../ui/Primitives.js';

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
                        const written = await books.writeBook(
                            { ...book, restricts_product_types: change.restrict },
                            book.version,
                            { reason_code: RECTIFICATION, commentary: '' },
                        );
                        if (!written.success) {
                            throw new Error(
                                written.message === '' ? written.code : written.message,
                            );
                        }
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
 * One book: what it is called, which portfolio it sits in, the codes that say
 * what it is for, and the product types it may carry. A trade's book link lands
 * here, and the page has no tab bar, so the approval panel sits under the facts.
 */
export function BookPage(): ReactNode {
    const { t } = useTranslation();
    const { id = '' } = useParams();
    const open = useQuery({
        queryKey: ['books', id],
        queryFn: () => books.one(id),
        enabled: id !== '',
    });
    const trail = useAreaParts('refdata', t('refdata.books.title'));

    if (open.isPending) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={trail} />}
                title={t('refdata.books.title')}
                description={t('refdata.books.lead')}
            >
                <p className="text-sm text-ink-muted" role="status">
                    {t('common.loading')}
                </p>
            </ScreenFrame>
        );
    }

    if (open.isError) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={[...trail, { label: id }]} />}
                title={t('refdata.books.title')}
                description={t('refdata.books.lead')}
            >
                <div className="space-y-3">
                    <Notice tone="info">{t('refdata.books.notFound')}</Notice>
                    <Link
                        to={PATHS.refdata}
                        className="text-sm text-accent hover:text-accent-bright"
                    >
                        {t('refdata.books.backToRefdata')}
                    </Link>
                </div>
            </ScreenFrame>
        );
    }

    const { book, portfolio } = open.data;
    return (
        <ScreenFrame
            trail={<Crumbs parts={[...trail, { label: book.name }]} />}
            title={book.name}
            description={portfolio === null ? '' : portfolio.name}
        >
            <div className="space-y-4">
                <dl className="grid grid-cols-2 gap-4 md:grid-cols-4">
                    <Fact label={t('refdata.books.name')} value={book.name} />
                    <Fact label={t('refdata.books.portfolio')} value={portfolio?.name ?? ''} />
                    <Fact label={t('refdata.books.status')}>
                        <Tag tone={book.book_status === 'Active' ? 'up' : 'muted'}>
                            {book.book_status}
                        </Tag>
                    </Fact>
                    <Fact label={t('refdata.books.purpose')} value={book.book_purpose_type} />
                    <Fact
                        label={t('refdata.books.regulatoryType')}
                        value={book.regulatory_book_type}
                    />
                    <Fact label={t('refdata.books.currency')} value={book.functional_currency} />
                    <Fact label={t('refdata.books.costCenter')} value={book.cost_center} />
                    <Fact label={t('refdata.books.glAccount')} value={book.gl_account_ref} />
                </dl>
                <BookProductTypes book={book} />
            </div>
        </ScreenFrame>
    );
}
