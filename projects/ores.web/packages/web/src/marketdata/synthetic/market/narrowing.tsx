/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { useState, type ReactNode } from 'react';
import { useSearchParams } from 'react-router';
import { useTranslation } from '../../../i18n/Provider.js';
import { DEFAULT_PAGE_SIZE, Pager, usePaging } from '../../../ui/Pager.js';
import { Input } from '../../../ui/Primitives.js';
import { MicroLabel, Segmented } from './MarketCard.js';

/**
 * The filters the lists of the simulated market share, and their pages.
 *
 * Every list narrows by asset class and by a part of a name; a list of latent
 * objects narrows by kind and by grade too. The filters live in the address, so
 * a link carries them and the back button restores them; the page and its size
 * do not. A list holds its rows whole, so it filters and pages them here, with
 * the pager every list draws, and a change of filter goes back to the first page.
 */

const FIELD = 'marketdata.market.narrow';

/** The address parameter of each filter. */
export const NARROW_PARAMS = {
    assetClass: 'class',
    kind: 'kind',
    grade: 'grade',
    name: 'name',
} as const;

export type NarrowParam = keyof typeof NARROW_PARAMS;

/** What a list is narrowed to; an empty value narrows nothing. */
export interface Narrowing {
    readonly assetClass: string;
    readonly kind: string;
    readonly grade: string;
    readonly name: string;
    readonly set: (param: NarrowParam, value: string) => void;
}

const ALL = 'all';

export function useNarrowing(): Narrowing {
    const [search, setSearch] = useSearchParams();
    const read = (param: NarrowParam): string => search.get(NARROW_PARAMS[param]) ?? '';
    return {
        assetClass: read('assetClass'),
        kind: read('kind'),
        grade: read('grade'),
        name: read('name'),
        set: (param, value) =>
            setSearch(
                (was) => {
                    const next = new URLSearchParams(was);
                    if (value === '' || value === ALL) {
                        next.delete(NARROW_PARAMS[param]);
                    } else {
                        next.set(NARROW_PARAMS[param], value);
                    }
                    return next;
                },
                { replace: true },
            ),
    };
}

/** Whether a name holds the words asked for, in any case. */
export function nameMatches(name: string, wanted: string): boolean {
    return name.toLowerCase().includes(wanted.trim().toLowerCase());
}

/** Whether a value passes a filter that is either empty or names it. */
export function chosen(value: string, wanted: string): boolean {
    return wanted === '' || value === wanted;
}

/**
 * The bar of filters of a list. A choice with fewer than two options narrows
 * nothing, so it is not drawn, unless the address sets it: then it is drawn so
 * the filter can be cleared.
 */
export function NarrowBar({
    narrowing,
    classes,
    kinds = [],
    grades = [],
    kindName,
    gradeName,
    children,
}: {
    readonly narrowing: Narrowing;
    readonly classes: readonly string[];
    readonly kinds?: readonly string[];
    readonly grades?: readonly string[];
    readonly kindName?: (kind: string) => string;
    readonly gradeName?: (grade: string) => string;
    readonly children?: ReactNode;
}): ReactNode {
    const { t } = useTranslation();
    const choice = (
        param: NarrowParam,
        options: readonly string[],
        nameOf: (option: string) => string,
    ): ReactNode => {
        const value = narrowing[param];
        if (options.length < 2 && value === '') return null;
        const label = t(`${FIELD}.${param}`);
        return (
            <span className="flex items-center gap-2.5">
                <MicroLabel>{label}</MicroLabel>
                <Segmented
                    label={label}
                    options={[ALL, ...options]}
                    value={value === '' ? ALL : value}
                    onChange={(option) => narrowing.set(param, option)}
                    titleOf={(option) => (option === ALL ? t(`${FIELD}.all`) : nameOf(option))}
                />
            </span>
        );
    };
    return (
        <div className="flex flex-wrap items-center gap-2.5">
            {choice('assetClass', classes, (option) => t(`marketdata.market.classes.${option}`))}
            {choice('kind', kinds, kindName ?? ((option) => option))}
            {choice('grade', grades, gradeName ?? ((option) => option))}
            <span className="w-56">
                <Input
                    type="search"
                    value={narrowing.name}
                    onChange={(event) => narrowing.set('name', event.target.value)}
                    placeholder={t(`${FIELD}.name`)}
                    aria-label={t(`${FIELD}.name`)}
                />
            </span>
            {children}
        </div>
    );
}

/**
 * One page of the rows a list holds whole, and the size of a page. The filters
 * are the values the list narrows its rows by; a change of any is a new list.
 */
export function usePagedRows<Row>(
    rows: readonly Row[],
    filters: readonly string[],
): ReturnType<typeof usePaging<Row>> & {
    readonly pageSize: number;
    readonly setPageSize: (pageSize: number) => void;
} {
    const [pageSize, setPageSize] = useState<number>(DEFAULT_PAGE_SIZE);
    const paged = usePaging(rows, pageSize);
    const narrowedBy = filters.join('\n');
    const [pagedFor, setPagedFor] = useState(narrowedBy);
    if (pagedFor !== narrowedBy) {
        setPagedFor(narrowedBy);
        paged.move(0);
    }
    return { ...paged, pageSize, setPageSize };
}

/** The way to the other pages of a list, once it holds more than one. */
export function RowsPager({
    paged,
}: {
    readonly paged: ReturnType<typeof usePagedRows<unknown>>;
}): ReactNode {
    const { t } = useTranslation();
    if (paged.total <= DEFAULT_PAGE_SIZE) return null;
    return (
        <Pager
            offset={paged.offset}
            shown={paged.shown}
            total={paged.total}
            pageSize={paged.pageSize}
            showing={t(`${FIELD}.showing`, {
                first: String(paged.offset + 1),
                last: String(paged.offset + paged.shown),
                total: String(paged.total),
            })}
            onMove={paged.move}
            onPageSize={paged.setPageSize}
        />
    );
}
