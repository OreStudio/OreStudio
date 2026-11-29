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

import type { ReactNode } from 'react';
import { useState } from 'react';
import { Crumbs } from '../refdata/shared.js';
import { Button, Notice, PageHeader, Tag } from '../ui/Primitives.js';

/**
 * A prototype of the market data and trading health screen.
 *
 * It answers one question: of the trades this deployment holds, which cannot be
 * valued, what is each one missing, and what would settle it. The data is a
 * fixture taken from the 2026-11-29 Acme provisioning, so the numbers are the
 * ones the investigation found rather than invented ones; nothing here reads the
 * bus.
 *
 * Three journeys are drawn, and each is one click:
 *
 * 1. *Where are the breaks?* The strip at the top counts the population by
 *    outcome and by cause; a cause filters the list below it.
 * 2. *Which trades, in which books?* The breaks table opens the trades behind a
 *    cause, with the books they sit in; a book chip narrows them.
 * 3. *What is missing for this one?* A trade opens its requirements, each with
 *    the cause and the remedy that would settle it.
 */

interface Missing {
    readonly element: string;
    readonly cause: string;
}

interface Break {
    readonly trade: string;
    readonly party: string;
    readonly book: string;
    readonly missing: readonly Missing[];
}

interface CauseGroup {
    readonly cause: string;
    readonly trades: number;
    readonly remedy: string;
    readonly where: string;
    readonly examples: readonly Break[];
}

/** The population as the provisioning left it. */
const POPULATION = {
    asOf: '2026-11-29',
    booked: 1247,
    valued: 1190,
    cannot: 57,
};

const GROUPS: readonly CauseGroup[] = [
    {
        cause: 'A curve the party does not hold',
        trades: 41,
        remedy: 'build_curve',
        where: 'the party holds no surface blueprint',
        examples: [
            {
                trade: 'POP4H2K7…',
                party: 'ACCOUK',
                book: 'GBP Vanilla Swaps',
                missing: [
                    {
                        element: 'oresmd://ir/GBP?type=curve&curve_id=GBP-LIBOR-6M&kind=swaption',
                        cause: 'no_series',
                    },
                    {
                        element: 'oresmd://ir/GBP?type=curve&curve_id=GBP-LIBOR-3M&kind=capfloor',
                        cause: 'no_series',
                    },
                ],
            },
            {
                trade: 'POP8J3M1…',
                party: 'ACCOUS',
                book: 'USD Vanilla Swaps',
                missing: [
                    {
                        element: 'oresmd://ir/USD?type=curve&curve_id=USD-LIBOR-1M&kind=swaption',
                        cause: 'no_series',
                    },
                ],
            },
        ],
    },
    {
        cause: 'An overnight curve with no point at the as-of',
        trades: 10,
        remedy: 'extend_series',
        where: 'the series exists, the point does not',
        examples: [
            {
                trade: 'POP1Z9Q4…',
                party: 'ACCOHK',
                book: 'HKD Vanilla Swaps',
                missing: [
                    {
                        element:
                            'oresmd://ir/HKD?type=series&instrument=zero&quote=rate&curve_id=HKD1D&day_counter=ACT/365.FIXED',
                        cause: 'no_point',
                    },
                ],
            },
        ],
    },
    {
        cause: 'A bond fixing with no series',
        trades: 6,
        remedy: 'fix_reference_data',
        where: 'three securities have no fixing item',
        examples: [
            {
                trade: 'POP7T2B6…',
                party: 'ACCOUS',
                book: 'Liquidity Buffer Bonds',
                missing: [
                    {
                        element: 'oresmd://security/POP1ZIJUHJ9T8?type=fixing&index=bond',
                        cause: 'no_series',
                    },
                ],
            },
        ],
    },
];

const BOOKS = [
    { book: 'GBP Vanilla Swaps', trades: 24 },
    { book: 'USD Vanilla Swaps', trades: 17 },
    { book: 'HKD Vanilla Swaps', trades: 10 },
    { book: 'Liquidity Buffer Bonds', trades: 6 },
];

/** One figure of the population, as a report's masthead states it. */
function Figure({
    label,
    value,
    tone,
}: {
    readonly label: string;
    readonly value: string;
    readonly tone?: 'down' | 'warn' | 'up';
}): ReactNode {
    const colour =
        tone === 'down'
            ? 'text-down'
            : tone === 'warn'
              ? 'text-warn'
              : tone === 'up'
                ? 'text-up'
                : '';
    return (
        <div>
            <div className="text-xs uppercase tracking-wide text-ink-faint">{label}</div>
            <div className={`text-2xl tabular-nums ${colour}`}>{value}</div>
        </div>
    );
}

/**
 * The screen: a population strip, the breaks by cause, and the trades behind the
 * cause a person opens.
 */
export function MarketDataHealth(): ReactNode {
    const [cause, setCause] = useState<string>();
    const [book, setBook] = useState<string>();
    const [trade, setTrade] = useState<string>();

    const group = GROUPS.find((one) => one.cause === cause);
    const showing = group?.examples.filter((one) => book === undefined || one.book === book) ?? [];

    return (
        <div className="space-y-6">
            <div>
                <Crumbs
                    parts={[{ label: 'Home', to: '/' }, { label: 'Prototype: market data health' }]}
                />
                <PageHeader
                    title="Market data and trading"
                    description="What this deployment holds, what it cannot value, and what each break needs. Prototype: fixtures from the 2026-11-29 provisioning, nothing read from the bus."
                />
            </div>

            <Notice tone="info">
                This is a prototype of the screen, for deciding its shape. The links are inert and
                the data is fixed.
            </Notice>

            <div className="card grid gap-6 p-6 sm:grid-cols-4">
                <Figure label="As of" value={POPULATION.asOf} />
                <Figure label="Trades booked" value={POPULATION.booked.toLocaleString('en')} />
                <Figure
                    label="Can be valued"
                    value={POPULATION.valued.toLocaleString('en')}
                    tone="up"
                />
                <Figure label="Cannot be valued" value={`${POPULATION.cannot}`} tone="down" />
            </div>

            <section className="space-y-2">
                <h2 className="text-sm font-semibold">Where the breaks are</h2>
                <ul className="space-y-2">
                    {GROUPS.map((one) => (
                        <li key={one.cause}>
                            <button
                                type="button"
                                onClick={() => {
                                    setCause(one.cause);
                                    setBook(undefined);
                                    setTrade(undefined);
                                }}
                                className={`flex w-full flex-wrap items-center justify-between gap-3 rounded-md border px-3 py-2 text-left ${
                                    one.cause === cause
                                        ? 'border-accent bg-accent/10'
                                        : 'border-line hover:border-accent/50'
                                }`}
                            >
                                <span className="flex flex-wrap items-center gap-2">
                                    <Tag tone="down">{`${one.trades} trades`}</Tag>
                                    <span className="text-sm">{one.cause}</span>
                                </span>
                                <span className="text-xs text-ink-muted">
                                    <span className="font-mono">{one.remedy}</span> — {one.where}
                                </span>
                            </button>
                        </li>
                    ))}
                </ul>
            </section>

            <section className="grid gap-6 lg:grid-cols-3">
                <div className="card p-6 lg:col-span-1">
                    <h2 className="mb-2 text-sm font-semibold">Books affected</h2>
                    <ul className="space-y-1">
                        {BOOKS.map((one) => (
                            <li key={one.book}>
                                <button
                                    type="button"
                                    onClick={() =>
                                        setBook(one.book === book ? undefined : one.book)
                                    }
                                    className={`flex w-full items-center justify-between rounded px-2 py-1 text-left text-sm ${
                                        one.book === book
                                            ? 'bg-accent/10 text-accent-bright'
                                            : 'hover:bg-line-subtle'
                                    }`}
                                >
                                    <span>{one.book}</span>
                                    <span className="tabular-nums text-ink-faint">
                                        {one.trades}
                                    </span>
                                </button>
                            </li>
                        ))}
                    </ul>
                </div>

                <div className="card p-6 lg:col-span-2">
                    <h2 className="mb-1 text-sm font-semibold">
                        Trades that cannot be valued
                        {group !== undefined && (
                            <span className="ml-2 text-xs text-ink-muted">{group.cause}</span>
                        )}
                    </h2>
                    {group === undefined ? (
                        <p className="text-sm text-ink-muted">
                            Open a cause above to see the trades it leaves out.
                        </p>
                    ) : showing.length === 0 ? (
                        <p className="text-sm text-ink-muted">
                            No trade of that book is in this cause.
                        </p>
                    ) : (
                        <ul className="divide-y divide-line">
                            {showing.map((one) => (
                                <li key={one.trade} className="py-2">
                                    <button
                                        type="button"
                                        onClick={() =>
                                            setTrade(one.trade === trade ? undefined : one.trade)
                                        }
                                        className="flex w-full flex-wrap items-center justify-between gap-2 text-left"
                                    >
                                        <span className="flex items-center gap-2 text-sm">
                                            <span className="font-mono">{one.trade}</span>
                                            <span className="text-ink-muted">{one.book}</span>
                                            <Tag small>{one.party}</Tag>
                                        </span>
                                        <span className="text-xs text-ink-muted">
                                            {one.missing.length} element(s) missing
                                        </span>
                                    </button>
                                    {one.trade === trade && (
                                        <ul className="mt-2 space-y-1 border-l border-line-subtle pl-3">
                                            {one.missing.map((missing) => (
                                                <li
                                                    key={missing.element}
                                                    className="text-xs text-ink-muted"
                                                >
                                                    <span className="font-mono">
                                                        {missing.element}
                                                    </span>
                                                    <span className="ml-2 text-warn">
                                                        {missing.cause}
                                                    </span>
                                                    <span className="ml-2 text-ink-faint">
                                                        → {group.remedy}
                                                    </span>
                                                </li>
                                            ))}
                                        </ul>
                                    )}
                                </li>
                            ))}
                        </ul>
                    )}
                </div>
            </section>

            <section className="card p-6">
                <h2 className="mb-2 text-sm font-semibold">
                    The journeys this screen has to carry
                </h2>
                <ol className="list-decimal space-y-1 pl-5 text-sm text-ink-muted">
                    <li>
                        After a provisioning finishes: land here, read the four figures, and open
                        each cause to see the trades and the remedy.
                    </li>
                    <li>
                        A person fixes one thing — publishes the GBP swaption surface, backfills
                        HKD1D — and asks the screen again: the cause should shrink, and the trades
                        it frees should leave the list.
                    </li>
                    <li>
                        A trader books a trade and asks the same question of one trade: the trade
                        page shows this answer for its own as-of, not the provisioning&apos;s.
                    </li>
                    <li>
                        Ops watches the count over days: a cause that grows is the signal, not a
                        single run&apos;s failure.
                    </li>
                </ol>
                <div className="mt-4 flex gap-2">
                    <Button size="sm" variant="secondary">
                        Check now
                    </Button>
                    <Button size="sm" variant="ghost">
                        Export the breaks
                    </Button>
                </div>
                <p className="mt-2 text-xs text-ink-faint">
                    Both are inert in the prototype. The first is the run this screen is drawn from;
                    the second is the list a person takes to whoever owns the data.
                </p>
            </section>
        </div>
    );
}
