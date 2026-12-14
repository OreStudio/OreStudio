/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil -*-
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
 */
import { readFileSync } from 'node:fs';
import type { QueryClient } from '@tanstack/react-query';
import { Route } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { TradePageRecord } from '../api/trades.js';
import { renderRecords } from '../refdata/testSupport.js';
import { textOf } from '../textOf.js';
import { instrumentTermsOf } from './instrumentTerms.js';
import { TradePage } from './TradePage.js';

type Json = Readonly<Record<string, unknown>>;

/** What the route answers for a trade: its terms and the parts of its instrument. */
interface Answer {
    readonly terms: Json;
    readonly parts: Readonly<Record<string, readonly Json[]>>;
}

/**
 * One trade of every family the catalogue routes to a table, booked and read
 * back by the trading service. The core suite's hidden case
 * write_the_terms_of_every_held_type_for_the_trade_page writes it.
 */
const FIXTURE = JSON.parse(
    readFileSync(new URL('./instrumentTermsFixture.json', import.meta.url), 'utf8'),
) as Readonly<Record<string, Answer>>;

const ID = '01a2761d-388d-782d-be45-21eafd9f1e81';

function record(tradeType: string, answer: Answer): TradePageRecord {
    return {
        trade: { id: ID, instrument_type: tradeType },
        routed: true,
        refused: false,
        terms: answer.terms,
        parts: answer.parts,
        identifiers: [],
        roles: [],
        booking: null,
        links: { from: [], to: [] },
        structures: [],
        history: [],
    } as unknown as TradePageRecord;
}

function instrumentTab(tradeType: string, answer: Answer): string {
    return textOf(
        renderRecords(
            `/trading/trades/${ID}?tab=instrument`,
            [],
            <Route path="/trading/trades/:id" element={<TradePage />} />,
            (client: QueryClient) => client.setQueryData(['trades', ID], record(tradeType, answer)),
        ),
    );
}

describe('the instrument tab', () => {
    it('holds a fixture of every family the catalogue routes to a table', () => {
        expect(Object.keys(FIXTURE)).toHaveLength(44);
    });

    it.each(Object.entries(FIXTURE))('states every term of a %s', (tradeType, answer) => {
        const words = instrumentTab(tradeType, answer);
        const read = instrumentTermsOf(answer.terms, answer.parts);

        expect(read.facts.length).toBeGreaterThan(0);
        for (const fact of read.facts) {
            expect(words).toContain(fact.value);
        }
        for (const table of read.tables) {
            expect(words).toContain(table.label);
            for (const column of table.columns) {
                expect(words).toContain(column.label);
            }
        }
    });

    it('states the two amounts of an FX forward, each in its currency', () => {
        const answer = FIXTURE['FxForward']!;
        const words = instrumentTab('FxForward', answer);
        const terms = answer.terms;

        expect(words).toContain(`${terms['bought_amount']} ${terms['bought_currency']}`);
        expect(words).toContain(`${terms['sold_amount']} ${terms['sold_currency']}`);
    });

    it("states a bond's notional and its issue", () => {
        const answer = FIXTURE['Bond']!;
        const words = instrumentTab('Bond', answer);
        const instrument = answer.terms['instrument'] as Json;
        const issue = answer.terms['issue'] as Json;

        expect(words).toContain(String(instrument['notional']));
        expect(words).toContain(String(issue['security_id']));
    });

    it("states a bond's legs, one row each", () => {
        const words = instrumentTab('Bond', {
            terms: {
                instrument: { issue_id: ID, notional: '7598694.59' },
                issue: { issue_id: ID, security_id: 'd7eac4de-4066-5f9b-b35b-cdefff9c78d4' },
                bond_legs: [
                    {
                        payer: false,
                        leg_type: 'Fixed',
                        currency: 'USD',
                        payment_convention: 'F',
                        day_counter: 'ACT/ACT',
                        schedule: { rules: [], dates: [] },
                    },
                ],
            },
            parts: {},
        });

        expect(words).toContain('Bond legs');
        expect(words).toContain('Leg type');
        expect(words).toContain('Day counter');
        expect(words).toContain('d7eac4de-4066-5f9b-b35b-cdefff9c78d4');
    });
});
