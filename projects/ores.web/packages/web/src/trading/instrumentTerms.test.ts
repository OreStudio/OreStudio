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
import { describe, expect, it } from 'vitest';
import { instrumentTermsOf, labelOf } from './instrumentTerms.js';

const identity = {
    trade_id: '01a2761d-388d-782d-be45-21eafd9f1e81',
    trade_activity_id: '01a2761d-36fa-7337-946b-2723d1c9b22c',
    party_id: 'e8351bbb-38a8-4e36-a04a-225048160138',
    trade_type_code: 'FxForward',
};
const audit = { version: 1, modified_by: 'trader', change_reason_code: 'system.test' };

describe('instrumentTermsOf', () => {
    it('states a flat family row as its terms, without its keys or its audit', () => {
        const read = instrumentTermsOf(
            {
                identity,
                bought_currency: 'EUR',
                bought_amount: '1000000',
                sold_currency: 'USD',
                sold_amount: '1085000',
                value_date: '2027-03-17',
                settlement_currency: null,
                description: '',
                audit,
            },
            {},
        );
        expect(read.facts.map((fact) => fact.key)).toEqual([
            'bought_currency',
            'bought_amount',
            'sold_currency',
            'sold_amount',
            'value_date',
        ]);
        expect(read.groups).toEqual([]);
        expect(read.tables).toEqual([]);
    });

    it('states a bond as its instrument, with its issue beside it', () => {
        const read = instrumentTermsOf(
            {
                instrument: {
                    identity,
                    issue_id: '01a2761d-4a00-7000-8000-000000000001',
                    notional: '5000000',
                    long_short: 'Long',
                },
                issue: {
                    issue_id: '01a2761d-4a00-7000-8000-000000000001',
                    security_id: 'XS0001',
                    calendar: 'TARGET',
                },
                call_dates: [],
                option: null,
            },
            {},
        );
        expect(read.facts.map((fact) => fact.key)).toEqual(['notional', 'long_short']);
        expect(read.groups).toEqual([
            {
                key: 'issue',
                label: 'Issue',
                facts: [
                    { key: 'security_id', label: 'Security id', value: 'XS0001' },
                    { key: 'calendar', label: 'Calendar', value: 'TARGET' },
                ],
            },
        ]);
        expect(read.tables).toEqual([]);
    });

    it("states a bond's legs as a table, one row each", () => {
        const read = instrumentTermsOf(
            {
                instrument: { identity, notional: '7598694.59' },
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
            {},
        );
        expect(read.tables).toEqual([
            {
                key: 'bond_legs',
                label: 'Bond legs',
                columns: [
                    { key: 'payer', label: 'Payer', value: '' },
                    { key: 'leg_type', label: 'Leg type', value: '' },
                    { key: 'currency', label: 'Currency', value: '' },
                    { key: 'payment_convention', label: 'Payment convention', value: '' },
                    { key: 'day_counter', label: 'Day counter', value: '' },
                ],
                rows: [['No', 'Fixed', 'USD', 'F', 'ACT/ACT']],
            },
        ]);
    });

    it('states each part as a table with a column for every term a row states', () => {
        const read = instrumentTermsOf(
            { identity, start_date: '2025-01-15', maturity_date: '2030-01-15' },
            {
                swap_legs: [
                    { trade_id: 'a', leg_number: 1, leg_type: 'Fixed', payer: true },
                    { trade_id: 'a', leg_number: 2, leg_type: 'Floating', index: 'EUR-EURIBOR-6M' },
                ],
            },
        );
        expect(read.tables).toEqual([
            {
                key: 'swap_legs',
                label: 'Swap legs',
                columns: [
                    { key: 'leg_number', label: 'Leg number', value: '' },
                    { key: 'leg_type', label: 'Leg type', value: '' },
                    { key: 'payer', label: 'Payer', value: '' },
                    { key: 'index', label: 'Index', value: '' },
                ],
                rows: [
                    ['1', 'Fixed', 'Yes', ''],
                    ['2', 'Floating', '', 'EUR-EURIBOR-6M'],
                ],
            },
        ]);
    });

    it('states a composite with the instruments of its components as parts', () => {
        const read = instrumentTermsOf(
            { identity, currency: 'EUR', notional_currency: 'EUR' },
            {
                fx_forward_instruments: [
                    { identity, bought_currency: 'EUR', bought_amount: '1', audit },
                ],
                equity_option_instruments: [{ identity, underlying: 'RIC:.SPX', audit }],
            },
        );
        expect(read.facts.map((fact) => fact.key)).toEqual(['currency', 'notional_currency']);
        expect(read.tables.map((table) => table.key)).toEqual([
            'fx_forward_instruments',
            'equity_option_instruments',
        ]);
    });

    it('leaves out a part whose rows state no term', () => {
        const read = instrumentTermsOf({ identity }, { structure_members: [{ trade_id: 'a' }] });
        expect(read.tables).toEqual([]);
    });
});

describe('labelOf', () => {
    it('reads a member as a sentence', () => {
        expect(labelOf('bought_amount')).toBe('Bought amount');
        expect(labelOf('notional')).toBe('Notional');
    });
});
