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
 */
import { describe, expect, it } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { CalibratedFeed, Calibration, IrCurveCoverageRow } from '../../api/client.js';
import { TranslationProvider } from '../../i18n/Provider.js';
import {
    CALIBRATION_REASON,
    IR_CALIBRATED_CLASS,
    advance,
    calibrationEntries,
    moveProvider,
    needsAttention,
    needsRestart,
    outcomeOf,
    runCounts,
    runOf,
    toneOf,
    vendorOf,
    visibleFeeds,
    windowReturns,
} from './calibration.js';
import { CalibrationFeedPage, CalibrationPage, CalibrationPolicyPage } from './CalibrationPages.js';

const EURUSD = '11111111-1111-4111-8111-111111111111';
const AUDUSD = '22222222-2222-4222-8222-222222222222';
const GBPUSD = '33333333-3333-4333-8333-333333333333';

const start = {
    from_fixing: false,
    item: '',
    provider_code: '',
    vendor_id: '',
    value: '',
    inverted: false,
    fixing_date: null,
    received_at: null,
    window_days: 0,
    used: 0,
    hourly_spread: null,
    note: '',
    dispersion: [],
};

const eurusd: CalibratedFeed = {
    config_id: EURUSD,
    source_name: 'synthetic.eurusd',
    base_currency_code: 'EUR',
    quote_currency_code: 'USD',
    explicit_items: false,
    window_days_override: null,
    refused: false,
    start: {
        ...start,
        from_fixing: true,
        item: 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD',
        provider_code: 'ecb',
        value: '1.0841',
        fixing_date: '2026-10-30',
        window_days: 90,
        used: 63,
        hourly_spread: 0.0004,
        daily_spread: 0.0042,
    },
    candidates: [
        {
            item: 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD',
            provider_code: 'ecb',
            inverted: false,
            rank: 1,
            state: 'chosen',
            reason: 'the first candidate with a fixing',
        },
        {
            item: 'oresmd://fx/USD?type=fixing&index=fx&source=IMF&ccy=EUR',
            provider_code: 'imf',
            inverted: true,
            rank: 2,
            state: 'not_reached',
            reason: 'a candidate ranked higher was chosen',
        },
    ],
};

const audusd: CalibratedFeed = {
    ...eurusd,
    config_id: AUDUSD,
    source_name: 'synthetic.audusd',
    base_currency_code: 'AUD',
    start: { ...start, note: 'The config names no fixing item, and no series covers its pair.' },
    candidates: [],
};

const gbpusd: CalibratedFeed = {
    ...eurusd,
    config_id: GBPUSD,
    source_name: 'synthetic.gbpusd',
    base_currency_code: 'GBP',
    explicit_items: true,
};

/** The instant of a sample, as the generator states it. */
const AS_OF = '2026-11-01T10:00:00.000000Z';

const usdCurve: IrCurveCoverageRow = {
    currency_code: 'USD',
    config_id: '44444444-4444-4444-8444-444444444444',
    source_name: 'synthetic.rates.usd.sofr',
    provider_code: 'fred',
    bootstrap_config_id: '55555555-5555-4555-8555-555555555555',
    bootstrap_config_name: 'USD SOFR curve',
    latent_health: 'green',
    latent_observed_at: AS_OF,
    gap: '',
    gap_reason: '',
    curves: [
        {
            bootstrap_config_id: '55555555-5555-4555-8555-555555555555',
            name: 'USD SOFR curve',
            role: 'FUNDING',
            index_tenor: '',
            discount_curve_name: '',
        },
        {
            bootstrap_config_id: '77777777-7777-4777-8777-777777777777',
            name: 'USD-LIBOR-3M',
            role: 'PROJECTION',
            index_tenor: '3M',
            discount_curve_name: 'USD SOFR curve',
        },
    ],
};

const jpyCurve: IrCurveCoverageRow = {
    currency_code: 'JPY',
    config_id: '',
    source_name: '',
    provider_code: '',
    bootstrap_config_id: '66666666-6666-4666-8666-666666666666',
    bootstrap_config_name: 'JPY TONAR curve',
    latent_health: '',
    latent_observed_at: '',
    gap: 'no_feed',
    gap_reason: 'No synthetic feed holds this currency.',
    curves: [],
};

function calibration(over: Partial<Calibration> = {}): Calibration {
    return {
        assetClass: 'fx',
        policy: {
            from_policy_row: false,
            window_days: 90,
            variance_window_days: 1826,
            variance_approval_mode: 'manual',
            variance_min_returns: 250,
            variance_require_starts_agree: true,
            variance_min_persistence: 0.8,
            variance_max_persistence: 0.995,
            variance_min_reaction: 0.01,
            allow_inverse: true,
            fallback_code: 'keep_fixed',
            provider_order: [],
            version: null,
        },
        policyWritable: true,
        feeds: [eurusd, audusd, gbpusd],
        coverage: { total: 3, fromFixing: 2, keptFixed: 1, refused: 0, overridden: 1 },
        ir_curves: [],
        ...over,
    };
}

/** The interest rates class: its coverage rows, and no fx feeds behind them. */
function irCalibration(rows: readonly IrCurveCoverageRow[] = [usdCurve, jpyCurve]): Calibration {
    return calibration({
        assetClass: IR_CALIBRATED_CLASS,
        feeds: [],
        coverage: { total: 0, fromFixing: 0, keptFixed: 0, refused: 0, overridden: 0 },
        ir_curves: [...rows],
    });
}

function render(path: string, data: Calibration): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['calibration', data.assetClass], data);
    for (const feed of data.feeds) {
        client.setQueryData(['calibration', data.assetClass, feed.config_id], {
            ...data,
            feeds: [feed],
        });
    }
    client.setQueryData(['public-rates'], []);
    client.setQueryData(['reference-data-reasons', 'amend'], []);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route
                            path="/market-data/calibration/:assetClass"
                            element={<CalibrationPage />}
                        />
                        <Route
                            path="/market-data/calibration/:assetClass/feeds/:configId"
                            element={<CalibrationFeedPage />}
                        />
                        <Route
                            path="/market-data/calibration/:assetClass/policy"
                            element={<CalibrationPolicyPage />}
                        />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('how a feed resolved', () => {
    it('names the outcome and whether the feed needs attention', () => {
        expect(outcomeOf(eurusd)).toBe('fixing');
        expect(outcomeOf(audusd)).toBe('fixed');
        expect(outcomeOf({ ...audusd, refused: true })).toBe('refused');
        expect(needsAttention(eurusd)).toBe(false);
        expect(needsAttention(audusd)).toBe(true);
        expect(needsAttention(gbpusd)).toBe(true);
    });

    it('filters to the feeds that need attention or override the policy', () => {
        const feeds = [eurusd, audusd, gbpusd];
        expect(visibleFeeds(feeds, 'all')).toHaveLength(3);
        expect(visibleFeeds(feeds, 'attention').map((f) => f.config_id)).toEqual([AUDUSD, GBPUSD]);
        expect(visibleFeeds(feeds, 'overridden').map((f) => f.config_id)).toEqual([GBPUSD]);
    });

    it('moves a provider within the order and never past its ends', () => {
        expect(moveProvider(['ecb', 'imf', 'boc'], 'boc', -1)).toEqual(['ecb', 'boc', 'imf']);
        expect(moveProvider(['ecb', 'imf'], 'ecb', -1)).toEqual(['ecb', 'imf']);
        expect(moveProvider(['ecb', 'imf'], 'zzz', 1)).toEqual(['ecb', 'imf']);
    });
});

describe('the calibration list', () => {
    it('states automatic calibration and lists every feed with its start', () => {
        const html = render('/market-data/calibration/fx', calibration());
        expect(html).toContain('data-policy-card');
        expect(html).toContain('Automatic policy');
        expect(html).toContain('90 days');
        expect(html).toContain('every provider, by code');
        expect(html).toContain('href="/market-data/calibration/fx/policy"');
        expect(html).toContain('EUR/USD');
        expect(html).toContain('1.0841');
        expect(html).toContain('AUD/USD');
        expect(html).toContain('kept a level');
        expect(html).toContain(`href="/market-data/calibration/fx/feeds/${EURUSD}"`);
        expect(html).not.toMatch(/vintage/i);
    });

    it('shows only the overridden feeds under that filter', () => {
        const html = render('/market-data/calibration/fx?filter=overridden', calibration());
        expect(html).toContain('GBP/USD');
        expect(html).not.toContain('AUD/USD');
    });

    it('keeps the feeds and a calibration run on separate tabs', () => {
        const feeds = render('/market-data/calibration/fx', calibration());
        expect(feeds).toContain('role="tablist"');
        expect(feeds).toContain('Calibration run');
        expect(feeds).toContain('EUR/USD');

        const run = render('/market-data/calibration/fx?tab=run', calibration());
        expect(run).toContain('No calibration has run on this screen yet.');
        expect(run).not.toContain('EUR/USD');
    });
});

describe('the interest rates coverage', () => {
    it('offers the class beside fx and names each currency once', () => {
        const html = render('/market-data/calibration/interest_rates', irCalibration());
        expect(html).toContain('<option value="interest_rates" selected="">IR curves</option>');
        expect(html).toContain('<option value="fx">FX spot</option>');
        expect(html).toContain('data-ir-coverage');
        expect(html.match(/data-ir-currency=/g)).toHaveLength(2);
        expect(html).toContain('data-ir-currency="USD"');
        expect(html).toContain('data-ir-currency="JPY"');
    });

    it('states a covered currency with its source, its curve and its as-of, and no window of the policy', () => {
        const html = render('/market-data/calibration/interest_rates', irCalibration());
        expect(html).toContain('>Live</span>');
        expect(html).toContain('synthetic.rates.usd.sofr');
        expect(html).toContain('fred');
        expect(html).toContain('USD SOFR curve');
        expect(html).toContain('title="2026-11-01T10:00:00.000000Z"');
        expect(html).not.toContain('Window (days)');
    });

    it('states the latent curve of a currency once, and opens the latent object from it', () => {
        const html = render('/market-data/calibration/interest_rates', irCalibration([usdCurve]));
        expect(html.match(/data-ir-latent=/g)).toHaveLength(1);
        expect(html).toContain('data-ir-latent="green"');
        expect(html).toContain('href="/market-data/synthetic/latent/synthetic.rates.usd.sofr"');
        expect(html.match(/>Live<\/span>/g)).toHaveLength(1);
    });

    it('says no sample, with the reason of the generator, for a curve it holds no sample of', () => {
        const reason = 'The generator does not run it: no source demands its values.';
        const html = render(
            '/market-data/calibration/interest_rates',
            irCalibration([
                {
                    ...usdCurve,
                    latent_health: 'none',
                    latent_observed_at: '',
                    gap: 'no_sample',
                    gap_reason: reason,
                },
            ]),
        );
        expect(html).toContain('data-ir-latent="none"');
        expect(html).toContain('>no sample</a>');
        expect(html).toContain('>No sample</span>');
        expect(html).toContain(reason);
    });

    it('lists every curve of a currency with its role, and a projection with its tenor and discount curve', () => {
        const html = render('/market-data/calibration/interest_rates', irCalibration());
        expect(html.match(/data-ir-curve=/g)).toHaveLength(2);
        expect(html).toContain(
            'href="/market-data/curve-blueprints/77777777-7777-4777-8777-777777777777"',
        );
        expect(html).not.toContain('curve-analytics');
        expect(html).toContain('>Funding</span>');
        expect(html).toContain('>Projection</span>');
        expect(html).toContain(
            '<td class="py-2 font-mono text-xs" data-discounts-off="true">USD SOFR curve</td>',
        );
        expect(html).toContain('>Discounts off</th>');
    });

    it('states a gap with its word and the recorded reason', () => {
        const html = render('/market-data/calibration/interest_rates', irCalibration());
        expect(html).toContain('>No feed</span>');
        expect(html).toContain('No synthetic feed holds this currency.');
    });

    it('names every gap in the screen’s own language', () => {
        const cases = [
            ['no_feed', 'No feed'],
            ['no_source', 'No public source'],
            ['no_curve_config', 'No curve config'],
            ['no_sample', 'No sample'],
            ['latent_red', 'Latent curve red'],
        ] as const;
        for (const [gap, word] of cases) {
            const html = render(
                '/market-data/calibration/interest_rates',
                irCalibration([{ ...jpyCurve, gap, gap_reason: `recorded for ${gap}` }]),
            );
            expect(html).toContain(`>${word}</span>`);
            expect(html).toContain(`recorded for ${gap}`);
        }
    });

    it('leaves the fx panels in place and never reads the IR curves', () => {
        const html = render(
            '/market-data/calibration/fx',
            calibration({ ir_curves: [{ ...jpyCurve, currency_code: 'ZAR' }] }),
        );
        expect(html).toContain('EUR/USD');
        expect(html).toContain('From a fixing');
        expect(html).not.toContain('data-ir-coverage');
        expect(html).not.toContain('ZAR');
        expect(html).not.toContain('No synthetic feed holds this currency.');
    });
});

describe('a feed calibration record', () => {
    it('shows the start, the candidates with their reasons and the measures', () => {
        const html = render(`/market-data/calibration/fx/feeds/${EURUSD}`, calibration());
        expect(html).toContain('Feed record');
        expect(html).toContain('starts here');
        expect(html).toContain('not reached');
        expect(html).toContain('a candidate ranked higher was chosen');
        expect(html).toContain('1/x');
        expect(html).toContain('Realised volatility');
        expect(html).toContain('Calibrated automatically from the catalogue.');
        expect(html).toContain('A run that starts now will take');
        expect(html).toContain('Resolution trail');
        expect(html).toContain('Calibrate this feed');
        expect(html).not.toContain('Calibration events');
        expect(html).not.toMatch(/vintage/i);
    });

    it('says the feed overrides the policy and offers the way back', () => {
        const html = render(`/market-data/calibration/fx/feeds/${GBPUSD}`, calibration());
        expect(html).toContain('This feed names its own items, so it overrides the class policy.');
        expect(html).toContain('Clear the items and follow the policy');
        expect(html).toContain('>override<');
    });

    it('explains the flow from the policy to the process', () => {
        const html = render(`/market-data/calibration/fx/feeds/${EURUSD}?tab=flow`, calibration());
        expect(html).toContain('Starts from the ecb fixing of 1.0841 on 2026-10-30.');
        expect(html).toContain('The measured volatility scales the mixture&#x27;s deviations.');
        expect(html).toContain('href="/market-data/calibration/fx/policy"');
        expect(html).toContain('Recent calibrations');
    });
});

describe('the calibration policy', () => {
    it('keeps the screen to the system administrator', () => {
        const html = render(
            '/market-data/calibration/fx/policy',
            calibration({ policyWritable: false }),
        );
        expect(html).toContain('Feed calibration is a system control');
        expect(html).not.toContain('Save the policy');
    });

    it('offers the save and the way back to automatic to the system tenant', () => {
        const html = render(
            '/market-data/calibration/fx/policy',
            calibration({
                policyWritable: true,
                policy: {
                    from_policy_row: true,
                    window_days: 60,
                    variance_window_days: 1826,
                    variance_approval_mode: 'manual',
                    variance_min_returns: 250,
                    variance_require_starts_agree: true,
                    variance_min_persistence: 0.8,
                    variance_max_persistence: 0.995,
                    variance_min_reaction: 0.01,
                    allow_inverse: false,
                    fallback_code: 'refuse',
                    provider_order: ['ecb', 'imf'],
                    version: 2,
                },
            }),
        );
        expect(html).toContain('Save the policy');
        expect(html).toContain('Return to automatic');
        expect(html).toContain('Move imf up');
    });

    it('states that the policy approves fits within its rules, and the rules', () => {
        const base = calibration();
        const html = render(
            '/market-data/calibration/fx/policy',
            calibration({ policy: { ...base.policy, variance_approval_mode: 'auto' } }),
        );
        expect(html).toContain('data-variance-approval');
        expect(html).toContain('Approved by the policy');
        expect(html).toContain('1826 days');
        expect(html).toContain('Must agree');
        expect(html).toContain('0.8 – 0.995');
        expect(html).toMatch(/<th[^>]*>Lowest reaction, alpha \(α\) \+ gamma \(γ\) \/ 2<\/th>/);
    });

    it('states that a person approves every fit in manual mode, with no rules', () => {
        const html = render('/market-data/calibration/fx/policy', calibration());
        expect(html).toContain('Approved by a person');
        expect(html).not.toContain('Must agree');
    });
});

describe('a calibration run', () => {
    const done = (feed: CalibratedFeed, outcome: CalibratedFeed['outcome'], running = false) => ({
        ...feed,
        outcome,
        running,
        outcome_message: outcome,
    });

    it('starts with every feed waiting, in the order given', () => {
        const run = runOf([eurusd, audusd]);
        expect(run.map((s) => [s.pair, s.state])).toEqual([
            ['EUR/USD', 'waiting'],
            ['AUD/USD', 'waiting'],
        ]);
        expect(runCounts(run)).toMatchObject({ total: 2, finished: 0 });
    });

    it('reads each finished feed by what the server wrote', () => {
        let run = runOf([eurusd, audusd, gbpusd]);
        run = advance(run, EURUSD, { state: 'done', result: done(eurusd, 'updated') });
        run = advance(run, AUDUSD, { state: 'done', result: done(audusd, 'kept') });
        run = advance(run, GBPUSD, { state: 'failed', error: 'stale version' });
        expect(run.map(toneOf)).toEqual(['ok', 'warn', 'bad']);
        expect(runCounts(run)).toEqual({
            total: 3,
            finished: 3,
            updated: 1,
            unchanged: 0,
            kept: 1,
            failed: 1,
        });
    });

    it('asks a restart only of a running feed whose calibration changed', () => {
        let run = runOf([eurusd, audusd, gbpusd]);
        run = advance(run, EURUSD, { state: 'done', result: done(eurusd, 'updated', true) });
        run = advance(run, AUDUSD, { state: 'done', result: done(audusd, 'updated', false) });
        run = advance(run, GBPUSD, { state: 'done', result: done(gbpusd, 'unchanged', true) });
        expect(needsRestart(run).map((s) => s.configId)).toEqual([EURUSD]);
    });
});

describe('the calibrations in a feed history', () => {
    it('keeps only calibration versions, newest first, one per write', () => {
        const at1 = '2026-11-01 10:00:00.123+00';
        const at2 = '2026-11-01 11:00:00.456+00';
        const entries = calibrationEntries([
            { at: at1, actor: 'svc', reasonCode: CALIBRATION_REASON, commentary: 'first' },
            { at: at1, actor: 'svc', reasonCode: CALIBRATION_REASON, commentary: 'first' },
            { at: at2, actor: 'svc', reasonCode: CALIBRATION_REASON, commentary: 'second' },
            { at: at2, actor: 'ann', reasonCode: 'common.rectification', commentary: 'edit' },
        ]);
        expect(entries.map((e) => e.commentary)).toEqual(['second', 'first']);
    });
});

describe('the returns behind a feed start', () => {
    const rows = [
        { date: '2026-01-03', value: '1.21' },
        { date: '2026-01-01', value: '1.00' },
        { date: '2026-01-02', value: '1.10' },
    ];

    it('takes the daily log returns of the window, oldest first', () => {
        const returns = windowReturns(rows, 2, false);
        expect(returns).toHaveLength(2);
        expect(returns[0]).toBeCloseTo(Math.log(1.1));
        expect(returns[1]).toBeCloseTo(Math.log(1.1));
    });

    it('keeps only the window and turns the sign for a pair read as 1/x', () => {
        const returns = windowReturns(rows, 1, true);
        expect(returns).toHaveLength(1);
        expect(returns[0]).toBeCloseTo(-Math.log(1.1));
    });
});

describe('the vendor of a synthetic feed', () => {
    it('is the part of the source name after the synthetic mark', () => {
        expect(vendorOf('synthetic.bloomberg.audusd')).toBe('bloomberg');
        expect(vendorOf('synthetic')).toBe('');
        expect(vendorOf('synthetic.audusd')).toBe('');
    });
});
