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

import { describe, expect, it, vi } from 'vitest';
import { renderToStaticMarkup } from 'react-dom/server';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router';
import type { WorkflowProgress } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { SetupReportNotice, SetupWarningsAlert } from './SetupReport.js';

// A signed-in person acting in a party, which is what the deployment's own read
// waits for: it answers `unauthorized` to a session that has chosen none.
vi.mock('../session/SessionProvider.js', () => ({ useActingPartyId: () => 'party-1' }));
import {
    allSteps,
    outcomeOf,
    Populations,
    RunMasthead,
    RunSteps,
    stepPopulations,
    warnedSteps,
} from './SetupReport.js';

type Step = WorkflowProgress['steps'][number];

function step(index: number, status: string, log: Step['log'] = [], label = ''): Step {
    return {
        id: `id-${index}`,
        name: `step_${index}`,
        label,
        description: '',
        status,
        step_index: index,
        created_at: '',
        started_at: null,
        completed_at: null,
        error: '',
        result_json: '',
        log,
        progress: '',
        progress_done: null,
        progress_total: null,
    } as Step;
}

function run(steps: Step[]): WorkflowProgress {
    return {
        success: true,
        message: '',
        status: 'completed',
        error: '',
        step_count: steps.length,
        steps,
    };
}

describe('the setup report', () => {
    it('names only the steps that ended with warnings, in run order, with their warnings', () => {
        const report = warnedSteps(
            run([
                step(
                    3,
                    'completed_with_warnings',
                    [
                        { level: 'info', message: 'published 28 curve(s)', context: '' },
                        { level: 'warn', message: 'SEK-SWESTR: no series', context: '' },
                    ],
                    "Publish each party's curves",
                ),
                step(1, 'completed'),
                step(2, 'completed_with_warnings', [], ''),
            ]),
        );

        expect(report.map((s) => s.label)).toEqual(['step_2', "Publish each party's curves"]);
        // The name is what a re-run sends, whatever the label reads.
        expect(report.map((s) => s.name)).toEqual(['step_2', 'step_3']);
        expect(report[0]?.warnings).toEqual([]);
        expect(report[1]?.warnings).toEqual(['SEK-SWESTR: no series']);
    });

    it('is empty for a run whose steps all completed cleanly', () => {
        expect(warnedSteps(run([step(0, 'completed'), step(1, 'completed')]))).toEqual([]);
    });
});

/** A step that stated an answer, whether or not it ended with warnings. */
function answeringStep(index: number, result_json: string, label = 'Generate the trades'): Step {
    return { ...step(index, 'completed', [], label), result_json };
}

describe('the setup report populations', () => {
    it('states each book a step wrote, with the types it did not book and why', () => {
        const answer = JSON.stringify({
            kind: 'generate_trades',
            configs: ['a-config'],
            parties: ['a-party'],
            books: [
                {
                    book_id: 'b1',
                    book: 'IR_EUR_01',
                    planned: 8,
                    written: 6,
                    already_present: 2,
                    types: [
                        { trade_type_code: 'Swap', planned: 6, reason: '' },
                        {
                            trade_type_code: 'Swaption',
                            planned: 0,
                            reason: 'the book permits no swaption',
                        },
                    ],
                },
                {
                    book_id: 'b2',
                    book: 'IR_EUR_02',
                    planned: 0,
                    written: 0,
                    already_present: 0,
                    types: [
                        {
                            trade_type_code: 'Swap',
                            planned: 0,
                            reason: 'the party permits no swap',
                        },
                    ],
                },
            ],
        });

        const populations = stepPopulations(run([answeringStep(1, answer)]));

        expect(populations).toHaveLength(1);
        expect(populations[0]?.label).toBe('Generate the trades');
        expect(
            populations[0]?.books.map((book) => [book.book, book.written, book.planned]),
        ).toEqual([
            ['IR_EUR_01', 6, 8],
            // A book that booked nothing keeps its entry: the reason is the report.
            ['IR_EUR_02', 0, 0],
        ]);
        expect(populations[0]?.books[0]?.leftOut).toEqual([
            { type: 'Swaption', reason: 'the book permits no swaption' },
        ]);
        expect(populations[0]?.books[1]?.leftOut).toEqual([
            { type: 'Swap', reason: 'the party permits no swap' },
        ]);
    });

    it('draws nothing for a step that stated no answer, no books or no JSON', () => {
        const populations = stepPopulations(
            run([
                step(0, 'completed'),
                answeringStep(1, JSON.stringify({ kind: 'generate_trades', books: [] })),
                answeringStep(2, 'not json at all'),
                answeringStep(3, JSON.stringify({ kind: 'publish_curves', curves: ['EUR'] })),
            ]),
        );

        expect(populations).toEqual([]);
    });

    it('names a book by its id when the step stated no name', () => {
        const answer = JSON.stringify({
            books: [
                { book_id: 'b1', book: '', planned: 1, written: 1, already_present: 0, types: [] },
            ],
        });

        expect(stepPopulations(run([answeringStep(0, answer)]))[0]?.books[0]?.book).toBe('b1');
    });
});

/**
 * The section that answers what the provision produced, drawn from the answer a
 * run states rather than from a log line.
 */
function renderPopulations(populations: ReturnType<typeof stepPopulations>): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <Populations populations={populations} />
        </TranslationProvider>,
    );
}

describe('the setup report draws what the provision produced', () => {
    it('draws each book with its counts and the type it did not book, with the reason', () => {
        const answer = JSON.stringify({
            books: [
                {
                    book_id: 'b1',
                    book: 'IR_EUR_01',
                    planned: 8,
                    written: 6,
                    already_present: 2,
                    types: [
                        { trade_type_code: 'Swap', planned: 6, reason: '' },
                        {
                            trade_type_code: 'Swaption',
                            planned: 0,
                            reason: 'the book permits no swaption',
                        },
                    ],
                },
            ],
        });

        const html = renderPopulations(stepPopulations(run([answeringStep(0, answer)])));

        // The tab names this answer now, so the section states the books and not
        // a second copy of the title.
        expect(html).not.toContain('What the provision produced');
        expect(html).toContain('IR_EUR_01: 6 written, 2 already present, of 8 planned.');
        // A type the book did not book states its own reason, not a bare count.
        expect(html).toContain('Swaption: the book permits no swaption');
        // A type the book did book is not drawn as a gap.
        expect(html).not.toContain('Swap:');
    });

    it('draws a book that booked nothing, because the reason is the answer', () => {
        const answer = JSON.stringify({
            books: [
                {
                    book_id: 'b2',
                    book: 'IR_EUR_02',
                    planned: 0,
                    written: 0,
                    already_present: 0,
                    types: [
                        {
                            trade_type_code: 'Swap',
                            planned: 0,
                            reason: 'the party permits no swap',
                        },
                    ],
                },
            ],
        });

        const html = renderPopulations(stepPopulations(run([answeringStep(0, answer)])));

        expect(html).toContain('IR_EUR_02: 0 written, 0 already present, of 0 planned.');
        expect(html).toContain('Swap: the party permits no swap');
    });
});

describe('a book folds shut on its counts, and opens on the types it did not book', () => {
    const answer = (books: readonly unknown[]) => JSON.stringify({ books });

    it('keeps the counts readable and the reasons behind a fold', () => {
        const html = renderPopulations(
            stepPopulations(
                run([
                    answeringStep(
                        0,
                        answer([
                            {
                                book_id: 'b1',
                                book: 'IR_EUR_01',
                                planned: 8,
                                written: 6,
                                already_present: 2,
                                types: [
                                    {
                                        trade_type_code: 'Swaption',
                                        planned: 0,
                                        reason: 'the book permits no swaption',
                                    },
                                ],
                            },
                        ]),
                    ),
                ]),
            ),
        );

        // The fold is the whole point: the counts stand shut, the reason waits
        // inside, and the summary states how much is inside it.
        expect(html).toContain('<details');
        expect(html).toContain('<summary');
        expect(html).toContain('1 type left out');
        const summary = html.slice(html.indexOf('<summary'), html.indexOf('</summary>'));
        expect(summary).toContain('IR_EUR_01: 6 written, 2 already present, of 8 planned.');
        expect(summary).not.toContain('the book permits no swaption');
        expect(html).toContain('Swaption: the book permits no swaption');
    });

    it('draws a book that lost nothing as a line, because a fold on nothing reads as a fault', () => {
        const html = renderPopulations(
            stepPopulations(
                run([
                    answeringStep(
                        0,
                        answer([
                            {
                                book_id: 'b1',
                                book: 'IR_EUR_01',
                                planned: 8,
                                written: 8,
                                already_present: 0,
                                types: [{ trade_type_code: 'Swap', planned: 8, reason: '' }],
                            },
                        ]),
                    ),
                ]),
            ),
        );

        expect(html).toContain('IR_EUR_01: 8 written, 0 already present, of 8 planned.');
        expect(html).not.toContain('<details');
    });
});

describe('two books of one name are told apart', () => {
    it('names each of them by its id, because a party holds a book of the same name as another', () => {
        const answer = JSON.stringify({
            books: [
                {
                    book_id: '07fdf420-0000-4000-8000-000000000001',
                    book: 'Liquidity Buffer Bonds',
                    planned: 11,
                    written: 11,
                    already_present: 0,
                    types: [],
                },
                {
                    book_id: 'b1000000-0000-4000-8000-000000000002',
                    book: 'Liquidity Buffer Bonds',
                    planned: 4,
                    written: 4,
                    already_present: 0,
                    types: [],
                },
            ],
        });

        const html = renderPopulations(stepPopulations(run([answeringStep(0, answer)])));

        expect(html).toContain('Liquidity Buffer Bonds · 07fdf420');
        expect(html).toContain('Liquidity Buffer Bonds · b1000000');
    });

    it('leaves the name alone when no other book of the step shares it', () => {
        const answer = JSON.stringify({
            books: [
                {
                    book_id: '07fdf420-0000-4000-8000-000000000001',
                    book: 'Liquidity Buffer Bonds',
                    planned: 11,
                    written: 11,
                    already_present: 0,
                    types: [],
                },
            ],
        });

        const html = renderPopulations(stepPopulations(run([answeringStep(0, answer)])));

        expect(html).toContain(
            'Liquidity Buffer Bonds: 11 written, 0 already present, of 11 planned.',
        );
        expect(html).not.toContain('·');
    });
});

describe('the whole run states every step, not only the ones that warned', () => {
    function renderSteps(steps: ReturnType<typeof allSteps>): string {
        return renderToStaticMarkup(
            <TranslationProvider>
                <RunSteps steps={steps} onRerun={() => undefined} />
            </TranslationProvider>,
        );
    }

    it('states a step that ended clean as well as one that warned, in run order', () => {
        const steps = allSteps(
            run([
                step(2, 'completed', [], 'Publish the curves'),
                step(0, 'completed', [], 'Publish the bundle'),
                step(
                    1,
                    'completed_with_warnings',
                    [{ level: 'warn', message: 'no photos' }] as Step['log'],
                    'Attach the photos',
                ),
            ]),
        );

        expect(steps.map((one) => one.label)).toEqual([
            'Publish the bundle',
            'Attach the photos',
            'Publish the curves',
        ]);
        // Only a step with warnings can be run again.
        expect(steps.map((one) => one.rerunnable)).toEqual([false, true, false]);
        expect(steps[1]?.warnings).toEqual(['no photos']);

        const html = renderSteps(steps);
        expect(html).toContain('Publish the bundle');
        expect(html).toContain('Done');
        expect(html).toContain('Done, with warnings');
        expect(html).toContain('1 warning');
        // The action stands beside the step that can be re-run, and only there.
        expect(html.match(/Run again/g)?.length).toBe(1);
    });

    it('states no duration for a step that states no start, rather than breaking the report', () => {
        const steps = allSteps(run([step(0, 'pending', [], 'Hand the tenant over')]));

        expect(steps[0]?.took).toBe('');
        const html = renderSteps(steps);
        expect(html).toContain('Hand the tenant over');
    });

    it('states why a step failed, and offers to resume it, because that is where the run stopped', () => {
        const steps = allSteps(
            run([
                {
                    ...step(0, 'failed', [], 'Write the trades'),
                    error: 'the storage refused the write',
                },
            ]),
        );

        const html = renderSteps(steps);
        expect(html).toContain('Failed');
        expect(html).toContain('the storage refused the write');
        expect(html).toContain('Run again');
    });
});

describe('the report states the run above the steps it took', () => {
    it('states the state, the tallies and the time the run took', () => {
        const outcome = outcomeOf(
            run([
                {
                    ...step(0, 'completed', [], 'Publish the reference data'),
                    created_at: '2026-11-29 12:40:00.000000Z',
                    started_at: '2026-11-29 12:40:00.000000Z',
                    completed_at: '2026-11-29 12:40:30.000000Z',
                },
                {
                    ...step(1, 'completed_with_warnings', [], 'Attach the photographs'),
                    created_at: '2026-11-29 12:40:30.000000Z',
                    started_at: '2026-11-29 12:40:30.000000Z',
                    completed_at: '2026-11-29 12:41:30.000000Z',
                },
                {
                    ...step(2, 'failed', [], 'Write the trades'),
                    created_at: '2026-11-29 12:41:30.000000Z',
                    started_at: '2026-11-29 12:41:30.000000Z',
                },
            ]),
        );

        expect(outcome.took).toBe('1m 30s');
        expect([outcome.done, outcome.warned, outcome.failed]).toEqual([1, 1, 1]);
        // The wire's own timestamp, so the masthead formats it as every screen does.
        expect(outcome.finishedAt).toBe('2026-11-29 12:41:30.000000Z');

        const html = renderToStaticMarkup(
            <TranslationProvider>
                <RunMasthead outcome={outcome} />
            </TranslationProvider>,
        );
        expect(html).toContain('3 steps: 1 done, 1 with warnings, 1 failed.');
        expect(html).toContain('Started');
        expect(html).toContain('Finished');
        expect(html).toContain('Took');
        expect(html).toContain('1m 30s');
    });

    it('states no finish for a run still working through its steps', () => {
        const outcome = outcomeOf({
            ...run([
                {
                    ...step(0, 'completed', [], 'Publish the reference data'),
                    created_at: '2026-11-29 12:40:00.000000Z',
                    started_at: '2026-11-29 12:40:00.000000Z',
                    completed_at: '2026-11-29 12:40:30.000000Z',
                },
                {
                    ...step(1, 'in_progress', [], 'Import the legal entities'),
                    created_at: '2026-11-29 12:40:30.000000Z',
                    started_at: '2026-11-29 12:40:30.000000Z',
                },
            ]),
            status: 'in_progress',
        });

        expect(outcome.finishedAt).toBe('');
        expect(outcome.took).toBe('');
    });
});

describe("the shell says the tenant's setup left work undone", () => {
    const INSTANCE = '86d37103-7cce-4d4b-abd7-bb6aee1aa190';

    /** The two answers the setup report's own read makes, in the cache. */
    function client(): QueryClient {
        const seeded = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        seeded.setQueryData(['tenant-setup-run', 'party-1'], {
            instanceId: INSTANCE,
            status: 'completed',
            error: '',
        });
        seeded.setQueryData(['setup-report', INSTANCE], {
            ...run([
                step(
                    0,
                    'completed_with_warnings',
                    [{ level: 'warn', message: 'no photos' }] as Step['log'],
                    'Attach the photographs',
                ),
                step(1, 'completed', [], 'Publish the reference data'),
                step(2, 'completed_with_warnings', [], "Publish each party's volatility surfaces"),
            ]),
            status: 'completed',
        });
        return seeded;
    }

    function renderAt(path: string, node: React.ReactNode): string {
        return renderToStaticMarkup(
            <QueryClientProvider client={client()}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={[path]}>{node}</MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );
    }

    it('warns on every screen that the setup ended with warnings, naming how many', () => {
        const html = renderAt('/trading/trades', <SetupReportNotice />);

        expect(html).toContain('2 step(s) ended with warnings');
        expect(html).toContain('Read the setup report');
        expect(html).toContain('Dismiss');
    });

    it('stands aside on the dashboard, where the alert states the same thing', () => {
        // Two amber boxes saying one warning is what the dashboard drew before
        // the two were told apart.
        expect(renderAt('/', <SetupReportNotice />)).toBe('');
    });

    it('states it on the dashboard without a dismissal, so it goes only when the work is done', () => {
        const html = renderAt('/', <SetupWarningsAlert />);

        expect(html).toContain('2 step(s) of your tenant&#x27;s setup ended with warnings');
        expect(html).toContain('Read the setup report');
        expect(html).not.toContain('Dismiss');
    });
});
