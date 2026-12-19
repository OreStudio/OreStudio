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

import { z } from 'zod';
import { reportHealthWordSchema, reportPhaseSchema } from './reporting.js';
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';

/** What a report prices on: the CPU, or the GPU at one of two precisions. */
export const REPORT_DEVICES = ['cpu', 'gpu_double', 'gpu_single'] as const;
export const reportDeviceSchema = z.enum(REPORT_DEVICES);
export type ReportDevice = z.infer<typeof reportDeviceSchema>;

/**
 * One report run, as the run page reads it: what the run is, the state it
 * reached, how long it took, the compute batch it dispatched and where its
 * output is.
 *
 * The batch names the run in its External Ref, and the run does not name the batch,
 * so `batch_id` is found by reading the batches for that reference and is `null`
 * when the session sees none. `health` is the word the reporting service derives
 * from the run's state, and is `null` when the service states none or a word the
 * screens do not know. `priced_at` is the date the run actually priced at, which
 * the packaging step records on the run, and is `null` until the run reaches that
 * step; `price_note` says why the date moved when it did, and is empty otherwise.
 * `duration_ms` is the time from start to completion, `null` until both are known.
 * `output_storage_key` is where the run's output archive is, empty until the
 * results are collected.
 *
 * `report_type` is the definition's type, `diff` for a composite that compares
 * two runs, and `null` when the definition cannot be read. A member a composite
 * launched names its composite in `parent_id` and its part in `member_role`.
 * `engine_version` is the engine the run was pinned to, and the cut fields name
 * the data body it read; each is `null` when the run states none. `device` is what
 * the run priced on: `cpu`, `gpu_double` or `gpu_single`.
 */
export const reportRunDetailViewSchema = z.object({
    id: z.string(),
    name: z.string(),
    description: z.string(),
    definition_id: z.string(),
    definition_name: z.string().nullable(),
    party_id: z.string(),
    party_name: z.string().nullable(),
    kind: z.string(),
    state_name: z.string(),
    health: reportHealthWordSchema.nullable(),
    output_message: z.string(),
    output_storage_key: z.string(),
    started_at: nullableWireTimestampSchema,
    completed_at: nullableWireTimestampSchema,
    duration_ms: z.number().nullable(),
    priced_at: nullableWireTimestampSchema,
    price_note: z.string(),
    batch_id: z.string().nullable(),
    modified_by: z.string(),
    recorded_at: wireTimestampSchema,
    report_type: z.string().nullable().default(null),
    parent_id: z.string().nullable().default(null),
    member_role: z.string().nullable().default(null),
    engine_version: z.string().nullable().default(null),
    device: reportDeviceSchema.nullable().default(null),
    cut_id: z.string().nullable().default(null),
    cut_label: z.string().nullable().default(null),
    cut_timepoint: nullableWireTimestampSchema.default(null),
});
export type ReportRunDetailView = z.infer<typeof reportRunDetailViewSchema>;

/** One run in a report's list of runs, newest first. */
export const reportRunRowViewSchema = z.object({
    id: z.string(),
    name: z.string(),
    state_name: z.string(),
    health: reportHealthWordSchema.nullable(),
    started_at: nullableWireTimestampSchema,
    completed_at: nullableWireTimestampSchema,
    duration_ms: z.number().nullable(),
    priced_at: nullableWireTimestampSchema,
    device: reportDeviceSchema.nullable().default(null),
});
export type ReportRunRowView = z.infer<typeof reportRunRowViewSchema>;

/**
 * One row a run recorded: how severe it is, what part of the run it is about,
 * the thing it names, what the engine said and where the engine said it.
 *
 * `severity` is `error`, `warning` or `info`. An info row is a notice the engine
 * wrote: the run keeps every line it is given, so what the engine was handed is
 * on the run rather than only in a log file, and the engine's five levels become
 * these three.
 *
 * `scope` is what the row is about, in the engine's own words: a trade, a curve,
 * an analytic, the report, its configuration or the engine itself. `phase` is
 * where in the run the row came from, in the platform's own words: the run's
 * preprocessing, its engine, or the postprocessing of its results. The two are
 * different questions, and a row a step refused is not a valuation that failed.
 * `about` is the
 * one thing the row names, as a person reads it: the curve a curve failure is
 * about, the trade a trade failure is about, empty when it names nothing.
 * `location` is the place inside the engine that logged the line, such as
 * `OREAnalytics/orea/app/parameters.cpp:144`, null when the row reached no engine
 * line. `filename` is the log the line came from — `log.txt`, the engine's own
 * log; `log_structured.json`; `engine.log`, the stream it printed; or the run's
 * package — null when the row is the platform's own and came from no log.
 */
export const reportRunErrorViewSchema = z.object({
    id: z.string(),
    severity: z.string(),
    scope: z.string(),
    phase: reportPhaseSchema,
    about: z.string(),
    message: z.string(),
    subject: z.string().nullable(),
    subject_id: z.string().nullable(),
    cause: z.string().nullable(),
    time: z.string(),
    location: z.string().nullable(),
    filename: z.string().nullable(),
});
export type ReportRunErrorView = z.infer<typeof reportRunErrorViewSchema>;

/**
 * One file a run read or wrote, with what a person needs to pick it.
 *
 * `direction` says whether the engine read the file or wrote it. `kind` says
 * what it is: a whole archive, or one file inside the run's input package or
 * among its outputs. `family` is the output family the catalogue names, empty
 * when no family covers the file. `bytes` and `sha256` are what the record
 * states, null when it states nothing. `job` is the workunit the file belongs
 * to, null for a file of the whole run. `node` is the place in the run's file
 * tree the file hangs under. `ore_file_code` and `ore_file_name` say which ORE
 * file it is, and `category_code` its category; all three are null for a name no
 * ORE file recognises.
 */
export const reportRunFileViewSchema = z.object({
    id: z.string(),
    direction: z.enum(['input', 'output']),
    kind: z.enum(['archive', 'file']),
    name: z.string(),
    family: z.string(),
    bytes: z.number().nullable(),
    sha256: z.string().nullable(),
    job: z.string().nullable(),
    node: z.string(),
    ore_file_code: z.string().nullable(),
    ore_file_name: z.string().nullable(),
    category_code: z.string().nullable(),
});
export type ReportRunFileView = z.infer<typeof reportRunFileViewSchema>;

/**
 * One place in the tree of a run's files: the run, its batch, each job of the
 * batch, and the input package and the output each job has.
 *
 * `kind` says which; `ref` is the id of the record the node stands for, the
 * run, the batch, the workunit or the result; `count` is the number of files
 * under the node, its descendants included. The root is the run, with id ''.
 */
export const reportRunFileNodeViewSchema = z.object({
    id: z.string(),
    parent: z.string(),
    kind: z.enum(['run', 'batch', 'job', 'input', 'output']),
    ref: z.string(),
    count: z.number(),
});
export type ReportRunFileNodeView = z.infer<typeof reportRunFileNodeViewSchema>;

/** The files of a run, and the tree they hang in. */
export const reportRunFilesViewSchema = z.object({
    tree: z.array(reportRunFileNodeViewSchema),
    files: z.array(reportRunFileViewSchema),
});
export type ReportRunFilesView = z.infer<typeof reportRunFilesViewSchema>;

/** The ORE file a run's file is, as the reporting catalogue describes it. */
export const oreFileViewSchema = z.object({
    code: z.string(),
    name: z.string(),
    category_code: z.string(),
    category_name: z.string(),
    category_description: z.string(),
    configuration_type_code: z.string().nullable(),
    guide_section: z.string().nullable(),
    origin: z.string(),
    format: z.string(),
    schema_ore_file_code: z.string().nullable(),
    typical_filename: z.string(),
    filename_regex: z.string(),
    description: z.string(),
});
export type OreFileView = z.infer<typeof oreFileViewSchema>;

/** One parameter of a run document that names the file, with what it is for. */
export const oreFileParameterViewSchema = z.object({
    code: z.string(),
    analytic_type_code: z.string().nullable(),
    ore_parameter: z.string(),
    direction: z.string(),
    kind: z.string(),
    name_pattern: z.string(),
    is_default: z.boolean(),
    description: z.string(),
});
export type OreFileParameterView = z.infer<typeof oreFileParameterViewSchema>;

/**
 * One market address a trade named that the market did not answer, and why.
 *
 * `gap_cause` is the market data component's own word for the gap: no series
 * carries the address, no point is stored at the run's as-of, or a series the
 * run could not read. The reporting service records it and does not decide it,
 * so the screen states the cause as the record gives it.
 */
export const reportUnvaluedAddressViewSchema = z.object({
    oresmd_uri: z.string(),
    gap_cause: z.string(),
});
export type ReportUnvaluedAddressView = z.infer<typeof reportUnvaluedAddressViewSchema>;

/**
 * One trade a run left out, with every address that stopped it.
 *
 * A trade is left out for each address it named that the market did not answer,
 * so `addresses` states the whole reason and not the first of it.
 */
export const reportUnvaluedTradeViewSchema = z.object({
    trade_id: z.string(),
    addresses: z.array(reportUnvaluedAddressViewSchema),
});
export type ReportUnvaluedTradeView = z.infer<typeof reportUnvaluedTradeViewSchema>;

/**
 * One book of one run: how much of it the run booked, valued and left out, and
 * the trades it left out.
 *
 * The three counts are the run's own rows copied, so they always agree with the
 * record a report states; `unvalued` may state fewer trades than `not_valued`
 * when the run recorded a loss without naming the trades. `book_name` is empty
 * when the books could not be read; `book_id` is what the record keeps.
 */
export const reportBookReadinessViewSchema = z.object({
    book_id: z.string(),
    book_name: z.string(),
    booked: z.number(),
    valued: z.number(),
    not_valued: z.number(),
    unvalued: z.array(reportUnvaluedTradeViewSchema),
});
export type ReportBookReadinessView = z.infer<typeof reportBookReadinessViewSchema>;

/**
 * One market address a trade needed and the market did not answer, with why and
 * what would settle it.
 *
 * The cause and the remedy are both the market data component's words, so the
 * screen states them and decides neither: the cause says what kind of gap it is,
 * and the remedy says which place settles it.
 */
export const marketReadinessGapViewSchema = z.object({
    oresmd_uri: z.string(),
    gap_cause: z.string(),
    remedy_code: z.string(),
});
export type MarketReadinessGapView = z.infer<typeof marketReadinessGapViewSchema>;

/**
 * One trade the market was asked about, with every address that stopped it.
 */
export const marketReadinessTradeViewSchema = z.object({
    trade_id: z.string(),
    book_id: z.string(),
    complete: z.boolean(),
    gaps: z.array(marketReadinessGapViewSchema),
});
export type MarketReadinessTradeView = z.infer<typeof marketReadinessTradeViewSchema>;

/**
 * One book of the population: what it holds, what the market answers in full and
 * what it leaves out.
 */
export const marketReadinessBookViewSchema = z.object({
    book_id: z.string(),
    book_name: z.string(),
    booked: z.number(),
    complete: z.number(),
    excluded: z.number(),
});
export type MarketReadinessBookView = z.infer<typeof marketReadinessBookViewSchema>;

/**
 * One cause of gap, stated as a purchase: the elements it holds back, the trades
 * and books it holds up, and the trades settling it would free.
 *
 * `trades_freed` counts only the trades this cause alone stops, so a trade two
 * causes stop is freed by neither of them alone and the breaks never sum to more
 * than the population the market leaves out.
 */
export const marketReadinessBreakViewSchema = z.object({
    gap_cause: z.string(),
    remedy_code: z.string(),
    addresses: z.number(),
    trades: z.number(),
    books: z.number(),
    trades_freed: z.number(),
});
export type MarketReadinessBreakView = z.infer<typeof marketReadinessBreakViewSchema>;

/**
 * What the market makes of a book set's trades at a date.
 *
 * The numbers are the server's own: the three counts partition the population and
 * the breaks are derived from the same decision a run records, so a screen draws
 * them and derives none of them.
 */
export const marketReadinessViewSchema = z.object({
    booked: z.number(),
    complete: z.number(),
    excluded: z.number(),
    breaks: z.array(marketReadinessBreakViewSchema),
    books: z.array(marketReadinessBookViewSchema),
    trades: z.array(marketReadinessTradeViewSchema),
});
export type MarketReadinessView = z.infer<typeof marketReadinessViewSchema>;

/**
 * One file of a run with everything a person needs to understand it: the file
 * as the run holds it, the ORE file it is, and the parameters that can name it.
 * `ore_file` is null for a name no ORE file recognises. `engine_version` is the
 * ORE version of the job the file belongs to, null when no job or version is
 * known. `schema` is the ORE file of the XSD an xml file validates against, with
 * whether its contents are stored for that engine version.
 */
export const reportRunFileInfoViewSchema = z.object({
    file: reportRunFileViewSchema,
    ore_file: oreFileViewSchema.nullable(),
    parameters: z.array(oreFileParameterViewSchema),
    engine_version: z.string().nullable(),
    schema: z
        .object({
            code: z.string(),
            name: z.string(),
            stored: z.boolean(),
        })
        .nullable(),
});
export type ReportRunFileInfoView = z.infer<typeof reportRunFileInfoViewSchema>;

/** The levels a comparison of two runs answers at. */
export const comparisonLevelSchema = z.enum(['trade', 'book', 'counterparty', 'measure']);
export type ComparisonLevel = z.infer<typeof comparisonLevelSchema>;

/**
 * One row of a comparison of two runs.
 *
 * `section` says which part of the comparison the row belongs to: `result` and
 * `execution` for keys both runs hold, `baseline_only` and `candidate_only` for
 * keys one run holds, `family_one_run_only` for a family only one run stored,
 * and `failed_baseline_only` and `failed_candidate_only` for a trade only one
 * run failed. At the trade level a row is one key; at an aggregate level it is
 * the sum over the keys of `group_key`, with the counts of how many moved.
 */
export const runComparisonRowViewSchema = z.object({
    section: z.string(),
    group_key: z.string().default(''),
    store: z.string().default(''),
    family: z.string().default(''),
    measure: z.string().default(''),
    currency: z.string().default(''),
    scenario: z.string().default(''),
    factor: z.string().default(''),
    detail: z.string().default(''),
    baseline_value: z.number().nullable().default(null),
    candidate_value: z.number().nullable().default(null),
    baseline_text: z.string().nullable().default(null),
    candidate_text: z.string().nullable().default(null),
    change: z.number().nullable().default(null),
    change_pct: z.number().nullable().default(null),
    moved: z.number().default(0),
    unchanged: z.number().default(0),
    baseline_only: z.number().default(0),
    candidate_only: z.number().default(0),
});
export type RunComparisonRowView = z.infer<typeof runComparisonRowViewSchema>;

/** One input two runs read differently: the cut, a trade's version or a series. */
export const runInputDifferenceViewSchema = z.object({
    input: z.string(),
    subject: z.string().default(''),
    baseline: z.string().nullable().default(null),
    candidate: z.string().nullable().default(null),
});
export type RunInputDifferenceView = z.infer<typeof runInputDifferenceViewSchema>;

/**
 * The comparison of two runs. When the runs read different inputs the result
 * carries the code `inputs_differ`, `differences` names each one and there are
 * no rows. `names` maps a book or a counterparty id to its name at those levels.
 */
/**
 * One difference sorted against the changes the candidate's engine is expected
 * to make, or one expected change no difference shows.
 */
export const classifiedDifferenceViewSchema = z.object({
    class_code: z.enum(['expected', 'unexpected', 'expected_missing']),
    expected_change_id: z.string().nullable().default(null),
    difference: z.string(),
    family: z.string().default(''),
    measure: z.string().default(''),
    trade_type: z.string().default(''),
    subject_id: z.string().default(''),
    currency: z.string().default(''),
    scenario: z.string().default(''),
    factor: z.string().default(''),
    detail: z.string().default(''),
    baseline_value: z.number().nullable().default(null),
    candidate_value: z.number().nullable().default(null),
    change: z.number().nullable().default(null),
    description: z.string().default(''),
});
export type ClassifiedDifferenceView = z.infer<typeof classifiedDifferenceViewSchema>;

/** One sign-off request raised for a diff composite's comparison. */
export const comparisonSignoffViewSchema = z.object({
    request_id: z.string(),
    expected: z.number(),
    unexpected: z.number(),
    missing: z.number(),
    raised_by: z.string().default(''),
    raised_at: z.string().nullable().default(null),
    state: z.string().nullable().default(null),
    reason: z.string().nullable().default(null),
});
export type ComparisonSignoffView = z.infer<typeof comparisonSignoffViewSchema>;

export const comparisonSignoffListSchema = z.object({
    signoffs: z.array(comparisonSignoffViewSchema),
});

/** The answer to a sign-off raise: the request and the counts it carries. */
export const comparisonSignoffRaisedSchema = z.object({
    request_id: z.string(),
    expected: z.number(),
    unexpected: z.number(),
    missing: z.number(),
});
export type ComparisonSignoffRaised = z.infer<typeof comparisonSignoffRaisedSchema>;

export const runComparisonViewSchema = z.object({
    result: z.object({
        outcome: z.string(),
        code: z.string().default(''),
        message: z.string().default(''),
    }),
    baseline_id: z.string().default(''),
    candidate_id: z.string().default(''),
    differences: z.array(runInputDifferenceViewSchema).default([]),
    rows: z.array(runComparisonRowViewSchema).default([]),
    names: z.record(z.string(), z.string()).default({}),
    classified: z.array(classifiedDifferenceViewSchema).default([]),
});
export type RunComparisonView = z.infer<typeof runComparisonViewSchema>;
