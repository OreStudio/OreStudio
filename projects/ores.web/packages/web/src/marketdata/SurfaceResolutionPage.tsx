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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { useParams, useSearchParams } from 'react-router';
import { api } from '../api/client.js';
import {
    surfaceResolutionsApi,
    type IrCalibration,
    type IrCellFit,
    type SurfaceResolution,
} from '../api/surfaceResolutions.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import {
    Button,
    Dialog,
    Field,
    Input,
    Notice,
    PageHeader,
    Select,
    Tag,
    Textarea,
} from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { curves } from '../api/curves.js';
import {
    alternativeSourcesOf,
    cellOf,
    levelsOf,
    markedAddressOf,
    PIN_PARAMETERS,
    pinTargetOf,
    pointLabelOf,
    toBasisPoints,
    type PinParameter,
} from './surfaceResolution.js';

/**
 * The screen that resolves a surface's findings.
 *
 * A trader calibrates the surface at an as-of and reads what the fit found: the
 * cells beyond tolerance, each with the quote its smile misses most, the
 * conditions the surface breaks, and the cells the source quotes too thinly.
 * The trader excludes a quote, marks a point the quotes cannot support, pins a
 * parameter of a cell's smile, chooses another source, or rolls the surface forward, with a reason and an explanation, and calibrates again. Each resolution that stands shows who
 * recorded it and why. When the candidate is sound, the trader sends it to the
 * checker, who decides the publish in the inbox.
 */

/** What a dialog on the screen asks for. */
type Asking =
    | { readonly act: 'exclude'; readonly cell: IrCellFit }
    | { readonly act: 'roll' }
    | { readonly act: 'switch'; readonly sourceSeriesId: string }
    | {
          readonly act: 'override';
          readonly expiry: string;
          readonly term: string;
          readonly levels: readonly string[];
          readonly outputSeries: string;
      }
    | {
          readonly act: 'pin';
          readonly expiry: string;
          readonly term: string;
          /** What the fit found for the cell's parameters, when it fitted the cell. */
          readonly fitted: { readonly rho: number; readonly psi: number } | undefined;
      }
    | { readonly act: 'withdraw'; readonly resolution: SurfaceResolution }
    | { readonly act: 'publish' };

/** The instant the screen opens at: now, to the second, in the wire's spelling. */
function nowStated(): string {
    return new Date(Math.floor(Date.now() / 1000) * 1000).toISOString().replace('.000Z', 'Z');
}

export function SurfaceResolutionPage(): ReactNode {
    const { t, language } = useTranslation();
    const { blueprintId = '' } = useParams();
    const [search] = useSearchParams();
    const [asOf, setAsOf] = useState(search.get('as_of') ?? nowStated());
    const [asking, setAsking] = useState<Asking | undefined>(undefined);
    const [sent, setSent] = useState<string | undefined>(undefined);
    const queries = useQueryClient();

    const calibrate = useMutation({
        mutationFn: () => surfaceResolutionsApi.calibrateIrSurface({ blueprintId, asOf }),
        onSuccess: async () => {
            setSent(undefined);
            await queries.invalidateQueries({ queryKey: ['surface-resolutions', blueprintId] });
        },
    });
    const calibration: IrCalibration | undefined = calibrate.data;
    const resolutions = useQuery({
        queryKey: ['surface-resolutions', blueprintId, asOf],
        queryFn: () => surfaceResolutionsApi.surfaceResolutions({ blueprintId, asOf }),
        enabled: blueprintId !== '' && calibration !== undefined,
    });
    const beyond = (calibration?.cells ?? []).filter((cell) => cell.beyond_tolerance);

    return (
        <div className="space-y-6">
            <div>
                <AreaTrail
                    area="marketdata"
                    screen={t('marketdata.surfaceResolution.title')}
                    steps={[
                        {
                            label: t('marketdata.irSurfaces.title'),
                            to: PATHS.publishedIrSurfaces,
                        },
                    ]}
                />
                <PageHeader
                    title={calibration?.blueprint_name || t('marketdata.surfaceResolution.title')}
                    description={t('marketdata.surfaceResolution.lead')}
                />
            </div>

            <section className="card flex flex-wrap items-end gap-3 p-6">
                <Field label={t('marketdata.surfaceResolution.asOf')}>
                    <Input
                        value={asOf}
                        onChange={(event) => setAsOf(event.target.value.trim())}
                        className="font-mono"
                    />
                </Field>
                <Button
                    variant="primary"
                    pending={calibrate.isPending}
                    disabled={asOf === ''}
                    onClick={() => calibrate.mutate()}
                >
                    {t('marketdata.surfaceResolution.calibrate')}
                </Button>
                {calibration !== undefined && (
                    <>
                        <Button onClick={() => setAsking({ act: 'roll' })}>
                            {t('marketdata.surfaceResolution.rollForward')}
                        </Button>
                        <Button
                            disabled={calibration.source_series_id === ''}
                            onClick={() =>
                                setAsking({
                                    act: 'switch',
                                    sourceSeriesId: calibration.source_series_id,
                                })
                            }
                        >
                            {t('marketdata.surfaceResolution.switchSource')}
                        </Button>
                        <Button onClick={() => setAsking({ act: 'publish' })}>
                            {t('marketdata.surfaceResolution.sendToChecker')}
                        </Button>
                    </>
                )}
            </section>

            {calibrate.isError && <Notice tone="error">{calibrate.error.message}</Notice>}
            {sent !== undefined && <Notice tone="success">{sent}</Notice>}

            {calibration !== undefined && (
                <Findings
                    calibration={calibration}
                    beyond={beyond}
                    onExclude={(cell) => setAsking({ act: 'exclude', cell })}
                    onOverride={(expiry, term, levels) =>
                        setAsking({
                            act: 'override',
                            expiry,
                            term,
                            levels,
                            outputSeries: calibration.output_series,
                        })
                    }
                    onPin={(expiry, term, fitted) =>
                        setAsking({ act: 'pin', expiry, term, fitted })
                    }
                />
            )}

            {calibration !== undefined && (
                <Resolutions
                    resolutions={resolutions.data ?? []}
                    error={resolutions.isError ? resolutions.error.message : undefined}
                    onWithdraw={(resolution) => setAsking({ act: 'withdraw', resolution })}
                />
            )}

            {asking !== undefined && asking.act !== 'publish' && (
                <ResolveDialog
                    asking={asking}
                    blueprintId={blueprintId}
                    asOf={asOf}
                    onClose={() => setAsking(undefined)}
                />
            )}
            {asking?.act === 'publish' && (
                <PublishDialog
                    blueprintId={blueprintId}
                    asOf={asOf}
                    onClose={() => setAsking(undefined)}
                    onSent={(message) => {
                        setSent(message);
                        setAsking(undefined);
                    }}
                />
            )}
        </div>
    );
}

/** The resolutions that stand for the as-of, each with who recorded it and why. */
export function Resolutions({
    resolutions,
    error,
    onWithdraw,
}: {
    readonly resolutions: readonly SurfaceResolution[];
    readonly error: string | undefined;
    readonly onWithdraw: (resolution: SurfaceResolution) => void;
}): ReactNode {
    const { t, language } = useTranslation();
    return (
        <section className="card space-y-3 p-6">
            <h2 className="text-lg font-medium">{t('marketdata.surfaceResolution.resolutions')}</h2>
            {error !== undefined && <Notice tone="error">{error}</Notice>}
            {resolutions.length === 0 ? (
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.noResolutions')}
                </p>
            ) : (
                <table className="w-full text-sm">
                    <thead className="text-left text-ink-faint">
                        <tr>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.kind')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.point')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.who')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.why')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.recordedAt')}
                            </th>
                            <th className="px-3 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {resolutions.map((resolution) => (
                            <tr key={resolution.id} className="border-t border-line">
                                <td className="px-3 py-2">
                                    {t(
                                        `marketdata.surfaceResolution.kinds.${resolution.resolution_kind}`,
                                    )}
                                </td>
                                <td className="px-3 py-2 font-mono">
                                    {pointLabelOf(resolution.target)}
                                </td>
                                <td className="px-3 py-2">{resolution.modified_by}</td>
                                <td className="px-3 py-2">
                                    <span className="font-mono text-xs text-ink-faint">
                                        {resolution.change_reason_code}
                                    </span>
                                    <div>{resolution.change_commentary}</div>
                                </td>
                                <td className="px-3 py-2">
                                    {formatDateTime(resolution.recorded_at, language)}
                                </td>
                                <td className="px-3 py-2 text-right">
                                    <Button size="sm" onClick={() => onWithdraw(resolution)}>
                                        {t('marketdata.surfaceResolution.withdraw')}
                                    </Button>
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
        </section>
    );
}

/** What the fit found: the cells beyond tolerance with their worst quote, and the rest. */
export function Findings({
    calibration,
    beyond,
    onExclude,
    onOverride,
    onPin,
}: {
    readonly calibration: IrCalibration;
    readonly beyond: readonly IrCellFit[];
    readonly onExclude: (cell: IrCellFit) => void;
    /** Marks a point of a cell, choosing among the levels given. */
    readonly onOverride: (expiry: string, term: string, levels: readonly string[]) => void;
    /** Pins a parameter of a cell's smile, starting from what the fit found when it fitted it. */
    readonly onPin: (
        expiry: string,
        term: string,
        fitted: { readonly rho: number; readonly psi: number } | undefined,
    ) => void;
}): ReactNode {
    const levels = levelsOf(calibration.grid);
    const markable = calibration.output_series.includes('instrument=swaption');
    // The fit's figures describe the quotes, so a cell a mark now covers is still counted beyond
    // tolerance; the row says it carries a mark.
    const marked = new Set(calibration.overridden_points.map(cellOf));
    const { t, language } = useTranslation();
    return (
        <section className="card space-y-4 p-6">
            <header className="flex flex-wrap items-center gap-2">
                <h2 className="mr-2 text-lg font-medium">
                    {t('marketdata.surfaceResolution.findings')}
                </h2>
                <Tag tone={calibration.cells_beyond_tolerance > 0 ? 'warn' : 'up'}>
                    {t('marketdata.surfaceResolution.beyond', {
                        count: calibration.cells_beyond_tolerance,
                    })}
                </Tag>
                <Tag tone="neutral">
                    {t('marketdata.surfaceResolution.largestError', {
                        bp: toBasisPoints(calibration.max_cell_error),
                    })}
                </Tag>
                {calibration.violations.length > 0 && (
                    <Tag tone="down">
                        {t('marketdata.surfaceResolution.violations', {
                            count: calibration.violations.length,
                        })}
                    </Tag>
                )}
                {calibration.missing.length > 0 && (
                    <Tag tone="muted">
                        {t('marketdata.surfaceResolution.missing', {
                            count: calibration.missing.length,
                        })}
                    </Tag>
                )}
            </header>
            {calibration.rolled_forward_from !== null && (
                <Notice tone="info">
                    {t('marketdata.surfaceResolution.rolledFrom', {
                        at: formatDateTime(calibration.rolled_forward_from, language),
                    })}
                </Notice>
            )}
            {calibration.pinned_parameters.length > 0 && (
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.pinned', {
                        parameters: calibration.pinned_parameters.map(pointLabelOf).join(', '),
                    })}
                </p>
            )}
            {calibration.overridden_points.length > 0 && (
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.overridden', {
                        points: calibration.overridden_points.map(pointLabelOf).join(', '),
                    })}
                </p>
            )}
            {calibration.excluded_quotes.length > 0 && (
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.excluded', {
                        points: calibration.excluded_quotes.map(pointLabelOf).join(', '),
                    })}
                </p>
            )}
            {beyond.length === 0 ? (
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.noneBeyond')}
                </p>
            ) : (
                <table className="w-full text-sm">
                    <thead className="text-left text-ink-faint">
                        <tr>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.cell')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.error')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.worstQuote')}
                            </th>
                            <th className="px-3 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {beyond.map((cell) => (
                            <tr
                                key={`${cell.expiry}x${cell.term}`}
                                className="border-t border-line"
                            >
                                <td className="px-3 py-2 font-mono">
                                    {cell.expiry}×{cell.term}
                                    {marked.has(`${cell.expiry}×${cell.term}`) && (
                                        <span className="ml-2">
                                            <Tag tone="accent" small>
                                                {t('marketdata.surfaceResolution.marked')}
                                            </Tag>
                                        </span>
                                    )}
                                </td>
                                <td className="px-3 py-2 font-mono">
                                    {toBasisPoints(cell.max_error)}
                                </td>
                                <td className="px-3 py-2 font-mono">
                                    {pointLabelOf(cell.worst_quote)}
                                </td>
                                <td className="px-3 py-2 text-right">
                                    <Button
                                        size="sm"
                                        disabled={cell.worst_quote === ''}
                                        onClick={() => onExclude(cell)}
                                    >
                                        {t('marketdata.surfaceResolution.exclude')}
                                    </Button>
                                    <Button
                                        size="sm"
                                        className="ml-2"
                                        disabled={!markable}
                                        onClick={() => onOverride(cell.expiry, cell.term, levels)}
                                    >
                                        {t('marketdata.surfaceResolution.override')}
                                    </Button>
                                    <Button
                                        size="sm"
                                        className="ml-2"
                                        disabled={!markable}
                                        onClick={() =>
                                            onPin(cell.expiry, cell.term, {
                                                rho: cell.rho,
                                                psi: cell.psi,
                                            })
                                        }
                                    >
                                        {t('marketdata.surfaceResolution.pin')}
                                    </Button>
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
            {calibration.missing.length > 0 && (
                <table className="w-full text-sm">
                    <thead className="text-left text-ink-faint">
                        <tr>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.cell')}
                            </th>
                            <th className="px-3 py-2">
                                {t('marketdata.surfaceResolution.columns.missingLevels')}
                            </th>
                            <th className="px-3 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {calibration.missing.map((cell) => (
                            <tr
                                key={`${cell.expiry}x${cell.term}`}
                                className="border-t border-line"
                            >
                                <td className="px-3 py-2 font-mono">
                                    {cell.expiry}×{cell.term}
                                </td>
                                <td className="px-3 py-2 font-mono">
                                    {cell.missing_levels.join(', ')}
                                </td>
                                <td className="px-3 py-2 text-right">
                                    <Button
                                        size="sm"
                                        disabled={!markable}
                                        onClick={() =>
                                            onOverride(cell.expiry, cell.term, cell.missing_levels)
                                        }
                                    >
                                        {t('marketdata.surfaceResolution.override')}
                                    </Button>
                                    <Button
                                        size="sm"
                                        className="ml-2"
                                        disabled={!markable}
                                        onClick={() => onPin(cell.expiry, cell.term, undefined)}
                                    >
                                        {t('marketdata.surfaceResolution.pin')}
                                    </Button>
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            )}
            {calibration.violations.length > 0 && (
                <ul className="list-disc pl-5 text-sm">
                    {calibration.violations.map((violation, index) => (
                        <li key={index}>{violation.description}</li>
                    ))}
                </ul>
            )}
        </section>
    );
}

/** The dialog that records an exclusion or a roll forward, or withdraws a resolution. */
function ResolveDialog({
    asking,
    blueprintId,
    asOf,
    onClose,
}: {
    readonly asking: Exclude<Asking, { readonly act: 'publish' }>;
    readonly blueprintId: string;
    readonly asOf: string;
    readonly onClose: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const withdrawing = asking.act === 'withdraw';
    const reasons = useQuery({
        queryKey: ['change-reasons', 'surface', withdrawing ? 'withdraw' : 'state'],
        queryFn: () => api.changeReasons('surface', withdrawing ? 'withdraw' : 'state'),
    });
    const [reason, setReason] = useState('');
    const [commentary, setCommentary] = useState('');
    const [level, setLevel] = useState(asking.act === 'override' ? (asking.levels[0] ?? '') : '');
    const [mark, setMark] = useState('');
    const [parameter, setParameter] = useState<PinParameter>('rho');
    const [chosenSeries, setChosenSeries] = useState('');
    const listed = useQuery({
        queryKey: ['surface-source-candidates'],
        queryFn: () => curves.seriesList(),
        enabled: asking.act === 'switch',
    });
    const sources =
        asking.act === 'switch'
            ? alternativeSourcesOf(listed.data?.series ?? [], asking.sourceSeriesId)
            : undefined;
    const markValue = Number(mark);
    const markReady =
        asking.act === 'override'
            ? mark !== '' && Number.isFinite(markValue) && markValue > 0
            : asking.act === 'pin'
              ? mark !== '' && Number.isFinite(markValue)
              : true;
    const target =
        asking.act === 'exclude'
            ? asking.cell.worst_quote
            : asking.act === 'override'
              ? markedAddressOf(asking.outputSeries, asking.expiry, asking.term, level)
              : asking.act === 'pin'
                ? pinTargetOf(asking.expiry, asking.term, parameter)
                : asking.act === 'switch'
                  ? chosenSeries
                  : '';
    const act = useMutation({
        mutationFn: () =>
            asking.act === 'withdraw'
                ? surfaceResolutionsApi.withdrawSurfaceResolution({
                      id: asking.resolution.id,
                      reasonCode: reason,
                      commentary: commentary.trim(),
                  })
                : surfaceResolutionsApi.recordSurfaceResolution({
                      surfaceKind: 'ir_vol_surface',
                      blueprintId,
                      asOf,
                      resolutionKind:
                          asking.act === 'exclude'
                              ? 'exclude_quote'
                              : asking.act === 'override'
                                ? 'override_mark'
                                : asking.act === 'pin'
                                  ? 'pin_parameter'
                                  : asking.act === 'switch'
                                    ? 'switch_source'
                                    : 'roll_forward',
                      target,
                      value: asking.act === 'override' || asking.act === 'pin' ? markValue : 0,
                      reasonCode: reason,
                      commentary: commentary.trim(),
                  }),
        onSuccess: async () => {
            await queries.invalidateQueries({ queryKey: ['surface-resolutions', blueprintId] });
            onClose();
        },
    });
    const point =
        asking.act === 'withdraw'
            ? pointLabelOf(asking.resolution.target)
            : asking.act === 'switch'
              ? ''
              : pointLabelOf(target);
    return (
        <Dialog
            title={t(`marketdata.surfaceResolution.dialog.${asking.act}.title`)}
            name={`surface-resolution-${asking.act}`}
            onClose={onClose}
            footer={
                <>
                    <Button onClick={onClose}>{t('common.cancel')}</Button>
                    <Button
                        variant={withdrawing ? 'danger' : 'primary'}
                        disabled={
                            reason === '' ||
                            commentary.trim() === '' ||
                            !markReady ||
                            ((asking.act === 'override' || asking.act === 'switch') &&
                                target === '')
                        }
                        pending={act.isPending}
                        onClick={() => act.mutate()}
                    >
                        {t(`marketdata.surfaceResolution.dialog.${asking.act}.submit`)}
                    </Button>
                </>
            }
        >
            {act.isError && <Notice tone="error">{act.error.message}</Notice>}
            <div className="space-y-3">
                {point !== '' && <p className="font-mono text-sm">{point}</p>}
                {sources !== undefined && (
                    <Field
                        label={t('marketdata.surfaceResolution.dialog.switch.series')}
                        {...(sources.source === undefined
                            ? {}
                            : {
                                  hint: t('marketdata.surfaceResolution.dialog.switch.current', {
                                      provider: sources.source.series_identity.provider_code,
                                  }),
                              })}
                    >
                        {listed.isError ? (
                            <Notice tone="error">{listed.error.message}</Notice>
                        ) : sources.others.length === 0 && !listed.isPending ? (
                            <p className="text-sm text-ink-muted">
                                {t('marketdata.surfaceResolution.dialog.switch.none')}
                            </p>
                        ) : (
                            <Select
                                value={chosenSeries}
                                onChange={(event) => setChosenSeries(event.target.value)}
                            >
                                <option value="">
                                    {t('marketdata.surfaceResolution.dialog.switch.choose')}
                                </option>
                                {sources.others.map((series) => (
                                    <option key={series.series_id} value={series.series_id}>
                                        {series.series_identity.provider_code}
                                    </option>
                                ))}
                            </Select>
                        )}
                    </Field>
                )}
                {asking.act === 'pin' && (
                    <>
                        <Field label={t('marketdata.surfaceResolution.dialog.pin.parameter')}>
                            <Select
                                value={parameter}
                                onChange={(event) =>
                                    setParameter(event.target.value === 'psi' ? 'psi' : 'rho')
                                }
                            >
                                {PIN_PARAMETERS.map((one) => (
                                    <option key={one} value={one}>
                                        {t(`marketdata.surfaceResolution.dialog.pin.${one}`)}
                                    </option>
                                ))}
                            </Select>
                        </Field>
                        <Field
                            label={t('marketdata.surfaceResolution.dialog.pin.value')}
                            hint={
                                asking.fitted === undefined
                                    ? t('marketdata.surfaceResolution.dialog.pin.noFit')
                                    : t('marketdata.surfaceResolution.dialog.pin.fitted', {
                                          value: asking.fitted[parameter].toPrecision(4),
                                      })
                            }
                        >
                            <Input
                                value={mark}
                                inputMode="decimal"
                                className="font-mono"
                                onChange={(event) => setMark(event.target.value.trim())}
                            />
                        </Field>
                    </>
                )}
                {asking.act === 'override' && (
                    <>
                        <Field label={t('marketdata.surfaceResolution.dialog.override.level')}>
                            <Select
                                value={level}
                                onChange={(event) => setLevel(event.target.value)}
                            >
                                {asking.levels.map((one) => (
                                    <option key={one} value={one}>
                                        {one}
                                    </option>
                                ))}
                            </Select>
                        </Field>
                        <Field
                            label={t('marketdata.surfaceResolution.dialog.override.mark')}
                            hint={t('marketdata.surfaceResolution.dialog.override.markHint')}
                        >
                            <Input
                                value={mark}
                                inputMode="decimal"
                                className="font-mono"
                                onChange={(event) => setMark(event.target.value.trim())}
                            />
                        </Field>
                    </>
                )}
                <Field label={t('marketdata.surfaceResolution.dialog.reason')}>
                    <Select value={reason} onChange={(event) => setReason(event.target.value)}>
                        <option value="">
                            {t('marketdata.surfaceResolution.dialog.chooseReason')}
                        </option>
                        {(reasons.data ?? []).map((one) => (
                            <option key={one.code} value={one.code}>
                                {one.description}
                            </option>
                        ))}
                    </Select>
                </Field>
                <Field label={t('marketdata.surfaceResolution.dialog.commentary')}>
                    <Textarea
                        rows={3}
                        maxLength={2000}
                        value={commentary}
                        onChange={(event) => setCommentary(event.target.value)}
                    />
                </Field>
                <p className="text-sm text-ink-muted">
                    {t(`marketdata.surfaceResolution.dialog.${asking.act}.effect`)}
                </p>
            </div>
        </Dialog>
    );
}

/** The dialog that sends the candidate to the checker. */
function PublishDialog({
    blueprintId,
    asOf,
    onClose,
    onSent,
}: {
    readonly blueprintId: string;
    readonly asOf: string;
    readonly onClose: () => void;
    readonly onSent: (message: string) => void;
}): ReactNode {
    const { t } = useTranslation();
    const [reason, setReason] = useState('');
    const publish = useMutation({
        mutationFn: () =>
            surfaceResolutionsApi.publishIrSurface({ blueprintId, asOf, reason: reason.trim() }),
        onSuccess: (answer) => onSent(answer.message),
    });
    return (
        <Dialog
            title={t('marketdata.surfaceResolution.dialog.publish.title')}
            name="surface-resolution-publish"
            onClose={onClose}
            footer={
                <>
                    <Button onClick={onClose}>{t('common.cancel')}</Button>
                    <Button
                        variant="primary"
                        pending={publish.isPending}
                        onClick={() => publish.mutate()}
                    >
                        {t('marketdata.surfaceResolution.dialog.publish.submit')}
                    </Button>
                </>
            }
        >
            {publish.isError && <Notice tone="error">{publish.error.message}</Notice>}
            <div className="space-y-3">
                <Field label={t('marketdata.surfaceResolution.dialog.publish.reason')}>
                    <Textarea
                        rows={2}
                        maxLength={2000}
                        value={reason}
                        onChange={(event) => setReason(event.target.value)}
                    />
                </Field>
                <p className="text-sm text-ink-muted">
                    {t('marketdata.surfaceResolution.dialog.publish.effect')}
                </p>
            </div>
        </Dialog>
    );
}
