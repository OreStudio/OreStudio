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

import type { ReactNode } from 'react';
import type { LatentLaw, LatentObject } from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { Card } from '../../../ui/Card.js';
import { Notice, Tag } from '../../../ui/Primitives.js';
import { atmOf, curvatureGivenUp, halfLifeDays, independentPart, quotedGap } from './latentLaw.js';

const LAW = 'marketdata.health.latent.object.law';

const percent = (x: number): string => `${(x * 100).toFixed(2)}%`;
const fixed = (x: number, digits = 4): string => x.toFixed(digits);

/**
 * How the surface's target smile is read from its underlying's law: the state the law read, each
 * expiry's smile with its parts and the slices matched and held, and every setting the law reads.
 */
export function LawTab({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const law = object.law;
    if (law === undefined) return <Notice tone="info">{t(`${LAW}.none`)}</Notice>;
    return (
        <div className="space-y-6" data-latent-law={object.name}>
            <p className="text-sm text-ink-muted">{t(`${LAW}.lead`)}</p>
            <StateCard law={law} />
            <ReadingsCard law={law} />
            <SettingsCard law={law} />
            <EquationsCard kind={object.kind} />
        </div>
    );
}

function StateCard({ law }: { readonly law: LatentLaw }): ReactNode {
    const { t } = useTranslation();
    const head = (key: string): ReactNode => (
        <th className="py-1 pr-4 font-normal">{t(`${LAW}.col.${key}`)}</th>
    );
    return (
        <Card title={t(`${LAW}.stateTitle`)}>
            <p className="text-sm text-ink-muted">
                {t(`${LAW}.stateLead`, { underlying: law.underlying })}
            </p>
            <table className="w-full text-sm" aria-label={t(`${LAW}.stateTitle`)}>
                <thead>
                    <tr className="text-left text-xs text-ink-faint">
                        {head('factor')}
                        {head('variance')}
                        {head('longRun')}
                        {head('reversion')}
                        {head('halfLife')}
                        {head('volOfVar')}
                        {head('correlation')}
                    </tr>
                </thead>
                <tbody>
                    {law.factors.map((f, i) => {
                        const days = halfLifeDays(f.reversion);
                        return (
                            <tr key={i} className="border-t border-line-subtle" data-law-factor={i}>
                                <td className="py-1 pr-4">{t(`${LAW}.factor`, { n: i + 1 })}</td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {fixed(f.variance, 5)}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {fixed(f.longRunVariance, 5)}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {fixed(f.reversion, 2)}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {days === undefined
                                        ? t(`${LAW}.noReversion`)
                                        : t(`${LAW}.days`, { days: days.toFixed(1) })}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {fixed(f.volatilityOfVariance, 3)}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {fixed(f.correlation, 3)}
                                </td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
            <dl className="grid grid-cols-[auto_1fr] gap-x-4 gap-y-1 text-sm">
                <dt className="text-ink-muted">{t(`${LAW}.factorCorrelation`)}</dt>
                <dd className="font-mono tabular-nums">{fixed(law.factorCorrelation, 3)}</dd>
                <dt className="text-ink-muted">{t(`${LAW}.dailySkewness`)}</dt>
                <dd className="font-mono tabular-nums">{fixed(law.skewness, 3)}</dd>
                <dt className="text-ink-muted">{t(`${LAW}.dailyKurtosis`)}</dt>
                <dd className="font-mono tabular-nums">{fixed(law.excessKurtosis, 3)}</dd>
            </dl>
        </Card>
    );
}

function ReadingsCard({ law }: { readonly law: LatentLaw }): ReactNode {
    const { t } = useTranslation();
    const head = (key: string): ReactNode => (
        <th className="py-1 pr-3 font-normal">{t(`${LAW}.col.${key}`)}</th>
    );
    const cell = 'py-1 pr-3 font-mono tabular-nums';
    return (
        <Card title={t(`${LAW}.readingsTitle`)}>
            <p className="text-sm text-ink-muted">{t(`${LAW}.readingsLead`)}</p>
            <div className="overflow-x-auto">
                <table className="w-full text-sm" aria-label={t(`${LAW}.readingsTitle`)}>
                    <thead>
                        <tr className="text-left text-xs text-ink-faint">
                            {head('expiry')}
                            {head('atm')}
                            {head('skew')}
                            {head('curvature')}
                            {head('expansionSkew')}
                            {head('independentSkew')}
                            {head('expansionCurvature')}
                            {head('independentCurvature')}
                            {head('matched')}
                            {head('held')}
                            {head('quoted')}
                            {head('gap')}
                            {head('heldBy')}
                        </tr>
                    </thead>
                    <tbody>
                        {law.expiries.map((e) => {
                            const part = independentPart(e);
                            const givenUp = curvatureGivenUp(e);
                            return (
                                <tr
                                    key={e.expiryId}
                                    className="border-t border-line-subtle"
                                    data-law-expiry={e.expiryId}
                                    {...(e.heldBy.length > 0 && { 'data-law-held': true })}
                                >
                                    <td className="py-1 pr-3 font-mono text-xs">{e.expiryId}</td>
                                    <td className={cell}>{percent(e.atmVolatility)}</td>
                                    <td className={cell}>{fixed(e.skew)}</td>
                                    <td className={cell}>{fixed(e.curvature)}</td>
                                    <td className={cell}>{fixed(e.expansionSkew)}</td>
                                    <td className={cell}>{fixed(part.skew)}</td>
                                    <td className={cell}>{fixed(e.expansionCurvature)}</td>
                                    <td className={cell}>{fixed(part.curvature)}</td>
                                    <td className={cell}>
                                        {t(`${LAW}.slice`, {
                                            rho: fixed(e.matched.rho, 3),
                                            psi: fixed(e.matched.psi),
                                        })}
                                    </td>
                                    <td className={cell}>
                                        {t(`${LAW}.slice`, {
                                            rho: fixed(e.held.rho, 3),
                                            psi: fixed(e.held.psi),
                                        })}
                                    </td>
                                    <td className={cell}>{percent(atmOf(e.quoted, e.years))}</td>
                                    <td className={cell}>{percent(quotedGap(e))}</td>
                                    <td className="py-1 pr-3">
                                        <span className="flex flex-wrap gap-1">
                                            {e.heldBy.map((bound) => (
                                                <Tag key={bound} tone="warn" small>
                                                    {t(`${LAW}.bound.${bound}`)}
                                                </Tag>
                                            ))}
                                        </span>
                                        {givenUp > 0 && (
                                            <span className="block text-xs text-ink-muted">
                                                {t(`${LAW}.givenUp`, { psi: fixed(givenUp) })}
                                            </span>
                                        )}
                                    </td>
                                </tr>
                            );
                        })}
                    </tbody>
                </table>
            </div>
        </Card>
    );
}

function SettingsCard({ law }: { readonly law: LatentLaw }): ReactNode {
    const { t } = useTranslation();
    const head = (key: string): ReactNode => (
        <th className="py-1 pr-4 font-normal">{t(`${LAW}.col.${key}`)}</th>
    );
    return (
        <Card title={t(`${LAW}.settingsTitle`)}>
            <p className="text-sm text-ink-muted">{t(`${LAW}.settingsLead`)}</p>
            <table className="w-full text-sm" aria-label={t(`${LAW}.settingsTitle`)}>
                <thead>
                    <tr className="text-left text-xs text-ink-faint">
                        {head('setting')}
                        {head('value')}
                        {head('does')}
                        {head('setIn')}
                        {head('acted')}
                    </tr>
                </thead>
                <tbody>
                    {law.settings.map((s) => (
                        <tr
                            key={s.name}
                            className="border-t border-line-subtle"
                            data-law-setting={s.name}
                        >
                            <td className="py-1 pr-4">{t(`${LAW}.setting.${s.name}.name`)}</td>
                            <td className="py-1 pr-4 font-mono tabular-nums">{s.value}</td>
                            <td className="py-1 pr-4 text-ink-muted">
                                {t(`${LAW}.setting.${s.name}.does`)}
                            </td>
                            <td className="py-1 pr-4">
                                <Tag tone="muted" small>
                                    {t(`${LAW}.fixedInCode`)}
                                </Tag>
                                <span className="ml-2 font-mono text-xs text-ink-faint">
                                    {s.setIn}
                                </span>
                            </td>
                            <td className="py-1 pr-4">
                                {s.bound === '' ? (
                                    <span className="text-ink-faint">{t(`${LAW}.noBound`)}</span>
                                ) : s.acted ? (
                                    <Tag tone="warn" small>
                                        {t(`${LAW}.acted`)}
                                    </Tag>
                                ) : (
                                    <Tag tone="muted" small>
                                        {t(`${LAW}.idle`)}
                                    </Tag>
                                )}
                            </td>
                        </tr>
                    ))}
                </tbody>
            </table>
        </Card>
    );
}

/**
 * The equations of each law: an FX surface's law reads a spot's variance, a swaption
 * surface's projects a short rate's through each pillar and holds its slices by the
 * butterfly bounds alone, since a tenor's expiries are options on different swaps. A
 * cap and floor surface's law is the swaption law at the index's tenor; its caplets
 * take the shortest swaption tenor's deviation from its law, and a cap quotes the
 * flat volatility of its caplet strip.
 */
const FX_EQUATIONS = ['forecast', 'expansion', 'independent', 'slice', 'bounds'] as const;
const SWAPTION_EQUATIONS = ['projection', 'normalSmile', 'slice', 'butterfly'] as const;
const CAP_EQUATIONS = [
    'projection',
    'normalSmile',
    'slice',
    'capletMap',
    'flatCap',
    'butterfly',
] as const;
const EQUATIONS_OF: Readonly<Record<string, readonly string[]>> = {
    swaption_vol_surface: SWAPTION_EQUATIONS,
    cap_floor_vol_surface: CAP_EQUATIONS,
};

function EquationsCard({ kind }: { readonly kind: string }): ReactNode {
    const { t } = useTranslation();
    const equations = EQUATIONS_OF[kind] ?? FX_EQUATIONS;
    return (
        <Card title={t(`${LAW}.equationsTitle`)}>
            <details>
                <summary className="cursor-pointer text-sm text-ink-muted">
                    {t(`${LAW}.equationsLead`)}
                </summary>
                <dl className="mt-3 space-y-3 text-sm">
                    {equations.map((key) => (
                        <div key={key} data-law-equation={key}>
                            <dt className="font-medium">{t(`${LAW}.equation.${key}.title`)}</dt>
                            <dd className="font-mono text-xs">
                                {t(`${LAW}.equation.${key}.formula`)}
                            </dd>
                            <dd className="text-xs text-ink-muted">
                                {t(`${LAW}.equation.${key}.source`)}
                            </dd>
                        </div>
                    ))}
                </dl>
            </details>
        </Card>
    );
}
