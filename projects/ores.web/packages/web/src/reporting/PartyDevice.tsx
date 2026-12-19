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
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { REPORT_DEVICES, reportDeviceSchema, type ReportDevice } from '@ores/wire-protocol/browser';
import { useHolds } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { Field, Notice, Select } from '../ui/Primitives.js';

export const partyDeviceKey = (partyId: string): readonly string[] => [
    'party-report-device',
    partyId,
];

/** What the reports of one party price on, and the switch between the choices. */
export function PartyDevice({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const holds = useHolds();
    const queries = useQueryClient();
    const device = useQuery({
        queryKey: partyDeviceKey(partyId),
        queryFn: () => api.partyReportDevice(partyId),
        meta: { quiet: true },
    });
    const change = useMutation({
        mutationFn: (next: ReportDevice) => api.switchPartyReportDevice(partyId, next),
        onSuccess: (now) => queries.setQueryData(partyDeviceKey(partyId), now),
    });
    if (device.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (device.isError) {
        return <ReadFailure error={device.error} onRetry={() => void device.refetch()} />;
    }
    return (
        <section className="card space-y-3 p-6">
            <Field label={t('reporting.device.title')} hint={t('reporting.device.lead')}>
                <Select
                    value={change.isPending ? change.variables : device.data}
                    disabled={change.isPending || !holds(PERMISSION.systemSettingsWrite)}
                    onChange={(event) =>
                        change.mutate(reportDeviceSchema.parse(event.target.value))
                    }
                >
                    {REPORT_DEVICES.map((one) => (
                        <option key={one} value={one}>
                            {t(`reporting.device.names.${one}`)}
                        </option>
                    ))}
                </Select>
            </Field>
            {change.isError && <Notice tone="error">{t('reporting.device.failed')}</Notice>}
        </section>
    );
}
