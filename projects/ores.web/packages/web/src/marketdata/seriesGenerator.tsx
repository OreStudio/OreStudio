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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { NodeInGraph } from './synthetic/feedNode.js';

const FIELD = 'marketdata.seriesGenerator';

/**
 * The node of the generator graph that makes a series: the step of the trace
 * of a quote that leaves the store.
 *
 * The node says its state and its reason, what it reads and what reads it,
 * and each of those is the way to its own page. A series no node of the graph
 * makes draws nothing, and so does a person who may not read the graph: the
 * section is an addition to the page and never its failure.
 */
export function SeriesGenerator({
    uri,
    provider,
}: {
    readonly uri: string;
    readonly provider: string;
}): ReactNode {
    const { t } = useTranslation();
    const graph = useQuery({
        queryKey: ['feed-graph', 'series', uri, provider],
        queryFn: () => api.feedGraphOfSeries(uri, provider),
        refetchInterval: 15000,
        retry: false,
        enabled: uri !== '' && provider !== '',
    });
    if (graph.data === undefined || graph.data.node === '') return null;
    return (
        <section className="card space-y-3 p-6">
            <h2 className="text-sm font-medium">{t(`${FIELD}.title`)}</h2>
            <p className="text-sm text-ink-muted">{t(`${FIELD}.lead`)}</p>
            <NodeInGraph graph={graph.data} name={graph.data.node} named />
        </section>
    );
}
