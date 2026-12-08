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

import type { Translate } from '../inbox/kinds.js';
import type { ListColumn } from '../refdata/RecordList.js';
import { Sparkline } from './Sparkline.js';

/**
 * The column of a list that draws the shape of each line. A line with fewer
 * than two values draws nothing, and the rest of the line stays as it is.
 */
export function shapeColumn<Row>(
    t: Translate,
    shapeOf: (row: Row) => readonly number[],
    labelOf: (row: Row) => string,
): ListColumn<Row> {
    return {
        id: 'shape',
        header: t('marketdata.listShape.column'),
        cell: (row) => <Sparkline points={shapeOf(row)} label={labelOf(row)} />,
    };
}
