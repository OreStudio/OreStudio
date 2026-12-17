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

import type { ProducedMessageAbout, ProducedObject, ProducedRef } from '../api/client.js';
import {
    PATHS,
    fixingSeriesPath,
    publishedCurvePath,
    publishedIrSurfacePath,
    publishedSurfacePath,
} from '../shell/paths.js';

/**
 * The page of one produced object. The page of a curve tells the parties of one
 * curve apart by the short code of the party, which is what its list links, so
 * the address names the code and not the id. A spot is observed and not built,
 * so its page is the page of its series.
 */
export function producedPath(object: ProducedObject): string {
    switch (object.kind) {
        case 'curve':
            return publishedCurvePath(object.name, object.party);
        case 'fx_forward':
            return `${PATHS.fxForwards}?pair=${encodeURIComponent(object.name)}`;
        case 'fx_vol_surface':
            return publishedSurfacePath(object.subjectId, object.asOf);
        case 'ir_vol_surface':
            return publishedIrSurfacePath(object.subjectId, object.asOf);
        case 'fx_spot':
            return fixingSeriesPath(object.series.uri, object.name, object.series.provider);
    }
}

/**
 * The page of the object a reference names. A reference states no as-of, and the
 * page of a surface is addressed by one, so a surface has no page from here.
 *
 * A reference states the id of its party and not the code, so the code is the
 * owner's when both are of one party, and the address names no party otherwise.
 */
export function producedRefPath(ref: ProducedRef, owner: ProducedObject): string | undefined {
    if (ref.kind === 'curve') {
        return publishedCurvePath(ref.name, ref.partyId === owner.partyId ? owner.party : '');
    }
    if (ref.kind === 'fx_forward')
        return `${PATHS.fxForwards}?pair=${encodeURIComponent(ref.name)}`;
    if (ref.kind === 'fx_spot' && ref.series.uri !== '')
        return fixingSeriesPath(ref.series.uri, ref.name, ref.series.provider);
    return undefined;
}

/**
 * The page of the data a message of a build is about. A curve opens its page,
 * under the code of the owner when both are of one party. A spot opens the
 * instruments of its pair, because a spot that was not observed has no page of
 * its own. Data the store no longer names has no page, and neither has a
 * funding curve that is not configured.
 */
export function messageAboutPath(
    about: ProducedMessageAbout | undefined,
    owner: ProducedObject,
): string | undefined {
    if (about === undefined || about.name === '') return undefined;
    if (about.kind === 'curve') {
        return publishedCurvePath(about.name, about.partyId === owner.partyId ? owner.party : '');
    }
    if (about.kind === 'fx_spot') {
        return `${PATHS.instruments}?q=${encodeURIComponent(about.name.replaceAll('/', ' '))}`;
    }
    return undefined;
}
