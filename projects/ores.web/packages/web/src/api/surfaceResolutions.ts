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
import { nullableWireTimestampSchema, wireTimestampSchema } from '@ores/wire-protocol/browser';
import { request } from './transport.js';

/**
 * The reads and writes of the screen that resolves a surface's findings.
 *
 * A party calibrates a candidate at an as-of, reads what the fit found, records
 * how it resolves a finding, calibrates again, and sends the candidate to the
 * checker. A field name here is the C++ member name, because that is the key the
 * server serialises.
 */

const JSON_HEADERS = { 'Content-Type': 'application/json' } as const;

/** The kinds of surface a resolution acts on. */
export type SurfaceKind = 'ir_vol_surface' | 'fx_vol_surface';

/** What a resolution does. */
export type ResolutionKind =
    'exclude_quote' | 'roll_forward' | 'override_mark' | 'pin_parameter' | 'switch_source';

/** One cell of a calibrated interest rate surface, as its fit found it. */
const irCellFitSchema = z.object({
    expiry: z.string().default(''),
    term: z.string().default(''),
    at_money: z.number().default(0),
    rho: z.number().default(0),
    psi: z.number().default(0),
    max_error: z.number().default(0),
    beyond_tolerance: z.boolean().default(false),
    quotes: z.int().nonnegative().default(0),
    worst_quote: z.string().default(''),
});

export type IrCellFit = z.infer<typeof irCellFitSchema>;

/** A condition the calibrated surface breaks. */
const irViolationSchema = z.object({
    kind: z.string().default(''),
    expiry: z.string().default(''),
    term: z.string().default(''),
    strike_level: z.string().default(''),
    description: z.string().default(''),
});

/** A cell of the grid the source quotes too thinly to fit. */
const irMissingCellSchema = z.object({
    expiry: z.string().default(''),
    term: z.string().default(''),
    missing_levels: z.array(z.string()).default([]),
});

/** A point of the candidate surface. */
const irSurfacePointSchema = z.object({
    expiry: z.string().default(''),
    term: z.string().default(''),
    strike_level: z.string().default(''),
    volatility: z.number().default(0),
});

/** A calibration's candidate and what its fit found. */
const irCalibrationSchema = z.object({
    calibration_id: z.string().default(''),
    blueprint_name: z.string().default(''),
    as_of: wireTimestampSchema,
    max_cell_error: z.number().default(0),
    cells_beyond_tolerance: z.int().nonnegative().default(0),
    cells: z.array(irCellFitSchema).default([]),
    violations: z.array(irViolationSchema).default([]),
    missing: z.array(irMissingCellSchema).default([]),
    grid: z.array(irSurfacePointSchema).default([]),
    excluded_quotes: z.array(z.string()).default([]),
    overridden_points: z.array(z.string()).default([]),
    pinned_parameters: z.array(z.string()).default([]),
    output_series: z.string().default(''),
    source_series_id: z.string().default(''),
    rolled_forward_from: nullableWireTimestampSchema.optional().default(null),
});

export type IrCalibration = z.infer<typeof irCalibrationSchema>;

/** One resolution that stands for a calibration, with who recorded it and why. */
const surfaceResolutionSchema = z.object({
    id: z.string(),
    version: z.number().default(0),
    blueprint_id: z.string().default(''),
    as_of: wireTimestampSchema,
    target: z.string().default(''),
    value: z.number().default(0),
    resolution_kind: z.string().default(''),
    surface_kind: z.string().default(''),
    modified_by: z.string().default(''),
    change_reason_code: z.string().default(''),
    change_commentary: z.string().default(''),
    recorded_at: wireTimestampSchema,
});

export type SurfaceResolution = z.infer<typeof surfaceResolutionSchema>;

/** The answer of a publish: the approval request it raised and the state that request is in. */
const surfacePublishSchema = z.object({
    message: z.string().default(''),
    approval_request_id: z.string().default(''),
    state_code: z.string().default(''),
});

export type SurfacePublish = z.infer<typeof surfacePublishSchema>;

export const surfaceResolutionsApi = {
    /** Calibrates the blueprint's surface at the as-of, applying the resolutions that stand. */
    async calibrateIrSurface(ask: {
        readonly blueprintId: string;
        readonly asOf: string;
    }): Promise<IrCalibration> {
        return irCalibrationSchema.parse(
            await request('/api/ir-vol-surfaces/calibrate', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ blueprint_id: ask.blueprintId, as_of: ask.asOf }),
            }),
        );
    },

    /** Sends the candidate at the as-of to the checker through the publish's approval request. */
    async publishIrSurface(ask: {
        readonly blueprintId: string;
        readonly asOf: string;
        readonly reason: string;
    }): Promise<SurfacePublish> {
        return surfacePublishSchema.parse(
            await request('/api/ir-vol-surfaces/publish', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    blueprint_id: ask.blueprintId,
                    as_of: ask.asOf,
                    reason: ask.reason,
                }),
            }),
        );
    },

    /** The resolutions that stand for the blueprint at the as-of. */
    async surfaceResolutions(ask: {
        readonly blueprintId: string;
        readonly asOf: string;
    }): Promise<readonly SurfaceResolution[]> {
        const query = new URLSearchParams({ blueprint_id: ask.blueprintId, as_of: ask.asOf });
        return z
            .object({ resolutions: z.array(surfaceResolutionSchema).default([]) })
            .parse(await request(`/api/surface-resolutions?${query.toString()}`, { method: 'GET' }))
            .resolutions;
    },

    /** Records how the party resolves a finding of the surface at the as-of. */
    async recordSurfaceResolution(ask: {
        readonly surfaceKind: SurfaceKind;
        readonly blueprintId: string;
        readonly asOf: string;
        readonly resolutionKind: ResolutionKind;
        readonly target: string;
        /** The mark an override writes or the value a pin keeps; zero for every other kind. */
        readonly value: number;
        readonly reasonCode: string;
        readonly commentary: string;
    }): Promise<void> {
        await request('/api/surface-resolutions', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                surface_kind: ask.surfaceKind,
                blueprint_id: ask.blueprintId,
                as_of: ask.asOf,
                resolution_kind: ask.resolutionKind,
                target: ask.target,
                value: ask.value,
                reason_code: ask.reasonCode,
                commentary: ask.commentary,
            }),
        });
    },

    /** Withdraws a resolution, so the next calibration no longer applies it. */
    async withdrawSurfaceResolution(ask: {
        readonly id: string;
        readonly reasonCode: string;
        readonly commentary: string;
    }): Promise<void> {
        await request('/api/surface-resolutions/withdraw', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                id: ask.id,
                reason_code: ask.reasonCode,
                commentary: ask.commentary,
            }),
        });
    },
};
