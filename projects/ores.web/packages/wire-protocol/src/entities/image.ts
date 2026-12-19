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
import { decidedResultSchema } from '../operations.js';

/**
 * The rule an upload must satisfy, as the validator that enforces it states
 * it.
 *
 * A picker that states the rule reads it here rather than keeping a copy, so
 * the rule the picker shows is the rule the server applies.
 */
export interface ImageUploadPolicy {
    readonly formats: readonly string[];
    readonly maxSizeBytes: number;
    readonly minWidth: number;
    readonly minHeight: number;
}

/** The upload's answer as the gateway serves it, in the camelCase the browser reads. */
export const imageUploadViewSchema = z.object({
    result: decidedResultSchema,
    imageId: z.string().default(''),
});

export type ImageUploadView = z.infer<typeof imageUploadViewSchema>;

/** The rule as it reaches the picker, in the camelCase the browser reads. */
export const imageUploadPolicyViewSchema = z.object({
    formats: z.array(z.string()).default([]),
    maxSizeBytes: z.int().nonnegative().default(0),
    minWidth: z.int().nonnegative().default(0),
    minHeight: z.int().nonnegative().default(0),
});
