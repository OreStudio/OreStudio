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
import { wireTimestampSchema } from './time.js';

/**
 * One app version of the compute catalogue, as the app version page reads it: the
 * build a job pins, the release note stored with it, the packages the wrapper
 * downloads and the other versions of its app.
 *
 * Every read is the entity's own generated read, so the compute service checks the
 * read code and the policy of the tenant. The page writes one field, the release
 * note, through the generated put, which states the version it read.
 */

const text = z.string().default('');

/** One build of the catalogue, a package of it for one platform, and its siblings. */
export const appVersionViewSchema = z.object({
    id: z.string(),
    app_id: z.string(),
    app_name: z.string().nullable(),
    wrapper_version: z.string(),
    engine_version: z.string(),
    min_ram_mb: z.int(),
    release_note: z.string(),
    version: z.int().nonnegative(),
    modified_by: z.string(),
    recorded_at: wireTimestampSchema,
});

export const packageViewSchema = z.object({
    platform_id: z.string(),
    code: z.string(),
    display_name: z.string(),
    is_active: z.boolean(),
    package_uri: z.string(),
    sha256: z.string(),
});

export const siblingVersionViewSchema = z.object({
    id: z.string(),
    engine_version: z.string(),
    wrapper_version: z.string(),
    recorded_at: wireTimestampSchema,
});

/**
 * The app version page: the build with its note, its packages and the other
 * versions of its app, newest first. `may_write` says whether the session may
 * edit the note, so the page withholds the control from every other role.
 */
export const appVersionPageViewSchema = z.object({
    version: appVersionViewSchema,
    packages: z.array(packageViewSchema),
    versions: z.array(siblingVersionViewSchema),
    may_write: z.boolean(),
});
export type AppVersionPageView = z.infer<typeof appVersionPageViewSchema>;

/** The most text a release note holds. */
export const RELEASE_NOTE_MAX = 20000;
