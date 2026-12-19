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

/**
 * One test identity a developer can sign in as.
 *
 * These are ordinary accounts, not impersonation. They exist in the ACME test
 * setup with a shared, well-known password, and a developer signs in as one in
 * exactly the way any other person signs in. The list is a convenience for
 * filling in the form, nothing more.
 */
export const developerAccountSchema = z.object({
    username: z.string().min(1),
    label: z.string().default(''),
    /** What the account is useful for testing, so the list can be scanned. */
    description: z.string().default(''),
});

/** What the browser is told about the environment it is signed in to. */
export const environmentViewSchema = z.object({
    id: z.string(),
    displayName: z.string(),
    description: z.string(),
    nonProduction: z.boolean(),
});
export type EnvironmentView = z.infer<typeof environmentViewSchema>;

/**
 * The site's own state, as the interface needs it.
 *
 * Deliberately small. The browser is told which environment it is talking to
 * and whether the developer surface exists. It is not told the host, the port,
 * the namespace or the certificates, because none of that is any of its
 * business.
 */
export const siteStateSchema = z.object({
    appName: z.string(),
    environment: environmentViewSchema,
    developerTools: z.boolean(),
    /** Test identities, empty unless the developer surface is on. */
    developerAccounts: z.array(developerAccountSchema),
});
export type SiteState = z.infer<typeof siteStateSchema>;
