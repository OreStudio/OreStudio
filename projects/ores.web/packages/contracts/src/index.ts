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

/**
 * `@ores/contracts` holds the HTTP shapes the BFF serves.
 *
 * The BFF and the browser both import this package. A shape that is not here is
 * the BFF's alone, and the browser parses it with `@ores/wire-protocol/browser`.
 * Sharing one schema for all of them is the intent.
 *
 * It carries no Node dependency, so the browser can load it when the split is
 * finished. The one package it depends on is `@ores/wire-protocol`, and only
 * through its `time` entry point, which imports nothing but Zod: an instant is
 * spelled the same way on the NATS bus and over HTTP, so both packages read the
 * one owner of that spelling rather than keeping a tolerant copy each.
 */
export * from './site.js';
export * from './session.js';
export * from './ids.js';
export * from './curves.js';
export * from './oresmd.js';
export * from './series.js';
export * from './permissions.js';
