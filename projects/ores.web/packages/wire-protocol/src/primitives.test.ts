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

import { describe, expect, it } from 'vitest';
import { uuid } from './primitives.js';

describe('uuid', () => {
    it('accepts the canonical lowercase form', () => {
        expect(uuid('aef9c708-6d94-4d63-b315-0d6402cc5b46')).toBe(
            'aef9c708-6d94-4d63-b315-0d6402cc5b46',
        );
    });

    it('rejects an uppercase form the server never writes', () => {
        expect(() => uuid('AEF9C708-6D94-4D63-B315-0D6402CC5B46')).toThrow(TypeError);
    });

    it('rejects a truncated value', () => {
        expect(() => uuid('aef9c708-6d94-4d63-b315')).toThrow(TypeError);
    });

    it('throws a TypeError when branding invalid input', () => {
        expect(() => uuid('nope')).toThrow(TypeError);
    });
});
