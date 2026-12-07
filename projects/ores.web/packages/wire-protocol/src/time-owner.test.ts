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

import { readdirSync, readFileSync } from 'node:fs';
import { join, relative } from 'node:path';
import { describe, expect, it } from 'vitest';

/**
 * The spellings a module writes when it states a wire instant or a wire date
 * itself, instead of calling `time.ts`. Each one was found in the tree and
 * removed; this suite keeps them out.
 */
const PRIVATE_SPELLINGS: readonly { readonly name: string; readonly pattern: RegExp }[] = [
    { name: 'a reader that admits the space', pattern: /\.replace\(' ', 'T'\)/ },
    { name: 'a reader of an instant that is not wireMillis', pattern: /Date\.parse\((?!`)/ },
    { name: 'a date writer that is not toWireDate', pattern: /toISOString\(\)\.slice\(0, 10\)/ },
    { name: 'an instant built by hand', pattern: /\}T\$\{|0{6}Z`/ },
];

const PACKAGES = join(import.meta.dirname, '..', '..');

function sources(dir: string): string[] {
    return readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
        const path = join(dir, entry.name);
        if (entry.isDirectory()) {
            return entry.name === 'node_modules' || entry.name === 'dist' ? [] : sources(path);
        }
        return /\.tsx?$/.test(entry.name) && !/\.test\.tsx?$/.test(entry.name) ? [path] : [];
    });
}

describe('the one owner of the wire timestamp', () => {
    const files = readdirSync(PACKAGES)
        .map((name) => join(PACKAGES, name, 'src'))
        .flatMap((src) => {
            try {
                return sources(src);
            } catch {
                return [];
            }
        })
        .filter((path) => !path.endsWith(join('wire-protocol', 'src', 'time.ts')));

    it('reads the sources of every package', () => {
        expect(files.length).toBeGreaterThan(100);
    });

    for (const { name, pattern } of PRIVATE_SPELLINGS) {
        it(`has no module outside time.ts with ${name}`, () => {
            const offenders = files.flatMap((path) =>
                readFileSync(path, 'utf8')
                    .split('\n')
                    .flatMap((line, index) =>
                        pattern.test(line) ? [`${relative(PACKAGES, path)}:${index + 1}`] : [],
                    ),
            );
            expect(offenders).toEqual([]);
        });
    }
});
