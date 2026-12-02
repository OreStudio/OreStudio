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
 */

/** The messages a publication row carries, as the store writes them. */
interface RowWithMessages {
    readonly messages: string;
}

/**
 * What a run said, one sentence per message.
 *
 * The log stores the messages as JSON in a text column, so a screen that printed
 * the column would print the encoding. Both the dataset's page and a run's
 * receipt read them here, so the two cannot word the same run differently.
 */
export function messagesOf(row: RowWithMessages): readonly string[] {
    try {
        const parsed = JSON.parse(row.messages) as { severity?: string; text?: string }[];
        if (!Array.isArray(parsed)) return [];
        return parsed
            .filter((one) => typeof one.text === 'string')
            .map((one) => `${one.severity ?? ''}: ${one.text}`.trim());
    } catch {
        return [];
    }
}
