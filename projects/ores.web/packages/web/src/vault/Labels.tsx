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

import type { ReactNode } from 'react';
import { MAX_LABELS, type Labels } from '../api/vault.js';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Input, Tag } from '../ui/Primitives.js';

/**
 * One label as it is being typed.
 *
 * A person edits labels as a list of pairs and not as an object, because the key
 * of a pair still being typed is not a key yet: an object cannot hold a row whose
 * key is empty, and the row a person is about to fill would vanish.
 */
export interface LabelRow {
    readonly key: string;
    readonly value: string;
}

/** The rows a set of labels reads as, in the order a person reads them. */
export function rowsOf(labels: Labels): readonly LabelRow[] {
    return Object.keys(labels)
        .sort()
        .map((key) => ({ key, value: labels[key] ?? '' }));
}

/** The labels the rows state, with the pairs whose key is still empty left out. */
export function labelsOf(rows: readonly LabelRow[]): Labels {
    const labels: Record<string, string> = {};
    for (const row of rows) {
        if (row.key !== '') {
            labels[row.key] = row.value;
        }
    }
    return labels;
}

/**
 * What a secret is, as tags beside its name.
 *
 * A label is read as one word: =provider: bloomberg=. Nothing is drawn for a
 * secret with no labels, because a secret that says nothing about itself is not
 * an error and a screen that says "no labels" on every row says it too often.
 */
export function LabelChips({ labels }: { readonly labels: Labels }): ReactNode {
    const pairs = rowsOf(labels);
    if (pairs.length === 0) {
        return null;
    }
    return (
        <span className="flex flex-wrap gap-1">
            {pairs.map((pair) => (
                <Tag key={pair.key} tone="neutral" small>
                    {`${pair.key}: ${pair.value}`}
                </Tag>
            ))}
        </span>
    );
}

/**
 * The pairs a person types, as rows they can add to and take from.
 *
 * The editor holds the rows and states them; what a label may be is the dialog's
 * question, because it is the dialog that answers the vault.
 */
export function LabelEditor({
    rows,
    onChange,
    disabled = false,
}: {
    readonly rows: readonly LabelRow[];
    readonly onChange: (rows: readonly LabelRow[]) => void;
    readonly disabled?: boolean;
}): ReactNode {
    const { t } = useTranslation();

    const replace = (at: number, row: LabelRow): void => {
        onChange(rows.map((held, index) => (index === at ? row : held)));
    };

    return (
        <div className="space-y-2">
            {rows.map((row, at) => (
                <div key={at} className="flex items-start gap-2">
                    <Input
                        aria-label={t('vault.labels.key')}
                        placeholder={t('vault.labels.keyPlaceholder')}
                        value={row.key}
                        disabled={disabled}
                        autoComplete="off"
                        onChange={(event) => replace(at, { ...row, key: event.target.value })}
                    />
                    <Input
                        aria-label={t('vault.labels.value')}
                        placeholder={t('vault.labels.valuePlaceholder')}
                        value={row.value}
                        disabled={disabled}
                        autoComplete="off"
                        onChange={(event) => replace(at, { ...row, value: event.target.value })}
                    />
                    <Button
                        type="button"
                        size="sm"
                        icon="remove"
                        aria-label={t('vault.labels.remove')}
                        disabled={disabled}
                        onClick={() => onChange(rows.filter((_, index) => index !== at))}
                    />
                </div>
            ))}
            <Button
                type="button"
                size="sm"
                icon="add"
                disabled={disabled || rows.length >= MAX_LABELS}
                onClick={() => onChange([...rows, { key: '', value: '' }])}
            >
                {t('vault.labels.add')}
            </Button>
        </div>
    );
}
