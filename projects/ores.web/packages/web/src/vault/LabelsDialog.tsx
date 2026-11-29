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

import { useState, type ReactNode } from 'react';
import {
    isLabelKey,
    isLabelValue,
    labelSecret,
    MAX_LABELS,
    MAX_LABEL_KEY,
    MAX_LABEL_VALUE,
    type Labels,
} from '../api/vault.js';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Dialog, Field, Notice } from '../ui/Primitives.js';
import { toast } from '../ui/Toasts.js';
import { LabelEditor, labelsOf, rowsOf, type LabelRow } from './Labels.js';

/**
 * The dialog that says what one secret is.
 *
 * It never sees the value: the vault replaces the labels on the row it holds, so
 * a person can say what a key is without being able to read it. The whole set is
 * sent, which is why the dialog opens on the labels the secret carries now: a
 * label taken out of this list leaves the row.
 */
export function LabelsDialog({
    name,
    labels,
    onClose,
    onLabeled,
}: {
    /** The secret being labelled. */
    readonly name: string;
    /** The labels it carries now, which the dialog opens on. */
    readonly labels: Labels;
    readonly onClose: () => void;
    readonly onLabeled: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const [rows, setRows] = useState<readonly LabelRow[]>(rowsOf(labels));
    const [saving, setSaving] = useState(false);
    const [error, setError] = useState<string>();

    /** The sentence the rows break, or nothing when they hold. */
    function problemOf(held: readonly LabelRow[]): string | undefined {
        if (held.length > MAX_LABELS) {
            return t('vault.labels.tooMany', { count: String(MAX_LABELS) });
        }
        for (const row of held) {
            if (!isLabelKey(row.key)) {
                return t('vault.labels.keyInvalid', {
                    key: row.key,
                    length: String(MAX_LABEL_KEY),
                });
            }
            if (!isLabelValue(row.value)) {
                return t('vault.labels.valueInvalid', {
                    key: row.key,
                    length: String(MAX_LABEL_VALUE),
                });
            }
        }
        const keys = held.map((row) => row.key);
        if (new Set(keys).size !== keys.length) {
            return t('vault.labels.duplicate');
        }
        return undefined;
    }

    async function save(): Promise<void> {
        setError(undefined);
        const problem = problemOf(rows);
        if (problem !== undefined) {
            setError(problem);
            return;
        }
        setSaving(true);
        try {
            await labelSecret(name, labelsOf(rows));
            toast(t('vault.labels.labeled', { name }));
            onLabeled();
        } catch (failure) {
            setError(failure instanceof Error ? failure.message : String(failure));
        } finally {
            setSaving(false);
        }
    }

    return (
        <Dialog
            title={t('vault.labels.title')}
            name="vault.secret.labels"
            onClose={onClose}
            footer={
                <>
                    <Button type="button" size="sm" onClick={onClose}>
                        {t('common.cancel')}
                    </Button>
                    <Button
                        type="button"
                        size="sm"
                        variant="primary"
                        icon="save"
                        pending={saving}
                        onClick={() => void save()}
                    >
                        {t('vault.labels.save')}
                    </Button>
                </>
            }
        >
            <div className="space-y-3">
                {error !== undefined && <Notice tone="error">{error}</Notice>}
                <Field label={t('vault.labels.heading')} hint={t('vault.labels.hint')}>
                    <LabelEditor rows={rows} onChange={setRows} />
                </Field>
                <p className="text-xs text-ink-faint">{t('vault.labels.sealed')}</p>
            </div>
        </Dialog>
    );
}
