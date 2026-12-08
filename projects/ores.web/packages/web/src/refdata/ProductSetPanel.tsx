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

import { useState, type ReactNode } from 'react';
import type { RecordRow } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AccessMark } from '../ui/AccessMark.js';
import { Pager, usePaging } from '../ui/Pager.js';
import { Button, Field, Input, Notice, Select, Tag } from '../ui/Primitives.js';
import { Link } from 'react-router';
import { RecordPicker, type Choice } from './RecordPicker.js';
import { refusalWords } from './approvalRefusal.js';
import { NEW_RECORD_REASON, show, type WriteIntent } from './records.js';
import type { RecordStore } from './store.js';

/** One product type the catalogue states: the code a set names, and its name. */
export interface ProductTypeOption {
    readonly code: string;
    readonly name: string;
}

/** What one save changes: the state a level is in, and the rows it adds or drops. */
export interface ProductSetChange {
    readonly restrict: boolean;
    readonly added: readonly string[];
    readonly removed: readonly string[];
}

/** The move a save makes, in the order the server accepts it. */
export interface ProductSetWrite {
    readonly junction: string;
    readonly parentField: string;
    readonly parent: string;
    readonly childField: string;
    readonly reason: WriteIntent;
    readonly change: ProductSetChange;
    /** Whether the level changes between stating a set and stating none. */
    readonly flipsFlag: boolean;
    /** Writes the level's own row with the state the save asks for. */
    readonly writeFlag: () => Promise<void>;
}

/**
 * Saves a set a level states, and the state it is in, in one press.
 *
 * The rows go first and the flag last. A save that states a set adds its rows
 * before the flag names the set, so a refusal at the flag leaves rows no level
 * reads; a save that drops rows has them refused while the old set still stands,
 * so a refusal changes nothing. The rows never run ahead of what the person
 * asked for in the wider direction.
 *
 * The writes are separate calls, and the server holds no transaction across
 * them: a refusal part way through leaves the rows the earlier calls committed.
 * That is why the order is fixed here rather than left to each screen.
 */
export async function writeProductSet(store: RecordStore, write: ProductSetWrite): Promise<void> {
    for (const code of write.change.removed) {
        await store.remove(write.junction, {
            key: { [write.parentField]: write.parent, [write.childField]: code },
            reasonCode: write.reason.reasonCode,
            commentary: write.reason.commentary,
        });
    }
    for (const code of write.change.added) {
        await store.save(write.junction, {
            write: { [write.parentField]: write.parent, [write.childField]: code },
            version: null,
            reasonCode: NEW_RECORD_REASON,
            commentary: '',
        });
    }
    if (write.flipsFlag) {
        await write.writeFlag();
    }
}

/** The set a level states now, read from its rows. */
function setOf(rows: readonly RecordRow[], childField: string): ReadonlySet<string> {
    return new Set(rows.map((row) => show(row[childField])));
}

/**
 * The draft of one set: the rows it now states, the state it is in, and what the
 * person has staged since /Change/ was pressed. Nothing is written until /Save/.
 */
function useStagedSet(
    rows: readonly RecordRow[],
    childField: string,
    restricts: boolean,
    onSave: (change: ProductSetChange) => Promise<void>,
): {
    readonly editing: boolean;
    readonly restrict: boolean;
    readonly draft: ReadonlySet<string>;
    readonly adding: string;
    readonly saving: boolean;
    readonly refusal: string | null;
    readonly changed: boolean;
    readonly start: () => void;
    readonly discard: () => void;
    readonly setRestrict: (restrict: boolean) => void;
    readonly setAdding: (code: string) => void;
    readonly add: (code: string) => void;
    readonly toggle: (code: string) => void;
    readonly save: () => void;
} {
    const held = setOf(rows, childField);
    const [editing, setEditing] = useState(false);
    const [restrict, setRestrictState] = useState(restricts);
    const [draft, setDraft] = useState<ReadonlySet<string>>(new Set(held));
    const [adding, setAdding] = useState('');
    const [saving, setSaving] = useState(false);
    const [refusal, setRefusal] = useState<string | null>(null);

    const start = (): void => {
        setRestrictState(restricts);
        setDraft(setOf(rows, childField));
        setAdding('');
        setRefusal(null);
        setEditing(true);
    };
    const discard = (): void => {
        setEditing(false);
        setRefusal(null);
    };
    const changed =
        restrict !== restricts ||
        [...draft].some((code) => !held.has(code)) ||
        [...held].some((code) => !draft.has(code));

    const save = (): void => {
        setSaving(true);
        setRefusal(null);
        void onSave({
            restrict,
            added: [...draft].filter((code) => !held.has(code)),
            removed: [...held].filter((code) => !draft.has(code)),
        })
            .then(() => setEditing(false))
            .catch((error: unknown) =>
                setRefusal(error instanceof Error ? error.message : String(error)),
            )
            .finally(() => setSaving(false));
    };

    return {
        editing,
        restrict,
        draft,
        adding,
        saving,
        refusal,
        changed,
        start,
        discard,
        // Stating no set leaves the level with no rows, so the draft empties with it.
        setRestrict: (next) => {
            setRestrictState(next);
            if (!next) {
                setDraft(new Set());
                setAdding('');
            }
        },
        setAdding,
        add: (code) => {
            if (code !== '') {
                setDraft((before) => new Set(before).add(code));
            }
            setAdding('');
        },
        toggle: (code) =>
            setDraft((before) => {
                const next = new Set(before);
                if (next.has(code)) {
                    next.delete(code);
                } else {
                    next.add(code);
                }
                return next;
            }),
        save,
    };
}

/** The picker's choices: the types the set does not hold yet, named as the table names them. */
function choicesOf(
    catalogue: readonly ProductTypeOption[],
    draft: ReadonlySet<string>,
): readonly Choice[] {
    return catalogue
        .filter((entry) => !draft.has(entry.code))
        .map((entry) => ({
            value: entry.code,
            label: entry.name === '' ? entry.code : `${entry.name} (${entry.code})`,
        }));
}

/** A table of a set, with the control that takes a row away while it is being changed. */
function SetRows({
    codes,
    nameOf,
    pathOf,
    staged,
}: {
    readonly codes: readonly string[];
    readonly nameOf: (code: string) => string;
    /** Where a type's own page is, when the catalogue has one to open. */
    readonly pathOf?: ((code: string) => string) | undefined;
    readonly staged: ReturnType<typeof useStagedSet>;
}): ReactNode {
    const { t } = useTranslation();
    const [query, setQuery] = useState('');
    const paged = usePaging(codes, 15, query, (code) => `${code} ${nameOf(code)}`);
    return (
        <div className="rounded-md border border-line">
            <div className="border-b border-line p-2">
                <Input
                    type="search"
                    value={query}
                    onChange={(event) => setQuery(event.target.value)}
                    placeholder={t('refdata.records.search')}
                    aria-label={t('refdata.records.productSet.productType')}
                />
            </div>
            <div className="overflow-x-auto">
                <table className="w-full text-left text-sm">
                    <thead>
                        <tr className="border-b border-line text-xs text-ink-muted">
                            <th className="px-4 py-2 font-medium">
                                {t('refdata.records.productSet.productType')}
                            </th>
                            <th className="px-4 py-2 font-medium">
                                {t('refdata.records.productSet.name')}
                            </th>
                            <th className="px-4 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {paged.page.map((code) => (
                            <tr key={code} className="border-b border-line-subtle last:border-b-0">
                                <td className="px-4 py-2 font-mono text-xs text-ink-muted">
                                    {code}
                                </td>
                                <td className="px-4 py-2">
                                    {pathOf === undefined ? (
                                        nameOf(code)
                                    ) : (
                                        <Link to={pathOf(code)} className="hover:underline">
                                            {nameOf(code)}
                                        </Link>
                                    )}
                                </td>
                                <td className="px-4 py-1.5 text-right whitespace-nowrap">
                                    {staged.editing && (
                                        <Button
                                            size="sm"
                                            variant="ghost"
                                            icon="remove"
                                            onClick={() => staged.toggle(code)}
                                        >
                                            {t('refdata.records.productSet.remove')}
                                        </Button>
                                    )}
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            </div>
            {paged.total === 0 && (
                <p className="px-4 py-2 text-sm text-ink-muted">{t('refdata.records.noMatch')}</p>
            )}
            {paged.total > 0 && (
                <Pager
                    offset={paged.offset}
                    shown={paged.shown}
                    total={paged.total}
                    pageSize={15}
                    showing={t('refdata.records.productSet.showing', {
                        first: String(paged.offset + 1),
                        last: String(paged.offset + paged.shown),
                        total: String(paged.total),
                    })}
                    onMove={paged.move}
                />
            )}
        </div>
    );
}

/** The controls a set's panel shares: the state it is in, the picker, and the footer. */
function SetEditor({
    words,
    staged,
    choices,
    picker = true,
    children,
}: {
    /** The two states, as the read line and the select both say them. */
    readonly words: { readonly all: string; readonly set: string };
    readonly staged: ReturnType<typeof useStagedSet>;
    readonly choices: readonly Choice[];
    /** Whether the set is added to through a picker, or only from the rows drawn. */
    readonly picker?: boolean;
    readonly children: ReactNode;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-3">
            <Field label={t('refdata.records.productSet.state')}>
                <Select
                    value={staged.restrict ? 'set' : 'all'}
                    onChange={(event) => staged.setRestrict(event.target.value === 'set')}
                >
                    <option value="all">{words.all}</option>
                    <option value="set">{words.set}</option>
                </Select>
            </Field>
            {children}
            {staged.restrict && picker && (
                <div className="flex gap-2">
                    <div className="flex-1">
                        <RecordPicker
                            value={staged.adding}
                            choices={choices}
                            onChange={(code) => staged.setAdding(code)}
                            placeholder={t('refdata.records.productSet.choose')}
                            label={t('refdata.records.productSet.choose')}
                        />
                    </div>
                    <Button
                        size="sm"
                        icon="add"
                        disabled={staged.adding === ''}
                        onClick={() => staged.add(staged.adding)}
                    >
                        {t('refdata.records.productSet.add')}
                    </Button>
                </div>
            )}
            {staged.refusal !== null && (
                <Notice tone="error">
                    {t('refdata.records.productSet.cannotSave')} {refusalWords(staged.refusal, t)}
                </Notice>
            )}
            <div className="flex justify-end gap-2">
                <Button variant="ghost" onClick={staged.discard} disabled={staged.saving}>
                    {t('refdata.records.productSet.discard')}
                </Button>
                <Button
                    variant="primary"
                    pending={staged.saving}
                    disabled={!staged.changed}
                    onClick={staged.save}
                >
                    {t('refdata.records.productSet.save')}
                </Button>
            </div>
        </div>
    );
}

/** The panel's header: the title, and the control that opens the set to change. */
function PanelHeader({
    title,
    staged,
    mayWrite,
}: {
    readonly title: string;
    readonly staged: ReturnType<typeof useStagedSet>;
    readonly mayWrite: boolean;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <header className="flex items-center justify-between gap-3 border-b border-line px-4 py-2">
            <h3 className="text-sm font-medium">{title}</h3>
            {!mayWrite && <AccessMark canWrite={false} />}
            {mayWrite && !staged.editing && (
                <Button size="sm" variant="ghost" onClick={staged.start}>
                    {t('refdata.records.productSet.change')}
                </Button>
            )}
        </header>
    );
}

/**
 * The set a level states, such as the product types a party permits.
 *
 * The level is in one of two states: it states no set and permits every product
 * type the catalogue holds, or it states a set, which may be empty and then
 * permits nothing. The two are drawn in different words because the same absence
 * of rows means "all" in one and "none" in the other.
 *
 * The set is staged: /Change/ opens it, /Add/ and /Remove/ change the draft, and
 * /Save/ writes the rows and the state together. That is why this is not the
 * links panel, which writes each link as it is added.
 */
export function ProductSetPanel({
    title,
    lead,
    catalogue,
    rows,
    childField,
    restricts,
    mayWrite,
    words,
    empty,
    hint,
    pathOf,
    onSave,
}: {
    readonly title: string;
    readonly lead?: string | undefined;
    readonly catalogue: readonly ProductTypeOption[];
    readonly rows: readonly RecordRow[];
    readonly childField: string;
    readonly restricts: boolean;
    readonly mayWrite: boolean;
    /** The two states, as the read line and the select both say them. */
    readonly words: { readonly all: string; readonly set: string };
    /** What a stated set with no rows says, which is not what an unstated one says. */
    readonly empty: string;
    /** What the panel says of the set below it, in the state it is in. */
    readonly hint: string;
    /** Where a type's own page is, when the catalogue has one to open. */
    readonly pathOf?: ((code: string) => string) | undefined;
    readonly onSave: (change: ProductSetChange) => Promise<void>;
}): ReactNode {
    const staged = useStagedSet(rows, childField, restricts, onSave);
    const nameOf = (code: string): string =>
        catalogue.find((entry) => entry.code === code)?.name ?? code;
    const held = [...setOf(rows, childField)].sort();
    const drafted = [...staged.draft].sort();
    const choices = choicesOf(catalogue, staged.draft);

    return (
        <section className="rounded-md border border-line">
            <PanelHeader title={title} staged={staged} mayWrite={mayWrite} />
            <div className="space-y-3 px-4 py-3">
                {lead !== undefined && <p className="text-sm text-ink-muted">{lead}</p>}
                {staged.editing ? (
                    <SetEditor words={words} staged={staged} choices={choices}>
                        {staged.restrict &&
                            (drafted.length === 0 ? (
                                <p className="text-sm text-ink-muted">{empty}</p>
                            ) : (
                                <SetRows
                                    codes={drafted}
                                    nameOf={nameOf}
                                    pathOf={pathOf}
                                    staged={staged}
                                />
                            ))}
                    </SetEditor>
                ) : (
                    <>
                        <p className="text-sm font-medium">{restricts ? words.set : words.all}</p>
                        {restricts &&
                            (held.length === 0 ? (
                                <p className="text-sm text-ink-muted">{empty}</p>
                            ) : (
                                <SetRows
                                    codes={held}
                                    nameOf={nameOf}
                                    pathOf={pathOf}
                                    staged={staged}
                                />
                            ))}
                        <p className="text-xs text-ink-muted">{hint}</p>
                    </>
                )}
            </div>
        </section>
    );
}

/**
 * A set one level narrows out of the set above it, such as the product types a
 * book carries out of what its desk permits.
 *
 * The table lists the parent's set and marks each type the level carries. The
 * picker offers the same list, so a type the parent does not permit cannot be
 * added here by choosing it: a wider set is refused by the database and named
 * under the panel. A parent that states no set is drawn as the whole catalogue.
 */
export function ProductSubsetPanel({
    title,
    lead,
    catalogue,
    rows,
    childField,
    restricts,
    permitted,
    headers,
    mayWrite,
    words,
    empty,
    hint,
    pathOf,
    onSave,
}: {
    readonly title: string;
    readonly lead?: string | undefined;
    readonly catalogue: readonly ProductTypeOption[];
    readonly rows: readonly RecordRow[];
    readonly childField: string;
    readonly restricts: boolean;
    /** The parent's set; null means it states none, so every type is permitted. */
    readonly permitted: readonly string[] | null;
    /** The two columns the level's own set is drawn against. */
    readonly headers: { readonly permitted: string; readonly carried: string };
    /** Where a type's own page is, when the catalogue has one to open. */
    readonly pathOf?: ((code: string) => string) | undefined;
    readonly mayWrite: boolean;
    readonly words: { readonly all: string; readonly set: string };
    readonly empty: string;
    readonly hint: string;
    readonly onSave: (change: ProductSetChange) => Promise<void>;
}): ReactNode {
    const { t } = useTranslation();
    const staged = useStagedSet(rows, childField, restricts, onSave);
    const nameOf = (code: string): string =>
        catalogue.find((entry) => entry.code === code)?.name ?? code;
    const permittedCodes =
        permitted === null ? catalogue.map((entry) => entry.code) : [...permitted];
    const [query, setQuery] = useState('');
    const paged = usePaging(permittedCodes, 15, query, (code) => `${code} ${nameOf(code)}`);
    const carried = staged.editing ? staged.draft : setOf(rows, childField);
    const choices = choicesOf(
        catalogue.filter((entry) => permittedCodes.includes(entry.code)),
        staged.draft,
    );

    const table = (
        <div className="rounded-md border border-line">
            <div className="border-b border-line p-2">
                <Input
                    type="search"
                    value={query}
                    onChange={(event) => setQuery(event.target.value)}
                    placeholder={t('refdata.records.search')}
                    aria-label={t('refdata.records.productSet.productType')}
                />
            </div>
            <div className="overflow-x-auto">
                <table className="w-full text-left text-sm">
                    <thead>
                        <tr className="border-b border-line text-xs text-ink-muted">
                            <th className="px-4 py-2 font-medium">
                                {t('refdata.records.productSet.productType')}
                            </th>
                            <th className="px-4 py-2 font-medium">
                                {t('refdata.records.productSet.name')}
                            </th>
                            <th className="px-4 py-2 font-medium">{headers.permitted}</th>
                            <th className="px-4 py-2 font-medium">{headers.carried}</th>
                            <th className="px-4 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {paged.page.map((code) => {
                            const holds = carried.has(code);
                            return (
                                <tr
                                    key={code}
                                    className="border-b border-line-subtle last:border-b-0"
                                >
                                    <td className="px-4 py-2 font-mono text-xs text-ink-muted">
                                        {code}
                                    </td>
                                    <td className="px-4 py-2">
                                        {pathOf === undefined ? (
                                            nameOf(code)
                                        ) : (
                                            <Link to={pathOf(code)} className="hover:underline">
                                                {nameOf(code)}
                                            </Link>
                                        )}
                                    </td>
                                    <td className="px-4 py-2 text-xs text-ink-muted">
                                        {t('refdata.records.productSet.yes')}
                                    </td>
                                    <td className="px-4 py-2">
                                        {holds ? (
                                            <Tag tone="up">
                                                {t('refdata.records.productSet.yes')}
                                            </Tag>
                                        ) : (
                                            <span className="text-ink-faint">—</span>
                                        )}
                                    </td>
                                    <td className="px-4 py-1.5 text-right whitespace-nowrap">
                                        {staged.editing && (
                                            <Button
                                                size="sm"
                                                variant="ghost"
                                                icon={holds ? 'remove' : 'add'}
                                                onClick={() => staged.toggle(code)}
                                            >
                                                {holds
                                                    ? t('refdata.records.productSet.remove')
                                                    : t('refdata.records.productSet.add')}
                                            </Button>
                                        )}
                                    </td>
                                </tr>
                            );
                        })}
                    </tbody>
                </table>
            </div>
            {paged.total === 0 && (
                <p className="px-4 py-2 text-sm text-ink-muted">{t('refdata.records.noMatch')}</p>
            )}
            {paged.total > 0 && (
                <Pager
                    offset={paged.offset}
                    shown={paged.shown}
                    total={paged.total}
                    pageSize={15}
                    showing={t('refdata.records.productSet.showing', {
                        first: String(paged.offset + 1),
                        last: String(paged.offset + paged.shown),
                        total: String(paged.total),
                    })}
                    onMove={paged.move}
                />
            )}
        </div>
    );

    return (
        <section className="rounded-md border border-line">
            <PanelHeader title={title} staged={staged} mayWrite={mayWrite} />
            <div className="space-y-3 px-4 py-3">
                {lead !== undefined && <p className="text-sm text-ink-muted">{lead}</p>}
                {permittedCodes.length === 0 ? (
                    <p className="text-sm text-ink-muted">{empty}</p>
                ) : staged.editing ? (
                    <SetEditor words={words} staged={staged} choices={choices} picker={false}>
                        {table}
                    </SetEditor>
                ) : (
                    <>
                        <p className="text-sm font-medium">{restricts ? words.set : words.all}</p>
                        {table}
                        <p className="text-xs text-ink-muted">{hint}</p>
                    </>
                )}
            </div>
        </section>
    );
}
