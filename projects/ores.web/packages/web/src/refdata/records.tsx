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

import { AccessMark } from '../ui/AccessMark.js';
import { Phrase, PersonRef, slot } from '../access/PersonRef.js';
import {
    useMutation,
    useQuery,
    useQueryClient,
    type QueryClient,
    type QueryKey,
} from '@tanstack/react-query';
import { Fragment, useState, type KeyboardEvent, type MouseEvent, type ReactNode } from 'react';
import { Link, useNavigate } from 'react-router';
import type { HistoryVersion } from '@ores/wire-protocol/browser';
import { api, type RecordRow } from '../api/client.js';
import { ApiFailure } from '../api/transport.js';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Dialog, Field, Input, Notice, PageHeader, Select } from '../ui/Primitives.js';
import { CronField, CronValue } from '../ui/CronField.js';
import { cronValid } from '../ui/cron.js';
import { RelativeTime } from '../ui/Time.js';
import { Tooltip } from '../ui/Tooltip.js';
import { useTabs } from '../ui/Tabs.js';
import { Flag, FlagOf, useFlags, type FlagSource } from '../images/flags.js';
import { ImageField } from '../images/ImageChooser.js';
import { imageUrl } from '../ui/Images.js';
import { RecordPicker, type Choice } from './RecordPicker.js';
import { fieldValue } from './HistoryPanel.js';
import { RecordTimeline } from './RecordTimeline.js';
import { RefreshButton } from '../ui/RefreshButton.js';
import type { LoadState } from '../events/useEntityChanges.js';
import {
    Crumbs,
    ProposalNote,
    ReasonFields,
    RowLabel,
    classificationsPath,
    useLabelCatalogue,
    useReason,
} from './shared.js';
import { refdataStore, useRecordStore, type RecordStore, type WriteIntent } from './store.js';

export type { WriteIntent } from './store.js';

/** The reason a new row is written with; no other reason applies to a new record. */
export const NEW_RECORD_REASON = 'system.new_record';

/** The reason a link is taken away with: it removes nothing but the link. */
const UNLINK_REASON = 'common.rectification';

/**
 * How one field of a record is edited and shown.
 *
 * A picker reads its choices from a classification list or another record
 * resource. A fixed field is the record's key: it is entered once and never
 * corrected. An optional field writes null when it is left empty; a blank
 * field writes an empty string. A field with `when` is asked for only while
 * the form's values meet it, and writes null otherwise.
 */
export type FieldKind =
    | { readonly kind: 'text'; readonly max?: number }
    | { readonly kind: 'int'; readonly min?: number; readonly max?: number }
    | {
          readonly kind: 'decimal';
          readonly positive?: boolean;
          readonly below?: number;
          readonly above?: number;
          readonly min?: number;
          readonly max?: number;
      }
    | { readonly kind: 'bool' }
    | { readonly kind: 'image' }
    | { readonly kind: 'date' }
    | { readonly kind: 'cron' }
    | { readonly kind: 'choice'; readonly options: readonly string[]; readonly numeric?: boolean }
    | { readonly kind: 'classification'; readonly list: string }
    | {
          readonly kind: 'record';
          readonly resource: string;
          readonly value: string;
          readonly label: string;
          /** Where the choices are read; reference data unless it says otherwise. */
          readonly store?: RecordStore;
          /** Fields a record must hold to be offered, such as the kind of a contributor row. */
          readonly where?: Readonly<Record<string, string>>;
      }
    /**
     * A picker over a list the screen supplies, such as the tenor ladder or the
     * blueprints one currency funds. The chosen value is the code the list
     * gives, so a field naming a record of a kind the registry does not carry
     * still reads as the standard picker (RS-WRITE-06).
     */
    | { readonly kind: 'pick'; readonly choices: readonly Choice[] };

export interface FieldSpec {
    readonly field: string;
    readonly history: string;
    readonly kind: FieldKind;
    readonly fixed?: boolean;
    readonly optional?: boolean;
    readonly blank?: boolean;
    /** The field holds a code of this source, drawn with its flag. */
    readonly flag?: FlagSource;
    readonly when?: (values: FieldValues) => boolean;
    /**
     * The key of the field's label, when the common one does not fit: a party's
     * picture is its logo, where a currency's is its flag.
     */
    readonly labelKey?: string;
    /** Where a record named by this field is opened, so its name on a page is a link. */
    readonly pathOf?: (value: string) => string;
    /**
     * The words that explain the field, shown under it. A choice is explained
     * by its option: the key names a block with one entry for each.
     */
    readonly help?: string;
    /**
     * What the field's value means, for a reader who does not know the system.
     * It is drawn under the value on the page and under the field in the form,
     * and it replaces the common words about a fixed field. A field with a
     * vocabulary lists its values, and the key names a block with one entry for
     * each and an `other` for a value the list lacks.
     */
    readonly means?: { readonly key: string; readonly values?: readonly string[] };
    /**
     * The key of the titled section the field stands in, for a kind with many
     * fields (RS-WRITE-09). Fields of one group stand together, in the field
     * table's order; a form whose fields declare no group has no sections.
     */
    readonly group?: string;
}

/** The words that say what a field's value means, when the field has them. */
export function meaningOf(
    t: (key: string) => string,
    spec: FieldSpec,
    value: string,
): string | undefined {
    if (spec.means === undefined) {
        return undefined;
    }
    const { key, values } = spec.means;
    if (values === undefined) {
        return t(key);
    }
    return t(`${key}.${values.includes(value) ? value : 'other'}`);
}

function asked(spec: FieldSpec, values: FieldValues): boolean {
    return spec.when === undefined || spec.when(values);
}

export type FieldValues = Readonly<Record<string, string>>;

/** The label of a field: the one the screen names for it, else the common one. */
export function labelOf(t: (key: string) => string, spec: FieldSpec): string {
    return t(spec.labelKey ?? `refdata.fields.${spec.field}`);
}

/** A field's value as text; an absent value is empty. */
export function show(value: unknown): string {
    return value === null || value === undefined ? '' : String(value);
}

/** The form's values for a row, or blank values for a new one. */
export function valuesOf(specs: readonly FieldSpec[], row: RecordRow | undefined): FieldValues {
    return Object.fromEntries(specs.map((spec) => [spec.field, show(row?.[spec.field])]));
}

/** The values an older version held, read by the names the server's history mapper gives them. */
export function valuesFromHistory(
    specs: readonly FieldSpec[],
    version: HistoryVersion,
): FieldValues {
    return Object.fromEntries(specs.map((spec) => [spec.field, fieldValue(version, spec.history)]));
}

/** One field a revert would change: what it holds now, and what it would hold. */
export interface RevertChange {
    readonly label: string;
    readonly from: string;
    readonly to: string;
}

/** The fields whose value differs between the record as it stands and an older version. */
export function revertChanges(
    t: (key: string) => string,
    specs: readonly FieldSpec[],
    row: RecordRow,
    version: HistoryVersion,
): readonly RevertChange[] {
    const now = valuesOf(specs, row);
    const then = valuesFromHistory(specs, version);
    return specs
        .filter((spec) => (now[spec.field] ?? '') !== (then[spec.field] ?? ''))
        .map((spec) => ({
            label: labelOf(t, spec),
            from: now[spec.field] ?? '',
            to: then[spec.field] ?? '',
        }));
}

/** A write from the form's values, typed as the server expects each field. */
export function writeOf(specs: readonly FieldSpec[], values: FieldValues): Record<string, unknown> {
    const write: Record<string, unknown> = {};
    for (const spec of specs) {
        const raw = (values[spec.field] ?? '').trim();
        if (!asked(spec, values) || (raw === '' && spec.optional === true)) {
            write[spec.field] = null;
            continue;
        }
        switch (spec.kind.kind) {
            case 'int':
                write[spec.field] = Number.parseInt(raw, 10);
                break;
            case 'choice':
                write[spec.field] = spec.kind.numeric === true ? Number.parseInt(raw, 10) : raw;
                break;
            case 'decimal':
                write[spec.field] = Number.parseFloat(raw);
                break;
            case 'bool':
                write[spec.field] = raw === 'true';
                break;
            default:
                write[spec.field] = raw;
        }
    }
    return write;
}

/**
 * The fields a write carries over from the row unchanged: fields the server
 * requires but the form does not edit, such as an image. A new row has none.
 */
function kept(
    keep: readonly string[] | undefined,
    row: RecordRow | undefined,
): Record<string, unknown> {
    return Object.fromEntries((keep ?? []).map((field) => [field, row?.[field] ?? null]));
}

/**
 * Marks what a write made out of date, and reads none of it again.
 *
 * A screen never reloads under the person, and a save is no exception: the
 * save's own change event turns Refresh gold, and the person reads again when
 * they choose. A read nobody is showing is stale all the same, so the screen
 * that shows it next reads it fresh.
 */
export function markStale(queries: QueryClient, keys: readonly QueryKey[]): void {
    for (const queryKey of keys) {
        void queries.invalidateQueries({ queryKey, refetchType: 'none' });
    }
}

/** The tabs of a record's page, titled from the record screens' words. */
export function useRecordTabs({
    label,
    tabs,
    keep = {},
}: {
    readonly label: string;
    readonly tabs: readonly string[];
    /** The address parameters the page needs on every tab, such as the party it reads under. */
    readonly keep?: Readonly<Record<string, string>>;
}): { readonly tab: string; readonly bar: ReactNode } {
    const { t } = useTranslation();
    return useTabs({
        label,
        tabs,
        keep,
        titleOf: (tab) => t(`refdata.records.tabs.${tab}`),
    });
}

/** The resources of the store in context, with what each searches, sorts and needs. */
export function useRegistry() {
    const store = useRecordStore();
    return useQuery({ queryKey: ['registry', store.name], queryFn: store.registry });
}

/** One record, named by its key; the page of a record reads only that record. */
export function useRecord(resource: string, key: string) {
    const store = useRecordStore();
    return useQuery({
        queryKey: ['records', resource, 'key', key],
        queryFn: () => store.record(resource, key),
        retry: false,
    });
}

export function useRecords(resource: string, parent?: string) {
    const store = useRecordStore();
    return useQuery({
        queryKey: parent === undefined ? ['records', resource] : ['records', resource, parent],
        queryFn: () => store.records(resource, parent),
    });
}

/**
 * Whether the signed-in person may write and remove rows of one resource.
 * The server checks each write again; this only decides what a screen offers.
 */
export function useRecordPermissions(resource: string): {
    readonly write: boolean;
    readonly remove: boolean;
} {
    const store = useRecordStore();
    const registry = useRegistry();
    const access = useQuery({ queryKey: ['my-access'], queryFn: api.myAccess });
    const entry = registry.data?.find((candidate) => candidate.key === resource);
    const codes = new Set((access.data?.roles ?? []).flatMap((role) => role.permissionCodes));
    const holds = (code: string): boolean =>
        codes.has('*') || codes.has(`${store.name}::*`) || codes.has(code);
    if (entry === undefined || !entry.writable) {
        return { write: false, remove: false };
    }
    return { write: holds(entry.writePermission), remove: holds(entry.deletePermission) };
}

/**
 * Whether the signed-in person may read the rows of a resource.
 *
 * It answers false until the registry and the person's roles are read, so a
 * tab or a panel that needs the read is drawn once it is known and never
 * drawn and then taken away.
 */
export function useMayRead(): (resource: string) => boolean {
    const store = useRecordStore();
    const registry = useRegistry();
    const access = useQuery({ queryKey: ['my-access'], queryFn: api.myAccess });
    const codes = new Set((access.data?.roles ?? []).flatMap((role) => role.permissionCodes));
    return (resource) => {
        const entry = registry.data?.find((candidate) => candidate.key === resource);
        if (entry?.events === undefined) {
            return false;
        }
        return (
            codes.has('*') ||
            codes.has(`${store.name}::*`) ||
            codes.has(`${store.name}::${entry.events.entity}:read`)
        );
    };
}

/** A record named by an identifier rather than a code; the identifier is never shown. */
const UUID = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i;

/** The records a picker offers: those holding every field value its `where` names. */
export function offeredRecords(
    rows: readonly RecordRow[],
    where: Readonly<Record<string, string>> = {},
): readonly RecordRow[] {
    const wanted = Object.entries(where);
    return rows.filter((row) => wanted.every(([field, value]) => show(row[field]) === value));
}

/** The choices of a picker: code and the words to show for it. */
function useChoices(kind: FieldKind, flag?: FlagSource): readonly Choice[] {
    const flags = useFlags();
    const classification = useQuery({
        queryKey: ['classifications', kind.kind === 'classification' ? kind.list : ''],
        queryFn: () => api.classificationRows(kind.kind === 'classification' ? kind.list : ''),
        enabled: kind.kind === 'classification',
    });
    const records = useQuery({
        queryKey: ['records', kind.kind === 'record' ? kind.resource : ''],
        queryFn: () =>
            kind.kind === 'record' ? (kind.store ?? refdataStore).records(kind.resource) : [],
        enabled: kind.kind === 'record',
    });
    if (kind.kind === 'pick') {
        return kind.choices;
    }
    if (kind.kind === 'classification') {
        return (classification.data ?? []).map((row) => ({
            value: row.code,
            label: row.name === '' ? row.code : `${row.name} (${row.code})`,
        }));
    }
    if (kind.kind === 'record') {
        return offeredRecords(records.data ?? [], kind.where).map((row) => {
            const value = show(row[kind.value]);
            return {
                value,
                label: UUID.test(value)
                    ? show(row[kind.label])
                    : `${show(row[kind.label])} (${value})`,
                image: flag === undefined || flag === 'pair' ? null : flags.flag(flag, value),
            };
        });
    }
    return [];
}

export function FieldInput({
    spec,
    value,
    disabled,
    onChange,
    error,
    onBlur,
}: {
    readonly spec: FieldSpec;
    readonly value: string;
    readonly disabled: boolean;
    readonly onChange: (value: string) => void;
    readonly error?: string | undefined;
    readonly onBlur?: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const choices = useChoices(spec.kind, spec.flag);
    const label = labelOf(t, spec);
    const meaning = meaningOf(t, spec, value);
    const help =
        meaning !== undefined && spec.help === undefined
            ? { hint: meaning }
            : spec.help === undefined
              ? disabled && spec.fixed === true
                  ? { hint: t('refdata.records.fixedHint') }
                  : { hint: '' }
              : {
                    hint:
                        spec.kind.kind === 'choice'
                            ? value === ''
                                ? ''
                                : t(`${spec.help}.${value}`)
                            : t(spec.help),
                };
    if (spec.kind.kind === 'image') {
        return <ImageField label={label} imageId={value} disabled={disabled} onChange={onChange} />;
    }
    if (spec.kind.kind === 'record') {
        return (
            <Field label={label} {...help} {...(error === undefined ? {} : { error })}>
                <RecordPicker
                    value={value}
                    choices={choices}
                    onChange={onChange}
                    disabled={disabled}
                    optional={spec.optional === true}
                    placeholder={t('refdata.records.linkChoose')}
                    label={label}
                    onBlur={onBlur}
                />
            </Field>
        );
    }
    if (spec.kind.kind === 'pick') {
        return (
            <Field label={label} {...help} {...(error === undefined ? {} : { error })}>
                <RecordPicker
                    value={value}
                    choices={choices}
                    onChange={onChange}
                    disabled={disabled}
                    optional={spec.optional === true}
                    placeholder={t('refdata.records.linkChoose')}
                    label={label}
                    onBlur={onBlur}
                />
            </Field>
        );
    }
    if (spec.kind.kind === 'classification') {
        return (
            <Field label={label} {...help} {...(error === undefined ? {} : { error })}>
                <Select
                    value={value}
                    disabled={disabled}
                    onBlur={onBlur}
                    onChange={(event) => onChange(event.target.value)}
                >
                    {(spec.optional === true || value === '') && <option value="">—</option>}
                    {value !== '' && !choices.some((choice) => choice.value === value) && (
                        <option value={value}>{value}</option>
                    )}
                    {choices.map((choice) => (
                        <option key={choice.value} value={choice.value}>
                            {choice.label}
                        </option>
                    ))}
                </Select>
            </Field>
        );
    }
    if (spec.kind.kind === 'choice') {
        return (
            <Field label={label} {...help}>
                <Select
                    value={value}
                    disabled={disabled}
                    onChange={(event) => onChange(event.target.value)}
                >
                    {(spec.optional === true || value === '') && <option value="">—</option>}
                    {spec.kind.options.map((option) => (
                        <option key={option} value={option}>
                            {t(`refdata.choices.${spec.field}.${option}`)}
                        </option>
                    ))}
                </Select>
            </Field>
        );
    }
    if (spec.kind.kind === 'cron') {
        return (
            <CronField
                label={label}
                value={value}
                disabled={disabled}
                onBlur={onBlur}
                onChange={onChange}
                hint={help.hint}
                error={error}
            />
        );
    }
    if (spec.kind.kind === 'bool') {
        return (
            <Field label={label} {...help} {...(error === undefined ? {} : { error })}>
                <Select
                    value={value}
                    disabled={disabled}
                    onBlur={onBlur}
                    onChange={(event) => onChange(event.target.value)}
                >
                    {spec.optional === true && <option value="">—</option>}
                    <option value="true">{t('refdata.records.yes')}</option>
                    <option value="false">{t('refdata.records.no')}</option>
                </Select>
            </Field>
        );
    }
    const numeric = spec.kind.kind === 'int' || spec.kind.kind === 'decimal';
    return (
        <Field label={label} {...help} {...(error === undefined ? {} : { error })}>
            <Input
                value={value}
                disabled={disabled}
                onBlur={onBlur}
                type={spec.kind.kind === 'date' ? 'date' : undefined}
                inputMode={numeric ? 'decimal' : undefined}
                maxLength={spec.kind.kind === 'text' ? (spec.kind.max ?? 2000) : 40}
                onChange={(event) => onChange(event.target.value)}
            />
        </Field>
    );
}

/**
 * The values a form refuses: a required field left empty, or a number that is
 * not one or is out of its range. A field the form does not ask for is never refused.
 */
export function invalidFields(specs: readonly FieldSpec[], values: FieldValues): readonly string[] {
    return specs
        .filter((spec) => {
            if (!asked(spec, values)) {
                return false;
            }
            const raw = (values[spec.field] ?? '').trim();
            if (raw === '') {
                return spec.optional !== true && spec.blank !== true;
            }
            if (spec.kind.kind === 'int') {
                const number = Number.parseInt(raw, 10);
                return (
                    !/^-?[0-9]+$/.test(raw) ||
                    number < (spec.kind.min ?? Number.MIN_SAFE_INTEGER) ||
                    number > (spec.kind.max ?? Number.MAX_SAFE_INTEGER)
                );
            }
            if (spec.kind.kind === 'cron') {
                return !cronValid(raw);
            }
            if (spec.kind.kind === 'decimal') {
                const number = Number(raw);
                return (
                    !Number.isFinite(number) ||
                    (spec.kind.positive === true && number <= 0) ||
                    (spec.kind.below !== undefined && number >= spec.kind.below) ||
                    (spec.kind.above !== undefined && number <= spec.kind.above) ||
                    (spec.kind.min !== undefined && number < spec.kind.min) ||
                    (spec.kind.max !== undefined && number > spec.kind.max)
                );
            }
            return false;
        })
        .map((spec) => spec.field);
}

/**
 * Asks before a form with changes closes, as the record screen standard
 * requires. `close` asks once; the footer then offers to keep editing or to
 * close anyway.
 */
export function useCloseGuard(
    dirty: boolean,
    onClose: () => void,
): { readonly leaving: boolean; readonly close: () => void; readonly stay: () => void } {
    const [leaving, setLeaving] = useState(false);
    return {
        leaving,
        close: () => (dirty && !leaving ? setLeaving(true) : onClose()),
        stay: () => setLeaving(false),
    };
}

/** The footer a form shows while it asks whether to close with unsaved changes. */
export function LeavingFooter({
    onStay,
    onLeave,
}: {
    readonly onStay: () => void;
    readonly onLeave: () => void;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <>
            <Button variant="ghost" onClick={onStay}>
                {t('refdata.records.keepEditing')}
            </Button>
            <Button variant="danger" icon="cancel" onClick={onLeave}>
                {t('refdata.records.closeAnyway')}
            </Button>
        </>
    );
}

/**
 * Adds a record, or corrects one against the version read.
 *
 * A new record needs no reason chosen; it is written as a new record. A
 * correction needs one, and some reasons need a commentary too. `given`
 * holds the fields the screen sets rather than the person, such as the parent
 * a row belongs to; `initial` fills a new row's form. `after` runs once the
 * record is written, for a write that belongs with it. `complete` fills the
 * fields that follow from the others, such as a key derived from two codes;
 * `check` names the rules across fields the form breaks, and Save waits on them.
 */
export function RecordDialog({
    title,
    resource,
    specs,
    row,
    keep,
    given,
    initial,
    onClose,
    onSaved,
    after,
    complete,
    check,
    note,
    loadedAt,
}: {
    readonly title: string;
    readonly resource: string;
    readonly specs: readonly FieldSpec[];
    readonly row: RecordRow | undefined;
    /** When the record being edited was loaded; the dialog says so under its title (RS-WRITE-16). */
    readonly loadedAt?: number | undefined;
    readonly keep?: readonly string[];
    readonly given?: Readonly<Record<string, unknown>>;
    /** A new row's first values; for an edit, the values of a part the row itself does not carry. */
    readonly initial?: FieldValues;
    readonly complete?: (write: Readonly<Record<string, unknown>>) => Record<string, unknown>;
    readonly check?: (values: FieldValues) => readonly string[];
    /** A line the form says about its values, such as a derived key or a sample (RS-WRITE-07, RS-WRITE-12). */
    readonly note?: (values: FieldValues) => ReactNode;
    readonly onClose: () => void;
    readonly onSaved?: (write: Readonly<Record<string, unknown>>) => void;
    /** A write that belongs with the record's, given the record's write and every typed value. */
    readonly after?: (
        write: Readonly<Record<string, unknown>>,
        intent: { reasonCode: string; commentary: string },
        typed: Readonly<Record<string, unknown>>,
    ) => Promise<void>;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const store = useRecordStore();
    const [values, setValues] = useState<FieldValues>({ ...valuesOf(specs, row), ...initial });
    const [commentary, setCommentary] = useState('');
    const [touched, setTouched] = useState<ReadonlySet<string>>(new Set());
    const editing = row !== undefined;
    const baseline = editing ? { ...valuesOf(specs, row), ...initial } : valuesOf(specs, row);
    const changed =
        JSON.stringify(writeOf(specs, values)) !== JSON.stringify(writeOf(specs, baseline));
    const reason = useReason('amend', changed);
    const missing = editing && reason.needsCommentary && commentary.trim() === '';
    const invalid = invalidFields(specs, values);
    const broken = check?.(values) ?? [];
    // What the person typed, not what would be written: a half-typed value is a change too.
    const typed = specs.some((spec) => (values[spec.field] ?? '') !== (baseline[spec.field] ?? ''));
    const dirty = editing
        ? typed || commentary.trim() !== ''
        : Object.values(values).some((value) => value !== '');
    const guard = useCloseGuard(dirty, onClose);
    const errorOf = (spec: FieldSpec): string | undefined => {
        if (!touched.has(spec.field) || !invalid.includes(spec.field)) {
            return undefined;
        }
        return (values[spec.field] ?? '').trim() === ''
            ? t('refdata.records.required')
            : t('refdata.records.invalidValue');
    };
    const save = useMutation({
        mutationFn: async () => {
            const typedWrite = { ...kept(keep, row), ...given, ...writeOf(specs, values) };
            const write = complete === undefined ? typedWrite : complete(typedWrite);
            const intent = editing
                ? { reasonCode: reason.code, commentary: commentary.trim() }
                : { reasonCode: NEW_RECORD_REASON, commentary: '' };
            await store.save(resource, { write, version: row?.version ?? null, ...intent });
            await after?.(write, intent, typedWrite);
            return write;
        },
        onSuccess: (write) => {
            markStale(queries, [['records'], ['history'], ['timeline'], ['image-map']]);
            onSaved?.(write);
            onClose();
        },
    });

    return (
        <Dialog
            title={title}
            onClose={guard.close}
            wide
            {...(editing && loadedAt !== undefined ? { loadedAt } : {})}
            footer={
                guard.leaving ? (
                    <LeavingFooter onStay={guard.stay} onLeave={onClose} />
                ) : (
                    <>
                        <Button variant="ghost" icon="cancel" onClick={guard.close}>
                            {t('refdata.records.cancel')}
                        </Button>
                        <Button
                            variant="primary"
                            icon={editing ? 'save' : 'add'}
                            pending={save.isPending}
                            disabled={
                                invalid.length > 0 ||
                                broken.length > 0 ||
                                missing ||
                                (editing && reason.code === '')
                            }
                            onClick={() => save.mutate()}
                        >
                            {store.proposes === true
                                ? t('refdata.proposals.propose')
                                : editing
                                  ? t('refdata.records.save')
                                  : t('refdata.records.add')}
                        </Button>
                    </>
                )
            }
        >
            <div className="space-y-3">
                <div className="grid gap-3 sm:grid-cols-2">
                    {specs
                        .filter((spec) => asked(spec, values))
                        .map((spec, index, asked) => (
                            <Fragment key={spec.field}>
                                {spec.group !== undefined &&
                                    spec.group !== asked[index - 1]?.group && (
                                        <h3
                                            className={`text-sm font-medium sm:col-span-2 ${index === 0 ? '' : 'border-t border-line-subtle pt-3'}`}
                                        >
                                            {t(spec.group)}
                                        </h3>
                                    )}
                                <FieldInput
                                    spec={spec}
                                    value={values[spec.field] ?? ''}
                                    disabled={editing && spec.fixed === true}
                                    onChange={(value) =>
                                        setValues({ ...values, [spec.field]: value })
                                    }
                                    onBlur={() => setTouched(new Set([...touched, spec.field]))}
                                    error={errorOf(spec)}
                                />
                            </Fragment>
                        ))}
                </div>
                {note?.(values)}
                {store.proposes === true && <ProposalNote />}
                {guard.leaving && <Notice tone="warn">{t('refdata.records.unsaved')}</Notice>}
                {editing ? (
                    <ReasonFields
                        reason={reason}
                        commentary={commentary}
                        onCommentary={setCommentary}
                        missing={missing}
                    />
                ) : (
                    <p className="text-xs text-ink-faint">
                        {t('refdata.classifications.newRecordNote')}
                    </p>
                )}
                {invalid.length > 0 && (
                    <p className="text-xs text-ink-faint">
                        {t('refdata.records.needs', {
                            fields: invalid
                                .map((field) => {
                                    const spec = specs.find(
                                        (candidate) => candidate.field === field,
                                    );
                                    return spec === undefined
                                        ? t(`refdata.fields.${field}`)
                                        : labelOf(t, spec);
                                })
                                .join(', '),
                        })}
                    </p>
                )}
                {broken.map((rule) => (
                    <Notice key={rule} tone="warn">
                        {rule}
                    </Notice>
                ))}
                {save.isError && (
                    <Notice tone="error">
                        {editing &&
                        save.error instanceof ApiFailure &&
                        save.error.status === 409 ? (
                            <span className="flex flex-wrap items-center gap-3">
                                <span>{t('refdata.records.changedSince')}</span>
                                <Button
                                    icon="refresh"
                                    onClick={() => {
                                        void queries.invalidateQueries();
                                        onClose();
                                    }}
                                >
                                    {t('refdata.records.reload')}
                                </Button>
                            </span>
                        ) : (
                            save.error.message
                        )}
                    </Notice>
                )}
            </div>
        </Dialog>
    );
}

/**
 * Who last changed a record, for whom, when and why, as the record screen
 * standard closes the Details tab with it. A record with no versions has none.
 */
export function LastChanged({ row }: { readonly row: RecordRow }): ReactNode {
    const { t } = useTranslation();
    const modified = show(row['modified_by']);
    const performed = show(row['performed_by']);
    const commentary = show(row['change_commentary']);
    if (show(row['recorded_at']) === '') {
        return null;
    }
    return (
        <p className="border-t border-line px-4 py-3 text-xs text-ink-muted">
            <span className="text-ink-faint">{t('refdata.records.lastChanged')}</span>{' '}
            {t('refdata.records.versionLabel', { version: String(row.version) })} ·{' '}
            {modified === performed || performed === '' ? (
                <PersonRef who={modified} />
            ) : (
                <Phrase
                    text={t('refdata.records.modifiedFor', {
                        modified: slot(0),
                        performed: slot(1),
                    })}
                    names={[<PersonRef who={modified} />, <PersonRef who={performed} />]}
                />
            )}{' '}
            · <RelativeTime at={show(row['recorded_at'])} /> ·{' '}
            <span className="font-mono">{show(row['change_reason_code'])}</span>
            {commentary !== '' && <> · “{commentary}”</>}
        </p>
    );
}

/** A record's fields, laid out as labelled values. Pickers show the label of their choice. */
export function RecordDetails({
    specs,
    row,
    extra,
    drawn,
    heading,
}: {
    readonly specs: readonly FieldSpec[];
    readonly row: RecordRow;
    /** A field drawn by the screen in place of its plain value. */
    readonly drawn?: Readonly<Record<string, ReactNode>>;
    /** A third item is a hint: the words the label opens on hover, on focus and on a tap. */
    readonly extra?: readonly (readonly [string, ReactNode, string?])[];
    /**
     * Makes the details a card of an entity page: a title with the version of
     * the record beside it, and the Edit button of the card on the right. A
     * card the person may not change shows the access mark instead.
     */
    readonly heading?: {
        readonly title: string;
        readonly onEdit: (() => void) | undefined;
    };
}): ReactNode {
    const { t } = useTranslation();
    return (
        <section className="rounded-md border border-line bg-surface-raised">
            {heading !== undefined && (
                <header className="flex items-center justify-between gap-3 border-b border-line px-4 py-2">
                    <div className="flex items-baseline gap-2">
                        <h3 className="text-sm font-medium">{heading.title}</h3>
                        <span className="text-xs text-ink-faint">v{row.version}</span>
                    </div>
                    {heading.onEdit !== undefined ? (
                        <Button icon="edit" onClick={heading.onEdit}>
                            {t('refdata.records.edit')}
                        </Button>
                    ) : (
                        <AccessMark canWrite={false} />
                    )}
                </header>
            )}
            <dl className="grid gap-4 p-4 sm:grid-cols-2 lg:grid-cols-4">
                {specs.map((spec) => (
                    <div key={spec.field}>
                        <dt className="text-xs text-ink-faint">{labelOf(t, spec)}</dt>
                        <dd className="mt-0.5 text-sm">
                            {drawn?.[spec.field] ?? (
                                <DetailValue spec={spec} value={row[spec.field]} />
                            )}
                        </dd>
                        {(() => {
                            const meaning = meaningOf(t, spec, show(row[spec.field]));
                            const words =
                                meaning ??
                                (spec.fixed === true ? t('refdata.records.fixedHint') : undefined);
                            return (
                                words !== undefined && (
                                    <p className="mt-0.5 text-xs text-ink-faint">{words}</p>
                                )
                            );
                        })()}
                    </div>
                ))}
                {(extra ?? []).map(([label, value, hint]) => (
                    <div key={label}>
                        <dt className="text-xs text-ink-faint">
                            {hint === undefined ? label : <Tooltip text={hint}>{label}</Tooltip>}
                        </dt>
                        <dd className="mt-0.5 text-sm">{value}</dd>
                    </div>
                ))}
            </dl>
            <LastChanged row={row} />
        </section>
    );
}

function DetailValue({
    spec,
    value,
}: {
    readonly spec: FieldSpec;
    readonly value: unknown;
}): ReactNode {
    const { t } = useTranslation();
    const text = show(value);
    if (text === '') {
        return <span className="text-ink-faint">—</span>;
    }
    if (spec.kind.kind === 'bool') {
        return <>{text === 'true' ? t('refdata.records.yes') : t('refdata.records.no')}</>;
    }
    if (spec.kind.kind === 'record' || spec.kind.kind === 'pick') {
        const value = <RecordValue kind={spec.kind} code={text} pathOf={spec.pathOf} />;
        return spec.flag === undefined ? (
            value
        ) : (
            <span className="inline-flex items-center gap-2">
                <FlagOf source={spec.flag} code={text} />
                {value}
            </span>
        );
    }
    if (spec.kind.kind === 'classification') {
        return <ClassifiedValue list={spec.kind.list} code={text} />;
    }
    if (spec.kind.kind === 'image') {
        return <Flag src={imageUrl(text)} size="lg" />;
    }
    if (spec.flag !== undefined) {
        return (
            <span className="inline-flex items-center gap-2">
                <FlagOf source={spec.flag} code={text} />
                {text}
            </span>
        );
    }
    if (spec.kind.kind === 'choice') {
        return spec.kind.options.includes(text) ? (
            <>{t(`refdata.choices.${spec.field}.${text}`)}</>
        ) : (
            <>{text}</>
        );
    }
    if (spec.kind.kind === 'cron') {
        return <CronValue expression={text} />;
    }
    return <>{text}</>;
}

/**
 * A value that names another record, drawn as the picker shows it, and as a
 * link to its page when the field says where it opens. A value not read yet,
 * or one the reader cannot see, stays as the value, so a gap shows.
 */
function RecordValue({
    kind,
    code,
    pathOf,
}: {
    readonly kind: Extract<FieldKind, { kind: 'record' } | { kind: 'pick' }>;
    readonly code: string;
    readonly pathOf: ((value: string) => string) | undefined;
}): ReactNode {
    const choice = useChoices(kind).find((candidate) => candidate.value === code);
    const name = choice?.label ?? code;
    return pathOf === undefined ? (
        <>{name}</>
    ) : (
        <Link
            to={pathOf(code)}
            className="underline decoration-line-strong underline-offset-2 hover:decoration-accent"
        >
            {name}
        </Link>
    );
}

/**
 * A code of a classification list, drawn as its label when the list has
 * labels, and as a link to the classification's page once the row is read
 * (RS-PAGE-08). A code the list does not hold stays plain, so a gap shows.
 */
export function ClassifiedValue({
    list,
    code,
}: {
    readonly list: string;
    readonly code: string;
}): ReactNode {
    const { byCode } = useLabelCatalogue();
    const rows = useQuery({
        queryKey: ['classifications', list],
        queryFn: () => api.classificationRows(list),
    });
    const row = rows.data?.find((candidate) => candidate.code === code);
    if (row === undefined) return <>{code}</>;
    const shown =
        row.labelCode != null ? (
            <RowLabel labelCode={row.labelCode} byCode={byCode} />
        ) : (
            <>{row.name !== '' ? row.name : code}</>
        );
    return (
        <Link
            to={classificationsPath(list, code)}
            onClick={(event) => event.stopPropagation()}
            className="inline-flex rounded-sm hover:underline focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/40"
        >
            {shown}
        </Link>
    );
}

/** A table of records; a row opens its own page. */
export function RecordTable({
    rows,
    columns,
    pathOf,
    empty,
}: {
    readonly rows: readonly RecordRow[];
    readonly columns: readonly {
        readonly header: string;
        readonly cell: (row: RecordRow) => ReactNode;
        readonly mono?: boolean;
    }[];
    readonly pathOf: (row: RecordRow) => string;
    readonly empty: string;
}): ReactNode {
    const navigate = useNavigate();
    return (
        <div className="overflow-x-auto">
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        {columns.map((column) => (
                            <th key={column.header} className="px-4 py-2 font-medium">
                                {column.header}
                            </th>
                        ))}
                    </tr>
                </thead>
                <tbody>
                    {rows.length === 0 && (
                        <tr>
                            <td colSpan={columns.length} className="px-4 py-3 text-ink-muted">
                                {empty}
                            </td>
                        </tr>
                    )}
                    {rows.map((row) => (
                        <tr
                            key={pathOf(row)}
                            className="cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover"
                            onClick={() => void navigate(pathOf(row))}
                        >
                            {columns.map((column) => (
                                <td
                                    key={column.header}
                                    className={
                                        column.mono === true
                                            ? 'px-4 py-2 font-mono text-xs text-ink-muted'
                                            : 'px-4 py-2'
                                    }
                                >
                                    {column.cell(row)}
                                </td>
                            ))}
                        </tr>
                    ))}
                </tbody>
            </table>
        </div>
    );
}

/**
 * The links of one record to another kind, such as a currency's countries.
 *
 * The links are a junction with no versions, so the panel is a plain list:
 * a link is added or taken away, never corrected. A junction that cannot be
 * read by this parent is read whole and filtered here, with `readAll`.
 */
export function LinkPanel({
    title,
    junction,
    parentField,
    parentValue,
    childField,
    choices,
    pathOf,
    readAll,
    flag,
}: {
    readonly title: string;
    readonly junction: string;
    readonly parentField: string;
    readonly parentValue: string;
    readonly childField: string;
    readonly choices: readonly { readonly value: string; readonly label: string }[];
    readonly pathOf?: (child: string) => string;
    readonly readAll?: boolean;
    readonly flag?: Exclude<FlagSource, 'pair'>;
}): ReactNode {
    const flags = useFlags();
    const { t } = useTranslation();
    const queries = useQueryClient();
    const store = useRecordStore();
    const navigate = useNavigate();
    const may = useRecordPermissions(junction);
    const links = useRecords(junction, readAll === true ? undefined : parentValue);
    const rows = (links.data ?? []).filter((row) => show(row[parentField]) === parentValue);
    const [adding, setAdding] = useState('');
    const linked = new Set(rows.map((row) => show(row[childField])));
    const name = (code: string): string =>
        choices.find((choice) => choice.value === code)?.label ?? code;
    const refresh = (): void => {
        markStale(queries, [['records', junction]]);
    };
    const add = useMutation({
        mutationFn: () =>
            store.save(junction, {
                write: { [parentField]: parentValue, [childField]: adding },
                version: null,
                reasonCode: NEW_RECORD_REASON,
                commentary: '',
            }),
        onSuccess: () => {
            setAdding('');
            refresh();
        },
    });
    const remove = useMutation({
        mutationFn: (child: string) =>
            store.remove(junction, {
                key: { [parentField]: parentValue, [childField]: child },
                reasonCode: UNLINK_REASON,
                commentary: '',
            }),
        onSuccess: refresh,
    });

    return (
        <section className="rounded-md border border-line">
            <header className="flex items-center justify-between gap-3 border-b border-line px-4 py-2">
                <h3 className="text-sm font-medium">{title}</h3>
                {!may.write && <AccessMark canWrite={false} />}
            </header>
            {links.isError && <Notice tone="error">{links.error.message}</Notice>}
            <ul>
                {rows.length === 0 && (
                    <li className="px-4 py-2 text-sm text-ink-muted">
                        {t('refdata.records.noLinks')}
                    </li>
                )}
                {rows.map((row) => {
                    const child = show(row[childField]);
                    return (
                        <li
                            key={child}
                            className="flex items-center gap-2 border-b border-line-subtle px-4 py-1.5 text-sm last:border-b-0"
                        >
                            {flag !== undefined && <FlagOf source={flag} code={child} />}
                            {!UUID.test(child) && (
                                <span className="font-mono text-xs text-ink-muted">{child}</span>
                            )}
                            {pathOf === undefined ? (
                                <span className="flex-1">{name(child)}</span>
                            ) : (
                                <button
                                    type="button"
                                    className="flex-1 text-left hover:underline"
                                    onClick={() => void navigate(pathOf(child))}
                                >
                                    {name(child)}
                                </button>
                            )}
                            {may.remove && (
                                <Button
                                    size="sm"
                                    variant="ghost"
                                    icon="remove"
                                    aria-label={t('refdata.records.unlink', { name: name(child) })}
                                    pending={remove.isPending && remove.variables === child}
                                    onClick={() => remove.mutate(child)}
                                >
                                    {t('refdata.records.removeLink')}
                                </Button>
                            )}
                        </li>
                    );
                })}
            </ul>
            {may.write && (
                <div className="flex gap-2 border-t border-line p-2">
                    <div className="flex-1">
                        <RecordPicker
                            value={adding}
                            choices={choices
                                .filter((choice) => !linked.has(choice.value))
                                .map((choice) => ({
                                    ...choice,
                                    image:
                                        flag === undefined ? null : flags.flag(flag, choice.value),
                                }))}
                            onChange={setAdding}
                            placeholder={t('refdata.records.linkChoose')}
                            label={t('refdata.records.linkChoose')}
                        />
                    </div>
                    <Button
                        size="sm"
                        icon="add"
                        disabled={adding === ''}
                        pending={add.isPending}
                        onClick={() => add.mutate()}
                    >
                        {t('refdata.records.link')}
                    </Button>
                </div>
            )}
            {(add.isError || remove.isError) && (
                <Notice tone="error">{(add.error ?? remove.error)?.message}</Notice>
            )}
        </section>
    );
}

/**
 * Writes an older version's values back as a new version, against the
 * record's current version, so a change made since is refused rather than
 * lost.
 */
export function RevertDialog({
    resource,
    specs,
    row,
    version,
    keep,
    complete,
    onClose,
}: {
    readonly resource: string;
    readonly specs: readonly FieldSpec[];
    readonly row: RecordRow;
    readonly version: HistoryVersion;
    readonly keep?: readonly string[];
    readonly complete?: (write: Readonly<Record<string, unknown>>) => Record<string, unknown>;
    readonly onClose: () => void;
}): ReactNode {
    const queries = useQueryClient();
    const { t } = useTranslation();
    const store = useRecordStore();
    return (
        <RevertVersionDialog
            current={row.version}
            version={version}
            changes={revertChanges(t, specs, row, version)}
            onClose={onClose}
            write={async (intent) => {
                const typed = {
                    ...kept(keep, row),
                    ...writeOf(specs, valuesFromHistory(specs, version)),
                };
                await store.save(resource, {
                    write: complete === undefined ? typed : complete(typed),
                    version: row.version,
                    ...intent,
                });
                markStale(queries, [['records'], ['image-map']]);
            }}
        />
    );
}

/**
 * The revert dialog for any record kind: the person picks the reason, and
 * `write` writes the older version's values with it. The commentary names the
 * version reverted to.
 */
export function RevertVersionDialog({
    current,
    version,
    changes,
    write,
    onClose,
}: {
    readonly current: number;
    readonly version: HistoryVersion;
    readonly changes: readonly RevertChange[];
    readonly write: (intent: WriteIntent) => Promise<void>;
    readonly onClose: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const reason = useReason('amend', true);
    const proposes = useRecordStore().proposes === true;
    const revert = useMutation({
        mutationFn: () =>
            write({
                reasonCode: reason.code,
                commentary: t('refdata.classifications.revertCommentary', {
                    version: String(version.version),
                }),
            }),
        onSuccess: () => {
            markStale(queries, [['history'], ['timeline']]);
            onClose();
        },
    });
    return (
        <Dialog
            title={t('refdata.records.revertTitle', { version: String(version.version) })}
            onClose={onClose}
            footer={
                <>
                    <Button variant="ghost" icon="cancel" onClick={onClose}>
                        {t('refdata.records.cancel')}
                    </Button>
                    <Button
                        variant="primary"
                        icon="revert"
                        pending={revert.isPending}
                        disabled={reason.code === ''}
                        onClick={() => revert.mutate()}
                    >
                        {proposes ? t('refdata.proposals.propose') : t('history.revert')}
                    </Button>
                </>
            }
        >
            <div className="space-y-3">
                <p className="text-sm">
                    {t('refdata.records.revertBody', {
                        from: String(current),
                        to: String(version.version),
                    })}
                </p>
                <RevertChanges changes={changes} />
                {proposes && <ProposalNote />}
                <Field label={t('refdata.classifications.reason')}>
                    <Select
                        value={reason.code}
                        onChange={(event) => reason.setCode(event.target.value)}
                    >
                        {reason.reasons.map((choice) => (
                            <option key={choice.code} value={choice.code}>
                                {choice.description}
                            </option>
                        ))}
                    </Select>
                </Field>
                {revert.isError && <Notice tone="error">{revert.error.message}</Notice>}
            </div>
        </Dialog>
    );
}

/** The fields a revert would change, each from what it holds now to what it would hold. */
function RevertChanges({ changes }: { readonly changes: readonly RevertChange[] }): ReactNode {
    const { t } = useTranslation();
    if (changes.length === 0) {
        return <p className="text-sm text-muted">{t('refdata.records.revertNoChanges')}</p>;
    }
    return (
        <div className="space-y-1">
            <p className="text-sm font-medium">
                {t('refdata.records.revertChanges', { count: String(changes.length) })}
            </p>
            <ul className="space-y-1 text-sm">
                {changes.map((change) => (
                    <li key={change.label}>
                        <span className="font-medium">{change.label}</span>
                        {': '}
                        <del>
                            {change.from === '' ? t('refdata.records.revertEmpty') : change.from}
                        </del>
                        {' → '}
                        <ins>{change.to === '' ? t('refdata.records.revertEmpty') : change.to}</ins>
                    </li>
                ))}
            </ul>
        </div>
    );
}

/** Removes a record against the version read, so a change made since is refused rather than lost. */
export function RemoveRecordDialog({
    resource,
    title,
    warning,
    recordKey,
    version,
    onClose,
    onRemoved,
    before,
}: {
    readonly resource: string;
    readonly title: string;
    readonly warning: string;
    readonly recordKey: Readonly<Record<string, string>>;
    readonly version: number;
    readonly onClose: () => void;
    readonly onRemoved: () => void;
    readonly before?: (intent: WriteIntent) => Promise<void>;
}): ReactNode {
    const queries = useQueryClient();
    const store = useRecordStore();
    return (
        <DeleteDialog
            title={title}
            warning={warning}
            onClose={onClose}
            onRemoved={onRemoved}
            remove={async (intent) => {
                await before?.(intent);
                await store.remove(resource, { key: recordKey, version, ...intent });
                markStale(queries, [['records']]);
            }}
        />
    );
}

/**
 * The delete dialog for any record kind: it says what is lost, the person
 * picks the reason, and `remove` deletes the record with it.
 */
export function DeleteDialog({
    title,
    warning,
    remove: write,
    onClose,
    onRemoved,
}: {
    readonly title: string;
    readonly warning: string;
    readonly remove: (intent: WriteIntent) => Promise<void>;
    readonly onClose: () => void;
    readonly onRemoved: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const reason = useReason('delete');
    const proposes = useRecordStore().proposes === true;
    const [commentary, setCommentary] = useState('');
    const missing = reason.needsCommentary && commentary.trim() === '';
    const remove = useMutation({
        mutationFn: () => write({ reasonCode: reason.code, commentary: commentary.trim() }),
        onSuccess: onRemoved,
    });
    return (
        <Dialog
            title={title}
            onClose={onClose}
            footer={
                <>
                    <Button variant="ghost" icon="cancel" onClick={onClose}>
                        {t('refdata.records.cancel')}
                    </Button>
                    <Button
                        variant="danger"
                        icon="delete"
                        pending={remove.isPending}
                        disabled={reason.code === '' || missing}
                        onClick={() => remove.mutate()}
                    >
                        {proposes ? t('refdata.proposals.propose') : t('refdata.records.delete')}
                    </Button>
                </>
            }
        >
            <div className="space-y-3">
                <Notice tone="warn">{warning}</Notice>
                {proposes && <ProposalNote />}
                <ReasonFields
                    reason={reason}
                    commentary={commentary}
                    onCommentary={setCommentary}
                    missing={missing}
                />
                {remove.isError && <Notice tone="error">{remove.error.message}</Notice>}
            </div>
        </Dialog>
    );
}

/**
 * Reads one record by its key and draws it, or says it is loading, or says why
 * it failed. A key with no record returns to the list.
 */
export function RecordGate({
    resource,
    recordKey,
    listPath,
    children,
}: {
    readonly resource: string;
    readonly recordKey: string;
    readonly listPath: string;
    readonly children: (row: RecordRow) => ReactNode;
}): ReactNode {
    const { t } = useTranslation();
    const record = useRecord(resource, recordKey);
    if (record.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (record.isError) {
        return record.error instanceof ApiFailure && record.error.status === 404 ? (
            <div className="space-y-3">
                <Notice tone="info">{t('refdata.records.notFound')}</Notice>
                <Link to={listPath} className="text-sm text-accent hover:text-accent-bright">
                    {t('refdata.records.backToList')}
                </Link>
            </div>
        ) : (
            <Notice tone="error">{record.error.message}</Notice>
        );
    }
    return <>{children(record.data)}</>;
}

/**
 * The head of a record page: the trail, the record's name, its key and
 * version, and its actions in the standard order, the kind's own first, then
 * Edit, then Delete. An action the person may not take is not drawn.
 */
export function RecordHeader({
    crumbs,
    title,
    recordKey,
    version,
    own,
    onEdit,
    onDelete,
    flag,
    mark,
    access,
    subdued,
    detail,
    refresh,
}: {
    readonly crumbs: readonly { readonly label: string; readonly to?: string }[];
    readonly title: string;
    readonly recordKey: string;
    /**
     * The page's Refresh with its load time, first among the actions
     * (ES-REFRESH-06, ES-REFRESH-16). A page gives the load of the reads it
     * shows and the news about them, as a list does.
     */
    readonly refresh?: {
        readonly onClick: () => void;
        readonly load: LoadState;
        readonly news: { readonly stale: boolean; readonly changedAt: string | undefined };
    };
    /** The record's version, or null for a page that states it in each tab. */
    readonly version: number | null;
    readonly own?: ReactNode;
    readonly onEdit?: (() => void) | undefined;
    readonly onDelete?: (() => void) | undefined;
    /** The record's own flag, drawn before its name. */
    readonly flag?: FlagSource;
    /** A picture drawn before the name when the record has no flag, such as a person's. */
    readonly mark?: ReactNode;
    /**
     * Whether the person may change the record, shown as the access mark.
     * By default it follows whether Edit is offered; `null` draws no mark, for
     * a page whose parts carry their own.
     */
    readonly access?: boolean | null;
    /** Draws the key and version line small, for a key that is an identifier. */
    readonly subdued?: boolean;
    /** What else the key and version line says, such as a feed's engine. */
    readonly detail?: string;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div>
            <Crumbs parts={crumbs} />
            <PageHeader
                title={title}
                {...(subdued === true ? { subdued } : {})}
                {...(flag !== undefined
                    ? { mark: <FlagOf source={flag} code={recordKey} size="lg" /> }
                    : mark !== undefined
                      ? { mark }
                      : {})}
                description={[
                    version === null
                        ? recordKey
                        : t('refdata.records.lead', {
                              code: recordKey,
                              version: String(version),
                          }),
                    ...(detail === undefined ? [] : [detail]),
                ].join(' · ')}
                actions={
                    <div className="flex items-start gap-2">
                        {refresh !== undefined && (
                            <RefreshButton
                                onClick={refresh.onClick}
                                load={refresh.load}
                                news={refresh.news}
                            />
                        )}
                        {access !== null && (
                            <AccessMark canWrite={access ?? onEdit !== undefined} />
                        )}
                        {own}
                        {onEdit !== undefined && (
                            <Button icon="edit" onClick={onEdit}>
                                {t('refdata.records.edit')}
                            </Button>
                        )}
                        {onDelete !== undefined && (
                            <Button variant="danger" icon="delete" onClick={onDelete}>
                                {t('refdata.records.delete')}
                            </Button>
                        )}
                    </div>
                }
            />
        </div>
    );
}

/**
 * The parts of a record: rows that belong to one parent and keep their own
 * versions, such as a calendar's exceptions. The table lists them in their
 * natural order, each with History, Edit and Delete, and Add sits under it.
 * Every parts panel is this component, as the record screen standard sets it.
 */
export function PartsPanel({
    resource,
    entityType,
    specs,
    parentField,
    parent,
    rows,
    error,
    columns,
    sort,
    keep,
    complete,
    initial,
    lead,
    titles,
    pathOf,
    nameOf,
    loadedAt,
}: {
    readonly resource: string;
    readonly entityType: string;
    readonly specs: readonly FieldSpec[];
    readonly parentField: string;
    readonly parent: string;
    readonly rows: readonly RecordRow[];
    readonly error: string | undefined;
    /**
     * One part in words, such as "Last Monday of May", for the title of its
     * Edit and History dialogs (RS-WRITE-20). Without it the dialogs carry the
     * kind's name from `titles.one`.
     */
    readonly nameOf?: (row: RecordRow) => string;
    /** When the parts were loaded; the Edit dialog says so under its title (RS-WRITE-16). */
    readonly loadedAt?: number | undefined;
    readonly columns: readonly {
        readonly header: string;
        readonly cell: (row: RecordRow) => ReactNode;
        readonly mono?: boolean;
    }[];
    readonly sort: (row: RecordRow) => string;
    readonly keep?: readonly string[];
    /**
     * Fills the fields that follow from the others, such as the position a part
     * takes in its parent's list (RS-WRITE-07). It runs on an add and on an
     * edit alike, so a part that moves is written where it now stands.
     */
    readonly complete?: (write: Readonly<Record<string, unknown>>) => Record<string, unknown>;
    readonly initial?: Readonly<Record<string, string>>;
    readonly lead?: string;
    /** How the dialogs name one part: adding it, opening it, and deleting it. */
    readonly titles: { readonly add: string; readonly one: string; readonly remove: string };
    /** The page a row opens on a click or Enter, as a list's rows open theirs. */
    readonly pathOf?: (row: RecordRow) => string | undefined;
}): ReactNode {
    const { t } = useTranslation();
    const navigate = useNavigate();
    const openRow = (row: RecordRow, event: MouseEvent | KeyboardEvent): void => {
        const page = pathOf?.(row);
        const fromControl =
            event.target instanceof Element &&
            event.target.closest('a, button, input, select') !== null;
        if (page !== undefined && !fromControl) {
            void navigate(page);
        }
    };
    const may = useRecordPermissions(resource);
    const [open, setOpen] = useState<{
        readonly row: RecordRow | undefined;
        readonly id: string;
        readonly view: 'edit' | 'history' | 'remove';
    } | null>(null);
    const [reverting, setReverting] = useState<{
        readonly row: RecordRow;
        readonly version: HistoryVersion;
    } | null>(null);
    const kept = ['id', parentField, ...(keep ?? [])];
    const sorted = [...rows].sort((a, b) => sort(a).localeCompare(sort(b)));

    return (
        <section className="space-y-3">
            {lead !== undefined && <p className="text-sm text-ink-muted">{lead}</p>}
            {!may.write && (
                <div className="flex justify-end">
                    <AccessMark canWrite={false} />
                </div>
            )}
            {error !== undefined && <Notice tone="error">{error}</Notice>}
            <div className="overflow-x-auto rounded-md border border-line">
                <table className="w-full text-left text-sm">
                    <thead>
                        <tr className="border-b border-line text-xs text-ink-muted">
                            {columns.map((column) => (
                                <th key={column.header} className="px-4 py-2 font-medium">
                                    {column.header}
                                </th>
                            ))}
                            <th className="px-4 py-2" />
                        </tr>
                    </thead>
                    <tbody>
                        {sorted.length === 0 && (
                            <tr>
                                <td
                                    colSpan={columns.length + 1}
                                    className="px-4 py-3 text-ink-muted"
                                >
                                    {t('refdata.records.noLinks')}
                                </td>
                            </tr>
                        )}
                        {sorted.map((row) => (
                            <tr
                                key={show(row['id'])}
                                {...(pathOf === undefined
                                    ? { className: 'border-b border-line-subtle last:border-b-0' }
                                    : {
                                          tabIndex: 0,
                                          className:
                                              'cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover focus:bg-surface-hover focus:outline-none',
                                          onClick: (event: MouseEvent) => openRow(row, event),
                                          onKeyDown: (event: KeyboardEvent) => {
                                              if (event.key === 'Enter') {
                                                  openRow(row, event);
                                              }
                                          },
                                      })}
                            >
                                {columns.map((column) => (
                                    <td
                                        key={column.header}
                                        className={
                                            column.mono === true
                                                ? 'px-4 py-2 font-mono text-xs text-ink-muted'
                                                : 'px-4 py-2'
                                        }
                                    >
                                        {column.cell(row)}
                                    </td>
                                ))}
                                <td className="px-4 py-1.5 text-right whitespace-nowrap">
                                    <Button
                                        size="sm"
                                        variant="ghost"
                                        icon="history"
                                        onClick={() =>
                                            setOpen({ row, id: show(row['id']), view: 'history' })
                                        }
                                    >
                                        {t('refdata.records.tabs.history')}
                                    </Button>
                                    {may.write && (
                                        <Button
                                            size="sm"
                                            variant="ghost"
                                            icon="edit"
                                            onClick={() =>
                                                setOpen({ row, id: show(row['id']), view: 'edit' })
                                            }
                                        >
                                            {t('refdata.records.edit')}
                                        </Button>
                                    )}
                                    {may.remove && (
                                        <Button
                                            size="sm"
                                            variant="ghost"
                                            icon="delete"
                                            onClick={() =>
                                                setOpen({
                                                    row,
                                                    id: show(row['id']),
                                                    view: 'remove',
                                                })
                                            }
                                        >
                                            {t('refdata.records.delete')}
                                        </Button>
                                    )}
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            </div>
            {may.write && (
                <Button
                    icon="add"
                    onClick={() =>
                        setOpen({ row: undefined, id: crypto.randomUUID(), view: 'edit' })
                    }
                >
                    {t('refdata.records.add')}
                </Button>
            )}
            {open?.view === 'edit' && (
                <RecordDialog
                    title={
                        open.row === undefined
                            ? titles.add
                            : nameOf === undefined
                              ? titles.one
                              : t('refdata.records.editTitle', { code: nameOf(open.row) })
                    }
                    resource={resource}
                    specs={specs}
                    row={open.row}
                    keep={kept}
                    given={{ id: open.id, [parentField]: parent }}
                    {...(complete === undefined ? {} : { complete })}
                    {...(open.row === undefined && initial !== undefined ? { initial } : {})}
                    {...(loadedAt !== undefined ? { loadedAt } : {})}
                    onClose={() => setOpen(null)}
                />
            )}
            {open?.view === 'history' && open.row !== undefined && (
                <Dialog
                    title={
                        nameOf === undefined
                            ? titles.one
                            : t('refdata.records.historyOf', { name: nameOf(open.row) })
                    }
                    onClose={() => setOpen(null)}
                    wide
                >
                    <RecordTimeline
                        entityType={entityType}
                        entityId={open.id}
                        {...(may.write
                            ? {
                                  onRevert: (version: HistoryVersion) => {
                                      const row = open.row;
                                      if (row !== undefined) {
                                          setReverting({ row, version });
                                          setOpen(null);
                                      }
                                  },
                              }
                            : {})}
                    />
                </Dialog>
            )}
            {open?.view === 'remove' && open.row !== undefined && (
                <RemoveRecordDialog
                    resource={resource}
                    title={titles.remove}
                    warning={t('refdata.records.deletePartWarning')}
                    recordKey={{ id: open.id }}
                    version={open.row.version}
                    onClose={() => setOpen(null)}
                    onRemoved={() => setOpen(null)}
                />
            )}
            {reverting !== null && (
                <RevertDialog
                    resource={resource}
                    specs={specs}
                    row={reverting.row}
                    version={reverting.version}
                    keep={kept}
                    {...(complete === undefined ? {} : { complete })}
                    onClose={() => setReverting(null)}
                />
            )}
        </section>
    );
}
