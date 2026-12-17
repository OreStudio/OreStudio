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

import type { FastifyInstance, FastifyRequest } from 'fastify';
import { z } from 'zod';
import { recordResource } from '@ores/wire-protocol';
import { subjects as businessDayConventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/business_day_convention_type_protocol';
import { subjects as calendarNameSubjects } from '@ores/wire-protocol/generated/refdata/protocol/calendar_name_protocol';
import { subjects as conventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/convention_protocol';
import { subjects as conventionKindSubjects } from '@ores/wire-protocol/generated/refdata/protocol/convention_kind_protocol';
import { subjects as conventionKindTermSubjects } from '@ores/wire-protocol/generated/refdata/protocol/convention_kind_term_protocol';
import { subjects as parameterSubjects } from '@ores/wire-protocol/generated/ore/protocol/ore_parameter_protocol';
import { subjects as valueSetSubjects } from '@ores/wire-protocol/generated/ore/protocol/ore_parameter_value_set_protocol';
import { subjects as valueSetValueSubjects } from '@ores/wire-protocol/generated/ore/protocol/ore_parameter_value_set_value_protocol';
import { subjects as valueSetCatalogueSubjects } from '@ores/wire-protocol/generated/ore/protocol/ore_parameter_value_set_catalogue_protocol';
import { subjects as settingValueSetSubjects } from '@ores/wire-protocol/generated/ore/protocol/ore_parameter_setting_value_set_protocol';
import { subjects as commodityFutureConventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/commodity_future_convention_protocol';
import { subjects as crossCurrencyBasisConventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/cross_currency_basis_convention_protocol';
import { subjects as crossCurrencyFixFloatConventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/cross_currency_fix_float_convention_protocol';
import { subjects as tenorBasisSwapConventionSubjects } from '@ores/wire-protocol/generated/refdata/protocol/tenor_basis_swap_convention_protocol';
import { subjects as dayCountSubjects } from '@ores/wire-protocol/generated/refdata/protocol/day_count_fraction_type_protocol';
import { subjects as floatingIndexSubjects } from '@ores/wire-protocol/generated/refdata/protocol/floating_index_type_protocol';
import { CONVENTION_FAMILY_ENTRIES } from '@ores/wire-protocol/generated/refdata/domain/convention_family_registry';
import { subjects as paymentFrequencySubjects } from '@ores/wire-protocol/generated/refdata/protocol/payment_frequency_protocol';
import { subjects as subPeriodSubjects } from '@ores/wire-protocol/generated/refdata/protocol/sub_periods_coupon_type_protocol';
import { invalidRequest, notFound } from './errors.js';
import {
    NO_ORDER,
    idSchema,
    input,
    intentSchema,
    readAll,
    resultSchema,
    text,
    valueText,
} from './refdata-calls.js';
import { readValueSets } from './ore-value-sets.js';
import type { LiveSession } from './sessions.js';

/**
 * One instrument family and the convention entity that serves it.
 *
 * The plain document families come from the generated registry, so a family
 * added to the modelling tree reaches the screen with no edit here. What the
 * registry cannot state is stated below: the composite family, the kinds the
 * screen lists that the conventions document does not carry, and which
 * families the screen writes. `writable` marks the two families whose terms the
 * screen draws in full; the rest are listed and read, and are not written until
 * their terms are drawn. `shared` marks a family the tenant holds once and every
 * party reads, which the registry states as a table with no party.
 */
export interface ConventionFamily {
    readonly key: string;
    readonly entity: string;
    readonly prefix: string;
    readonly writable: boolean;
    readonly shared: boolean;
}

/**
 * A family whose entity is a composite: one central convention row plus the
 * part entities it carries, which are mutually exclusive for a tenor basis
 * swap, all present for a cross-currency swap, and optional beside the
 * contract terms for a commodity future. The family protocol has no
 * list, so the central row is listed through the convention entity filtered by
 * its kind. The server therefore keeps the filter, the order, the page and the
 * total, and the family's get_many answers the parts for exactly that page's
 * keys, in the page's own order. The two are aligned, so the parts are zipped
 * onto the central rows here rather than joining two unrelated result sets.
 *
 * A family absent from this table is a plain entity whose own list is the page.
 */
interface CompositeFamily {
    /** The entity the screen shows the family as. */
    readonly entity: string;
    /** The registry families the composite stands for, so the screen lists none of them alone. */
    readonly registryKeys: readonly string[];
    /** The kind_code every central row of the family carries. */
    readonly kindCode: string;
    /** The family subject that answers a set of central keys with their parts. */
    readonly getManySubject: string;
}

const COMPOSITE_FAMILIES: Readonly<Record<string, CompositeFamily>> = {
    'commodity-future': {
        entity: 'commodity_future_convention',
        registryKeys: [
            'convention',
            'commodity_future_averaging_terms',
            'commodity_future_contract_terms',
            'commodity_future_expiry_anchor',
            'commodity_future_off_peak_index',
            'commodity_future_option_expiry',
        ],
        kindCode: 'COMMODITY_FUTURE',
        getManySubject:
            commodityFutureConventionSubjects.get_many_commodity_future_conventions_request,
    },
    'cross-currency-basis': {
        entity: 'cross_currency_basis_convention',
        registryKeys: [
            'convention',
            'cross_currency_basis_swap_terms',
            'cross_currency_basis_flat_leg',
            'cross_currency_basis_spread_leg',
        ],
        kindCode: 'CROSS_CURRENCY_BASIS',
        getManySubject:
            crossCurrencyBasisConventionSubjects.get_many_cross_currency_basis_conventions_request,
    },
    'cross-currency-fix-float': {
        entity: 'cross_currency_fix_float_convention',
        registryKeys: [
            'convention',
            'cross_currency_fix_float_swap_terms',
            'cross_currency_fix_float_fixed_leg',
            'cross_currency_fix_float_float_leg',
        ],
        kindCode: 'CROSS_CURRENCY_FIX_FLOAT',
        getManySubject:
            crossCurrencyFixFloatConventionSubjects.get_many_cross_currency_fix_float_conventions_request,
    },
    'tenor-basis-swap': {
        entity: 'tenor_basis_swap_convention',
        registryKeys: ['convention', 'tenor_basis_swap_pay_receive', 'tenor_basis_swap_long_short'],
        kindCode: 'TENOR_BASIS_SWAP',
        getManySubject:
            tenorBasisSwapConventionSubjects.get_many_tenor_basis_swap_conventions_request,
    },
};

/**
 * Kinds the screen lists that the generated registry does not carry, and whether
 * each is shared. The tenant holds both once, and every party reads them.
 */
const SCREEN_ONLY_ENTITIES: readonly (readonly [string, string, boolean])[] = [
    ['tenor', 'tenor_convention', true],
    ['currency-pair', 'currency_pair_convention', true],
];

const WRITABLE_FAMILIES: ReadonlySet<string> = new Set(['deposit', 'swap']);

/** The kind code a screen family stands for: tenor-basis-swap is TENOR_BASIS_SWAP. */
export function kindCodeOf(key: string): string {
    return key.replaceAll('-', '_').toUpperCase();
}

/**
 * A family whose calendar term the store holds as member rows, one per
 * calendar, rather than as a column. The screen lists the members with their
 * convention, not as a family of their own, and shows the calendar as the
 * member codes joined by commas in code order, the form a platform calendar
 * expression takes.
 */
interface MemberCalendar {
    /** The registry family of the member rows. */
    readonly registryKey: string;
    /** The member entity's plural, which names its subjects. */
    readonly prefix: string;
}

const MEMBER_CALENDARS: Readonly<Record<string, MemberCalendar>> = {
    swap: { registryKey: 'swap_fixed_calendar', prefix: 'swap_convention_fixed_calendars' },
    'ibor-index': {
        registryKey: 'ibor_index_fixing_calendar',
        prefix: 'ibor_index_convention_fixing_calendars',
    },
    'cross-currency-basis': {
        registryKey: 'cross_currency_basis_calendar',
        prefix: 'cross_currency_basis_calendars',
    },
    'cross-currency-fix-float': {
        registryKey: 'cross_currency_fix_float_calendar',
        prefix: 'cross_currency_fix_float_calendars',
    },
};

/** The column the kind terms name a member calendar under. */
const MEMBER_CALENDAR_COLUMN = 'calendar_code';

export const ABSORBED_REGISTRY_KEYS: ReadonlySet<string> = new Set([
    ...Object.values(COMPOSITE_FAMILIES).flatMap((composite) => composite.registryKeys),
    ...Object.values(MEMBER_CALENDARS).map((member) => member.registryKey),
]);

function screenFamily(key: string, entity: string, shared: boolean): ConventionFamily {
    return { key, entity, prefix: `${entity}s`, writable: WRITABLE_FAMILIES.has(key), shared };
}

export const CONVENTION_FAMILIES: readonly ConventionFamily[] = [
    ...CONVENTION_FAMILY_ENTRIES.filter((entry) => !ABSORBED_REGISTRY_KEYS.has(entry.key)).map(
        (entry) => screenFamily(entry.key.replaceAll('_', '-'), entry.entity, !entry.partyScoped),
    ),
    ...Object.entries(COMPOSITE_FAMILIES).map(([key, composite]) =>
        screenFamily(key, composite.entity, false),
    ),
    ...SCREEN_ONLY_ENTITIES.map(([key, entity, shared]) => screenFamily(key, entity, shared)),
].sort((left, right) => (left.key < right.key ? -1 : left.key > right.key ? 1 : 0));

/**
 * The columns of a part that the central row owns: its own identity, its link
 * to the centre, and its audit provenance. A zip takes only the terms and
 * leaves these to the central row, so the row keeps the version the list's
 * page was read at.
 */
const PART_LINK_FIELDS = new Set([
    'id',
    'version',
    'tenant_id',
    'convention_id',
    'party_id',
    'modified_by',
    'performed_by',
    'change_reason_code',
    'change_commentary',
    'recorded_at',
]);

/**
 * The central row's columns under their own names.
 *
 * The central row is grouped onto field groups too — =identity=, =payload=,
 * =audit= — so the wire nests its columns one level, exactly as a part's are.
 * Nothing is dropped here: the =id=, =version= and =party_id= this row carries
 * are its own, not links to a parent, so the rule that drops a part's link
 * fields does not apply. A row the service sends flat passes through unchanged.
 */
function flattenCentral(row: Readonly<Record<string, unknown>>): Record<string, unknown> {
    const flat: Record<string, unknown> = {};
    for (const [field, value] of Object.entries(row)) {
        if (value !== null && typeof value === 'object' && !Array.isArray(value)) {
            Object.assign(flat, value);
            continue;
        }
        flat[field] = value;
    }
    return flat;
}

/**
 * A row the screen can address, whatever shape the service sends it in: the
 * groups are flattened first, then the key the list and the record page both
 * read is required to be there.
 */
const centralRow = z
    .looseObject({})
    .transform((row) => flattenCentral(row))
    .pipe(z.looseObject({ id: z.string(), version: z.int() }));
const compositeItem = z.looseObject({ key: z.looseObject({ id: z.string() }) });

/**
 * A part's terms under their own names, whatever member carries them.
 *
 * A part whose entity is grouped onto field groups reaches its columns through
 * a member — =identity=, =long_leg=, =coupon= — so the wire nests them one
 * level. A term is still named by its column, which is the leaf name, so the
 * groups are flattened and the link fields are dropped wherever they sit.
 */
function flattenPart(part: Readonly<Record<string, unknown>>): Record<string, unknown> {
    const flat: Record<string, unknown> = {};
    for (const [field, value] of Object.entries(part)) {
        if (PART_LINK_FIELDS.has(field)) {
            continue;
        }
        if (value !== null && typeof value === 'object' && !Array.isArray(value)) {
            for (const [member, memberValue] of Object.entries(value as Record<string, unknown>)) {
                if (!PART_LINK_FIELDS.has(member)) {
                    flat[member] = memberValue;
                }
            }
            continue;
        }
        flat[field] = value;
    }
    return flat;
}

/** One central row with whichever part is populated laid over its terms. */
function zipParts(
    central: Readonly<Record<string, unknown>>,
    item: Readonly<Record<string, unknown>>,
): Record<string, unknown> {
    let merged = { ...central };
    for (const value of Object.values(item)) {
        if (!Array.isArray(value)) {
            continue;
        }
        const part = value.find((member) => typeof member === 'object' && member !== null) as
            Record<string, unknown> | undefined;
        if (part === undefined) {
            continue;
        }
        merged = { ...merged, ...flattenPart(part) };
    }
    return merged;
}

/**
 * The one row a key names. A convention is named by its id within a party, and a
 * session may read the rows of several parties, so the party picks the row; with
 * no party the id must name one row only.
 */
function oneOf<Row extends Readonly<Record<string, unknown>>>(
    rows: readonly Row[],
    party: string | undefined,
): Row | undefined {
    if (party !== undefined) {
        return rows.find((row) => text(row['party_id']) === party);
    }
    if (rows.length > 1) {
        throw invalidRequest('More than one party holds this convention; name the party.');
    }
    return rows[0];
}

/**
 * One convention of a family by its key, the composite's parts laid over its
 * central row. Every row of the key is read, a page at a time, so the party
 * asked for is found however many parties hold the id.
 *
 * The entities the row actually holds come back with it: a composite kind has
 * one part per form, and a convention may carry only one of them. The terms of
 * a form the row does not hold are not the convention's terms.
 */
async function readConvention(
    session: LiveSession,
    family: ConventionFamily,
    id: string,
    party: string | undefined,
): Promise<
    | { readonly row: Readonly<Record<string, unknown>>; readonly held: ReadonlySet<string> }
    | undefined
> {
    const composite = COMPOSITE_FAMILIES[family.key];
    if (composite === undefined) {
        const rows = await readAll(session, `refdata.v1.${family.prefix}.list`, family.prefix, {
            filter: { id_one_of: [id] },
            as_of: null,
        });
        const row = oneOf(rows, party);
        if (row === undefined) return undefined;
        return { row: await withMemberCalendar(session, family, id, row), held: new Set() };
    }
    const rows = await readAll(
        session,
        conventionSubjects.list_conventions_request,
        'conventions',
        {
            filter: { kind_code: composite.kindCode, kind_code_one_of: null, id_one_of: [id] },
            as_of: null,
        },
    );
    // The party that holds the row is part of its grouped identity, and the
    // party is how one row among several is chosen, so the groups come off
    // before the choice is made.
    const found = oneOf(
        rows.map((row) => flattenCentral(row)),
        party,
    );
    const central = found === undefined ? undefined : centralRow.parse(found);
    if (central === undefined) {
        return undefined;
    }
    const parts = await session.client.callAuthenticated(
        composite.getManySubject,
        { keys: [{ id: central.id }] },
        z.looseObject({ result: resultSchema, items: z.array(compositeItem).default([]) }),
    );
    if (parts.result.outcome !== 'ok') {
        throw invalidRequest(parts.result.message);
    }
    const item = parts.items[0];
    if (item === undefined) {
        return { row: await withMemberCalendar(session, family, id, central), held: new Set() };
    }
    /*
     * A part is populated exactly when its array holds a row. An entity that
     * names one of those parts is held only when the part is; an entity that
     * names none of them is the centre, which every row holds. The registry
     * keys already say which entities the composite stands for, so the forms
     * are told apart without a second table that could drift from them.
     */
    const partEntries = Object.entries(item).filter(([, value]) => Array.isArray(value));
    const held = new Set(
        composite.registryKeys.filter((entity) => {
            const part = partEntries.find(([name]) => entity.endsWith(name));
            return part === undefined || (part[1] as unknown[]).length > 0;
        }),
    );
    const member = MEMBER_CALENDARS[family.key];
    if (member !== undefined) held.add(member.registryKey);
    return { row: await withMemberCalendar(session, family, id, zipParts(central, item)), held };
}

/**
 * The row with its member calendars joined under the calendar column, for a
 * family whose calendar the store holds as member rows; any other row as read.
 */
async function withMemberCalendar(
    session: LiveSession,
    family: ConventionFamily,
    id: string,
    row: Readonly<Record<string, unknown>>,
): Promise<Readonly<Record<string, unknown>>> {
    const member = MEMBER_CALENDARS[family.key];
    if (member === undefined) return row;
    const members = await readAll(session, `refdata.v1.${member.prefix}.list`, member.prefix, {
        filter: null,
        as_of: null,
    });
    const codes = members
        .filter(
            (m) =>
                text(m['convention_id']) === id &&
                text(m['tenant_id']) === text(row['tenant_id']) &&
                text(m['party_id']) === text(row['party_id']),
        )
        .map((m) => text(m['calendar_code']))
        .sort();
    return { ...row, [MEMBER_CALENDAR_COLUMN]: codes.join(',') };
}

/**
 * The terms of one convention as a screen of ORE leaves draws them: each term's
 * value, the documentation entry its schema and XPath name in the ORE parameter
 * contract, and the value set that entry links. A term the contract holds no
 * entry for is still a term, marked undocumented, so the gap shows.
 */
async function termsOf(
    session: LiveSession,
    kindCode: string,
    row: Readonly<Record<string, unknown>>,
): Promise<readonly Readonly<Record<string, unknown>>[]> {
    const rows = (subject: string, key: string) =>
        readAll(session, subject, key, { filter: null, as_of: null });
    const [terms, parameters, sets, values, catalogues, links] = await Promise.all([
        rows(conventionKindTermSubjects.list_convention_kind_terms_request, 'terms'),
        rows(parameterSubjects.list_ore_parameters_request, 'parameters'),
        rows(valueSetSubjects.list_ore_parameter_value_sets_request, 'sets'),
        rows(valueSetValueSubjects.list_ore_parameter_value_set_values_request, 'values'),
        rows(
            valueSetCatalogueSubjects.list_ore_parameter_value_set_catalogues_request,
            'catalogues',
        ),
        rows(
            settingValueSetSubjects.list_ore_parameter_setting_value_sets_request,
            'setting_value_sets',
        ),
    ]);
    const entryOf = new Map(
        parameters.map((entry) => [`${text(entry['schema_name'])}|${text(entry['xpath'])}`, entry]),
    );
    const valueSetOf = await readValueSets(session, { sets, values, catalogues, links });
    return terms
        .filter((term) => text(term['kind_code']) === kindCode)
        .sort((left, right) => Number(left['position'] ?? 0) - Number(right['position'] ?? 0))
        .map((term) => {
            const xpath = text(term['xpath']);
            const entry = entryOf.get(`${text(term['schema_name'])}|${xpath}`);
            const steps = xpath.split('/').filter((step) => step !== '');
            const scope = entry === undefined ? (steps[1] ?? '') : text(entry['scope']);
            const name =
                entry === undefined ? (steps[steps.length - 1] ?? '') : text(entry['name']);
            return {
                entity: text(term['entity_name']),
                column: text(term['column_name']),
                scope,
                ore: name,
                xpath,
                value: valueText(row[text(term['column_name'])]),
                documented: entry !== undefined,
                required: entry?.['is_required'] === true,
                label: text(entry?.['label']),
                help: text(entry?.['help']),
                description: text(entry?.['description']),
                defaultText: text(entry?.['default_text']),
                format: text(entry?.['format']),
                introducedIn: text(entry?.['introduced_in']),
                removedIn: text(entry?.['removed_in']),
                ...valueSetOf(scope, name),
            };
        });
}

/**
 * The terms of the form this row actually holds.
 *
 * A kind's terms are declared once for the kind, but they live on its parts: a
 * tenor basis swap holds either the pay/receive form or the long and short one,
 * and two of the terms are named the same on both. The terms of the form the
 * row does not hold are not its terms, and drawing them would tell a person
 * that fields they have never had are defaulted. A family with no parts, or a
 * row that holds none, keeps every term the kind declares.
 */
async function termsOfHeldForm(
    session: LiveSession,
    kindCode: string,
    row: Readonly<Record<string, unknown>>,
    held: ReadonlySet<string>,
): Promise<readonly Readonly<Record<string, unknown>>[]> {
    const terms = await termsOf(session, kindCode, row);
    if (held.size === 0) {
        return terms;
    }
    return terms.filter((term) => held.has(text(term['entity'])));
}

const MAX_ROWS = 500;
const pageQuerySchema = z.object({
    offset: z.coerce.number().int().min(0).default(0),
    limit: z.coerce.number().int().min(1).max(MAX_ROWS).default(MAX_ROWS),
});

const documentQuerySchema = z.object({ party: idSchema.optional() });

const termsBodySchema = z.object({
    intent: intentSchema,
    version: z.int().nonnegative(),
    party: idSchema.optional(),
    changes: z.record(z.string(), z.string().nullable()),
});

/**
 * The value a term's column holds for the text a control gives. A flag and a
 * number are typed in the row, so the text is read by the kind of the term's
 * value set; a value the text does not make is left as text, and the write's
 * own check refuses it.
 */
function columnValue(sourceKind: string, value: string | null): unknown {
    if (value === null || value === '') return null;
    if (sourceKind === 'boolean') {
        if (value === 'true') return true;
        if (value === 'false') return false;
        return value;
    }
    if (sourceKind === 'integer' || sourceKind === 'number' || sourceKind === 'range') {
        const number = Number(value);
        return Number.isFinite(number) ? number : value;
    }
    return value;
}

/**
 * The database refuses a term's value with the term's scope and name, as in
 * "Invalid value X for Swap.FixedFrequency: ...". A refusal that names no field
 * is given the column of the term it names, so the screen puts it on that term.
 *
 * The sentence is the one ores_refdata_validate_convention_terms_fn raises, which
 * compass generates; a change to its wording must change this match too, or the
 * refusal falls back to the card instead of its term.
 */
export function onTerm(
    result: z.infer<typeof resultSchema>,
    terms: readonly Readonly<Record<string, unknown>>[],
): z.infer<typeof resultSchema> {
    if (result.outcome === 'ok' || result.fields.length > 0) {
        return result;
    }
    for (const term of terms) {
        const named = ` for ${text(term['scope'])}.${text(term['ore'])}: `;
        const at = result.message.indexOf(named);
        if (at < 0) {
            continue;
        }
        // The repository wraps the database's sentence in its own words and a
        // context line; the term shows the sentence alone.
        const from = result.message.lastIndexOf('Invalid value ', at);
        const to = result.message.indexOf('\n', at);
        const sentence = result.message.slice(from < 0 ? 0 : from, to < 0 ? undefined : to).trim();
        return {
            ...result,
            fields: [{ field: text(term['column']), code: result.code, message: sentence }],
        };
    }
    return result;
}

const writeBodySchema = z.object({
    intent: intentSchema,
    version: z.int().nonnegative().nullable(),
    write: z.looseObject({ id: idSchema }),
});

const PICK_LISTS = [
    {
        key: 'calendars',
        subject: calendarNameSubjects.list_calendar_names_request,
        rows: 'calendar_names',
    },
    {
        key: 'businessDayConventions',
        subject: businessDayConventionSubjects.list_business_day_convention_types_request,
        rows: 'types',
    },
    {
        key: 'dayCountFractions',
        subject: dayCountSubjects.list_day_count_fraction_types_request,
        rows: 'types',
    },
    {
        key: 'floatingIndices',
        subject: floatingIndexSubjects.list_floating_index_types_request,
        rows: 'types',
    },
    {
        key: 'paymentFrequencies',
        subject: paymentFrequencySubjects.list_payment_frequencies_request,
        rows: 'payment_frequencies',
    },
    {
        key: 'subPeriodsCouponTypes',
        subject: subPeriodSubjects.list_sub_periods_coupon_types_request,
        rows: 'types',
    },
] as const;

function familyOf(request: FastifyRequest): ConventionFamily {
    const { family } = request.params as { family: string };
    const found = CONVENTION_FAMILIES.find((candidate) => candidate.key === family);
    if (found === undefined) {
        throw notFound(`There is no convention family ${family}.`);
    }
    return found;
}

/**
 * The convention routes: the families with their counts, one family's rows, the
 * pick lists, the write of a family whose terms the journey draws, and the
 * write of the changed terms of one convention from its record page.
 *
 * A plain family's own list is the page. A composite family is listed through
 * the convention entity filtered by kind, and its parts are read for that same
 * page's keys. The server keeps the filter, the order, the page and the total
 * in both cases, so a search is the client's, over the rows this returns.
 */
export function registerConventionRoutes(
    server: FastifyInstance,
    requireSession: (request: FastifyRequest) => LiveSession,
): void {
    server.get('/api/conventions/families', async (request) => {
        const session = requireSession(request);
        // The asset class each kind serves is data on the kind. A read that fails
        // leaves every card without one, and the screen groups them under Other.
        const assetClassOf = new Map<string, string>();
        try {
            const kinds = await readAll(
                session,
                conventionKindSubjects.list_convention_kinds_request,
                'kinds',
                {
                    filter: null,
                    as_of: null,
                },
            );
            for (const kind of kinds) {
                assetClassOf.set(String(kind['code']), String(kind['asset_class'] ?? ''));
            }
        } catch (error) {
            // No asset class is known; the cards still list every family, under Other.
            request.log.warn({ err: error }, 'the convention kinds could not be read');
        }
        const families = [];
        for (const family of CONVENTION_FAMILIES) {
            const composite = COMPOSITE_FAMILIES[family.key];
            // A count that cannot be read is null rather than a failed page: the family is still there to open.
            let count: number | null = null;
            try {
                const reply = await session.client.callAuthenticated(
                    composite === undefined
                        ? `refdata.v1.${family.prefix}.list`
                        : conventionSubjects.list_conventions_request,
                    {
                        offset: 0,
                        limit: 1,
                        order: NO_ORDER,
                        filter:
                            composite === undefined
                                ? { id_one_of: null }
                                : {
                                      kind_code: composite.kindCode,
                                      kind_code_one_of: null,
                                      id_one_of: null,
                                  },
                        as_of: null,
                    },
                    z.looseObject({
                        result: resultSchema,
                        total: z.int().nonnegative().default(0),
                    }),
                );
                count = reply.result.outcome === 'ok' ? reply.total : null;
            } catch {
                count = null;
            }
            const assetClass = assetClassOf.get(kindCodeOf(family.key)) ?? '';
            families.push({
                key: family.key,
                entity: family.entity,
                writable: family.writable,
                shared: family.shared,
                assetClass: assetClass === '' ? null : assetClass,
                count,
            });
        }
        return { families };
    });

    server.get('/api/conventions/:family/documents/:id', async (request) => {
        const session = requireSession(request);
        const family = familyOf(request);
        const { id } = request.params as { id: string };
        const { party } = input(documentQuerySchema, request.query);
        const read = await readConvention(session, family, id, party);
        if (read === undefined) {
            throw notFound(`There is no ${family.key} convention ${id}.`);
        }
        const row = read.row;
        const code = kindCodeOf(family.key);
        const kinds = await readAll(
            session,
            conventionKindSubjects.list_convention_kinds_request,
            'kinds',
            {
                filter: null,
                as_of: null,
            },
        );
        const kind = kinds.find((candidate) => text(candidate['code']) === code);
        return {
            family: family.key,
            id,
            shared: family.shared,
            editable: COMPOSITE_FAMILIES[family.key] === undefined,
            partyId: text(row['party_id']) || null,
            kind: {
                code,
                name: text(kind?.['name']),
                description: text(kind?.['description']),
                assetClass: text(kind?.['asset_class']) || null,
                oreElement: text(kind?.['ore_element']) || null,
            },
            version: row['version'] ?? null,
            modifiedBy: text(row['modified_by']),
            recordedAt: text(row['recorded_at']),
            terms: await termsOfHeldForm(session, code, row, read.held),
        };
    });

    server.get('/api/conventions/pick-lists', async (request) => {
        const session = requireSession(request);
        const lists: Record<string, readonly Record<string, unknown>[]> = {};
        for (const list of PICK_LISTS) {
            lists[list.key] = await readAll(session, list.subject, list.rows, { filter: null });
        }
        const currencies = recordResource('currencies');
        if (currencies === undefined) {
            throw invalidRequest('The currency list is not registered.');
        }
        lists['currencies'] = await readAll(session, currencies.subjects.list, currencies.rows, {
            filter: null,
            as_of: null,
        });
        return lists;
    });

    server.get('/api/conventions/:family', async (request) => {
        const session = requireSession(request);
        const family = familyOf(request);
        const query = input(pageQuerySchema, request.query);
        const composite = COMPOSITE_FAMILIES[family.key];
        if (composite === undefined) {
            const reply = await session.client.callAuthenticated(
                `refdata.v1.${family.prefix}.list`,
                {
                    offset: query.offset,
                    limit: query.limit,
                    order: NO_ORDER,
                    filter: { id_one_of: null },
                    as_of: null,
                },
                z.looseObject({ result: resultSchema, total: z.int().nonnegative().default(0) }),
            );
            if (reply.result.outcome !== 'ok') {
                throw invalidRequest(reply.result.message);
            }
            return {
                rows: z.array(z.looseObject({})).default([]).parse(reply[family.prefix]),
                total: reply.total,
            };
        }
        // The family protocol has no list, so the central rows are listed
        // through the convention entity filtered by kind. The server keeps the
        // filter, the order, the page and the total.
        const reply = await session.client.callAuthenticated(
            conventionSubjects.list_conventions_request,
            {
                offset: query.offset,
                limit: query.limit,
                order: NO_ORDER,
                filter: {
                    kind_code: composite.kindCode,
                    kind_code_one_of: null,
                    id_one_of: null,
                },
                as_of: null,
            },
            z.looseObject({
                result: resultSchema,
                conventions: z.array(centralRow).default([]),
                total: z.int().nonnegative().default(0),
            }),
        );
        if (reply.result.outcome !== 'ok') {
            throw invalidRequest(reply.result.message);
        }
        if (reply.conventions.length === 0) {
            return { rows: [], total: reply.total };
        }
        // The parts are read for exactly the page's keys and answer in the
        // page's order, so only the terms are zipped onto the central rows.
        const parts = await session.client.callAuthenticated(
            composite.getManySubject,
            { keys: reply.conventions.map((row) => ({ id: row.id })) },
            z.looseObject({
                result: resultSchema,
                items: z.array(compositeItem).default([]),
            }),
        );
        if (parts.result.outcome !== 'ok') {
            throw invalidRequest(parts.result.message);
        }
        const items = new Map(
            parts.items.map((item) => [item.key.id, item as Readonly<Record<string, unknown>>]),
        );
        return {
            rows: reply.conventions.map((row) => {
                const item = items.get(row.id);
                return item === undefined
                    ? (row as Readonly<Record<string, unknown>>)
                    : zipParts(row, item);
            }),
            total: reply.total,
        };
    });

    server.put('/api/conventions/:family/documents/:id/terms', async (request) => {
        const session = requireSession(request);
        const family = familyOf(request);
        if (COMPOSITE_FAMILIES[family.key] !== undefined) {
            throw invalidRequest(
                `The terms of a ${family.key} convention are changed on its parts.`,
            );
        }
        const { id } = request.params as { id: string };
        const body = input(termsBodySchema, request.body);
        const read = await readConvention(session, family, id, body.party);
        if (read === undefined) {
            throw notFound(`There is no ${family.key} convention ${id}.`);
        }
        const row = read.row;
        // The service writes a convention under the session's acting party, so a
        // row of another party would be written as a change to the acting party's.
        const owner = text(row['party_id']);
        if (owner !== '' && owner !== session.party?.id) {
            throw invalidRequest(
                `The ${family.key} convention ${id} belongs to another party. Switch to it to change it.`,
            );
        }
        // The write lays the changes over the row read here, so a row that moved
        // on since the page read it would carry columns the person never saw.
        if (row['version'] !== body.version) {
            return {
                result: {
                    outcome: 'conflict',
                    code: 'version_conflict',
                    message: `The ${family.key} convention ${id} changed since it was read.`,
                    fields: [],
                },
                convention: null,
            };
        }
        const terms = await termsOf(session, kindCodeOf(family.key), row);
        const kindOf = new Map(
            terms.map((term) => [text(term['column']), text(term['sourceKind'])]),
        );
        if (
            MEMBER_CALENDARS[family.key] !== undefined &&
            Object.hasOwn(body.changes, MEMBER_CALENDAR_COLUMN)
        ) {
            throw invalidRequest(
                `The calendar of a ${family.key} convention is held as member calendars, which this screen does not write.`,
            );
        }
        const strangers = Object.keys(body.changes).filter((column) => !kindOf.has(column));
        if (strangers.length > 0) {
            throw invalidRequest(
                `Not terms of a ${family.key} convention: ${strangers.join(', ')}.`,
            );
        }
        const write: Record<string, unknown> = { ...row };
        for (const [column, value] of Object.entries(body.changes)) {
            write[column] = columnValue(kindOf.get(column) ?? '', value);
        }
        const reply = await session.client.callAuthenticated(
            `refdata.v1.${family.prefix}.put`,
            {
                change: {
                    write,
                    precondition: { kind: 'must_match_version', version: body.version },
                },
                intent: body.intent,
            },
            z.looseObject({ result: resultSchema }),
        );
        return { result: onTerm(reply.result, terms), convention: reply[family.entity] ?? null };
    });

    server.put('/api/conventions/:family', async (request) => {
        const session = requireSession(request);
        const family = familyOf(request);
        if (!family.writable) {
            throw invalidRequest(`The terms of ${family.key} conventions are not drawn yet.`);
        }
        const body = input(writeBodySchema, request.body);
        const reply = await session.client.callAuthenticated(
            `refdata.v1.${family.prefix}.put`,
            {
                change: {
                    write: body.write,
                    precondition:
                        body.version === null
                            ? { kind: 'must_not_exist', version: null }
                            : { kind: 'must_match_version', version: body.version },
                },
                intent: body.intent,
            },
            z.looseObject({ result: resultSchema }),
        );
        return { result: reply.result, convention: reply[family.entity] ?? null };
    });
}
