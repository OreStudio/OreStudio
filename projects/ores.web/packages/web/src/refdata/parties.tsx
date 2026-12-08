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

import { useEffect, useState, type ReactNode } from 'react';
import { useParams } from 'react-router';
import {
    wireTimestamp,
    type HistoryVersion,
    type TimelineEvent,
} from '@ores/wire-protocol/browser';
import { useQuery, useQueryClient } from '@tanstack/react-query';
import type { RecordRow } from '../api/client.js';
import { api } from '../api/client.js';
import { productApprovals } from '../api/productApprovals.js';
import { productPath } from '../api/products.js';
import { useHolds } from '../access/holds.js';
import { actorPathFor } from '../access/PeoplePage.js';
import { useActorPictures, usePeopleDirectory } from '../access/PersonRef.js';
import { timelineEntryKey, Timeline } from '../timeline/Timeline.js';
import { type WatchedEntity } from '../events/EntityEvents.js';
import { useEntityChanges } from '../events/useEntityChanges.js';
import { useLoadState } from '../events/useLoadState.js';
import { RefreshButton } from '../ui/RefreshButton.js';
import { useChangedRows } from './changedRows.js';
import { useActingPartyId } from '../session/SessionProvider.js';
import { Button, Notice } from '../ui/Primitives.js';
import { useTranslation } from '../i18n/Provider.js';
import { Flag, FlaggedCode } from '../images/flags.js';
import { useAreaParts, useAreaRoot } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import { WorkflowMenu } from '../shell/WorkflowMenu.js';
import { imageUrl } from '../ui/Images.js';
import { mailtoLink, webLink } from '../ui/links.js';
import { ProductSetPanel, writeProductSet } from './ProductSetPanel.js';
import { RecordList, useRecordSource } from './RecordList.js';
import { useRecordStore } from './store.js';
import {
    ClassifiedValue,
    LinkPanel,
    markStale,
    PartsPanel,
    RecordDetails,
    RecordDialog,
    RecordGate,
    RecordHeader,
    RevertDialog,
    show,
    useRecordPermissions,
    useMayRead,
    useRecordTabs,
    useRecords,
    type FieldSpec,
} from './records.js';

const PARTIES = 'parties';
const IDENTIFIERS = 'party-identifiers';
const CONTACTS = 'party-contacts';
const UNITS = 'business-units';
const APPROVALS = 'party-product-types';

/** Why an approval changes: the person corrected what the record states. */
const RECTIFICATION = 'common.rectification';

/** The address of a party's page. */
export function partyPath(id: string): string {
    return `${PATHS.parties}/${encodeURIComponent(id)}`;
}

/** The party fields a person edits, in form order, with the names the history gives them. */
export const PARTY_FIELDS: readonly FieldSpec[] = [
    { field: 'short_code', history: 'Short Code', kind: { kind: 'text', max: 100 } },
    { field: 'full_name', history: 'Full Name', kind: { kind: 'text' } },
    {
        field: 'transliterated_name',
        history: 'Transliterated Name',
        kind: { kind: 'text' },
        optional: true,
    },
    { field: 'codename', history: 'Codename', kind: { kind: 'text', max: 100 }, fixed: true },
    {
        field: 'party_category',
        history: 'Party Category',
        kind: { kind: 'text', max: 100 },
        fixed: true,
    },
    {
        field: 'party_type',
        history: 'Party Type',
        kind: { kind: 'classification', list: 'party-type' },
    },
    { field: 'status', history: 'Status', kind: { kind: 'classification', list: 'party-status' } },
    {
        field: 'parent_party_id',
        history: 'Parent Party ID',
        kind: { kind: 'record', resource: PARTIES, value: 'id', label: 'full_name' },
        optional: true,
        pathOf: partyPath,
    },
    {
        field: 'business_center_code',
        history: 'Business Center Code',
        kind: { kind: 'record', resource: 'business-centres', value: 'code', label: 'name' },
        flag: 'businessCentre',
    },
    {
        field: 'image_id',
        history: 'Image ID',
        kind: { kind: 'image' },
        optional: true,
        labelKey: 'refdata.parties.logo',
    },
    {
        field: 'is_registration_default',
        history: 'Is Registration Default',
        kind: { kind: 'bool' },
    },
];

const IDENTIFIER_FIELDS: readonly FieldSpec[] = [
    {
        field: 'id_scheme',
        history: 'ID Scheme',
        kind: { kind: 'record', resource: 'party-id-schemes', value: 'code', label: 'name' },
    },
    { field: 'id_value', history: 'ID Value', kind: { kind: 'text', max: 200 } },
    { field: 'description', history: 'Description', kind: { kind: 'text' }, blank: true },
];

const CONTACT_FIELDS: readonly FieldSpec[] = [
    {
        field: 'contact_type',
        history: 'Contact Type',
        kind: { kind: 'classification', list: 'contact-type' },
    },
    { field: 'street_line_1', history: 'Street Line 1', kind: { kind: 'text' }, blank: true },
    { field: 'street_line_2', history: 'Street Line 2', kind: { kind: 'text' }, blank: true },
    { field: 'city', history: 'City', kind: { kind: 'text' }, blank: true },
    { field: 'state', history: 'State', kind: { kind: 'text' }, blank: true },
    { field: 'postal_code', history: 'Postal Code', kind: { kind: 'text', max: 20 }, blank: true },
    {
        field: 'country_code',
        history: 'Country Code',
        kind: { kind: 'text', max: 3 },
        blank: true,
        flag: 'country',
    },
    { field: 'phone', history: 'Phone', kind: { kind: 'text', max: 50 }, blank: true },
    { field: 'email', history: 'Email', kind: { kind: 'text', max: 254 }, blank: true },
    { field: 'web_page', history: 'Web Page', kind: { kind: 'text', max: 500 }, blank: true },
    { field: 'is_primary', history: 'Is Primary', kind: { kind: 'bool' } },
];

const UNIT_FIELDS: readonly FieldSpec[] = [
    { field: 'unit_name', history: 'Unit Name', kind: { kind: 'text' } },
    { field: 'unit_code', history: 'Unit Code', kind: { kind: 'text', max: 100 } },
    {
        field: 'business_centre_code',
        history: 'Business Centre Code',
        kind: { kind: 'record', resource: 'business-centres', value: 'code', label: 'name' },
        flag: 'businessCentre',
        blank: true,
    },
    {
        field: 'unit_type_id',
        history: 'Unit Type ID',
        kind: { kind: 'record', resource: 'business-unit-types', value: 'id', label: 'name' },
        optional: true,
    },
    { field: 'status', history: 'Status', kind: { kind: 'text', max: 50 } },
];

/** The fields a write needs that no form edits, carried over from the record read. */
const PARTY_KEPT = ['id'];

/** An address that opens in the person's mail or browser when it is one, and plain text when it is not. */
function Address({
    text,
    link,
}: {
    readonly text: string;
    readonly link: { readonly href?: string; readonly external?: boolean };
}): ReactNode {
    if (text === '') {
        return <span className="text-ink-faint">—</span>;
    }
    return link.href === undefined ? (
        <>{text}</>
    ) : (
        <a
            href={link.href}
            {...(link.external === true ? { target: '_blank', rel: 'noopener noreferrer' } : {})}
            className="underline decoration-line-strong underline-offset-2 hover:decoration-accent"
        >
            {text}
        </a>
    );
}

/**
 * The tenant's parties: one page at a time, searched and sorted on the server.
 * A party is made of several kinds of record, so a row opens its page. A new
 * party is provisioned by a workflow, listed in the Workflows menu, because
 * provisioning also publishes the party's data and links its accounts.
 */
export function PartiesPage(): ReactNode {
    const { t } = useTranslation();
    const source = { ...useRecordSource(PARTIES), mayAdd: false };
    return (
        <RecordList
            source={source}
            title={t('parties.title')}
            lead={t('parties.description')}
            crumbs={useAreaParts('refdata', t('parties.title'))}
            keyOf={(row) => show(row['id'])}
            pathOf={(row) => partyPath(show(row['id']))}
            actions={<WorkflowMenu on="parties" />}
            columns={[
                {
                    id: 'short_code',
                    header: t('refdata.fields.short_code'),
                    cell: (row) => show(row['short_code']),
                    mono: true,
                    sort: 'short_code',
                },
                {
                    id: 'full_name',
                    header: t('refdata.fields.full_name'),
                    cell: (row) => show(row['full_name']),
                    sort: 'full_name',
                },
                {
                    id: 'party_category',
                    header: t('refdata.fields.party_category'),
                    cell: (row) => show(row['party_category']),
                    sort: 'party_category',
                },
                {
                    id: 'party_type',
                    header: t('refdata.fields.party_type'),
                    cell: (row) => (
                        <ClassifiedValue list="party-type" code={show(row['party_type'])} />
                    ),
                    sort: 'party_type',
                },
                {
                    id: 'status',
                    header: t('refdata.fields.status'),
                    cell: (row) => (
                        <ClassifiedValue list="party-status" code={show(row['status'])} />
                    ),
                    sort: 'status',
                },
                {
                    id: 'business_center_code',
                    header: t('refdata.fields.business_center_code'),
                    cell: (row) => show(row['business_center_code']),
                    sort: 'business_center_code',
                    flag: {
                        source: 'businessCentre',
                        code: (row) => show(row['business_center_code']),
                    },
                },
            ]}
        />
    );
}

/**
 * One party, made of several kinds of record. Each aspect is a tab, and each
 * card or table on it is changed in a dialog. Opening a party reads only that
 * party; the tabs read what they show.
 */
export function PartyPage(): ReactNode {
    const { id } = useParams();
    return (
        <RecordGate resource={PARTIES} recordKey={id ?? ''} listPath={PATHS.parties}>
            {(row) => <PartyBody row={row} />}
        </RecordGate>
    );
}

/** The names a link panel offers, read when the tab that needs them is open and not before. */
function namesOf(
    rows: readonly RecordRow[] | undefined,
    value: string,
    label: string,
): readonly { readonly value: string; readonly label: string }[] {
    return (rows ?? []).map((row) => ({ value: show(row[value]), label: show(row[label]) }));
}

/** The countries and the currencies a party works in, each panel drawn for a reader of its kind. */
function Memberships({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const mayRead = useMayRead();
    const countries = useRecords('countries');
    const currencies = useRecords('currencies');
    return (
        <div className="space-y-4">
            {mayRead('party-countries') && (
                <LinkPanel
                    title={t('refdata.parties.countries')}
                    junction="party-countries"
                    parentField="party_id"
                    parentValue={partyId}
                    childField="country_alpha2_code"
                    flag="country"
                    choices={namesOf(countries.data, 'alpha2_code', 'name')}
                />
            )}
            {mayRead('party-currencies') && (
                <LinkPanel
                    title={t('refdata.parties.currencies')}
                    junction="party-currencies"
                    parentField="party_id"
                    parentValue={partyId}
                    childField="currency_iso_code"
                    flag="currency"
                    choices={namesOf(currencies.data, 'iso_code', 'name')}
                />
            )}
        </div>
    );
}

/** The counterparties a party may trade with. */
function TradingCounterparties({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const counterparties = useRecords('counterparties');
    return (
        <LinkPanel
            title={t('refdata.parties.counterparties')}
            junction="party-counterparties"
            parentField="party_id"
            parentValue={partyId}
            childField="counterparty_id"
            choices={namesOf(counterparties.data, 'id', 'full_name')}
        />
    );
}

/** The record a party's history entry came from, by name and not by identifier. */
const RECORD_KEYS: Readonly<Record<string, { readonly name: string; readonly field: string }>> = {
    'ores.refdata.party': { name: 'party', field: 'Short Code' },
    'ores.refdata.party_identifier': { name: 'identifier', field: 'ID Value' },
    'ores.refdata.party_contact_information': { name: 'contact', field: 'Contact Type' },
    'ores.refdata.business_unit': { name: 'unit', field: 'Unit Name' },
    'ores.refdata.party_country': { name: 'country', field: 'Country' },
    'ores.refdata.party_currency': { name: 'currency', field: 'Currency' },
    'ores.refdata.party_counterparty': { name: 'counterparty', field: 'Counterparty' },
};

/** A timeline entry as the version the revert dialog names. */
function versionOf(event: TimelineEvent): HistoryVersion {
    return {
        version: event.version,
        modifiedBy: event.actor,
        recordedAt: wireTimestamp(event.at),
        fields: [...event.fields],
        changes: [],
    };
}

/**
 * The story of a party: one rail for the party, its identifiers, its contacts
 * and its business units, under a chart of the events over time, with the
 * author's photo and link on each entry. A version of the party can be written
 * back by a person who may write it; the newest says it is the current one.
 */
function PartyHistory({
    row,
    onRevert,
}: {
    readonly row: RecordRow;
    readonly onRevert: ((version: HistoryVersion) => void) | undefined;
}): ReactNode {
    const { t } = useTranslation();
    const holds = useHolds();
    const pictureOf = useActorPictures();
    const { isService } = usePeopleDirectory();
    const id = show(row['id']);
    const story = useQuery({
        queryKey: ['timeline', 'party', id],
        queryFn: () => api.timeline('party', id),
    });
    const newEntries = useChangedRows(
        'party-history',
        story.data?.events ?? [],
        (event) => timelineEntryKey(event),
        { dataUpdatedAt: story.dataUpdatedAt, isPlaceholder: story.isPlaceholderData },
    );
    if (story.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (story.isError) {
        return <Notice tone="error">{story.error.message}</Notice>;
    }
    return (
        <Timeline
            timeline={story.data}
            actorPath={actorPathFor(holds('iam::accounts:read'))}
            actorPicture={pictureOf}
            isService={isService}
            marked={newEntries}
            hideUnchanged
            recordName={(event) => {
                const record = RECORD_KEYS[event.entityType];
                if (record === undefined) return undefined;
                const named = event.fields.find((field) => field.name === record.field)?.value;
                return [t(`refdata.parties.record.${record.name}`), named]
                    .filter((part) => part !== undefined && part !== '')
                    .join(' ');
            }}
            renderActions={(event) =>
                onRevert !== undefined &&
                event.entityType === 'ores.refdata.party' &&
                event.version < row.version ? (
                    <div className="mt-2 flex justify-end">
                        <Button size="sm" onClick={() => onRevert(versionOf(event))}>
                            {t('history.revertTo', { version: String(event.version) })}
                        </Button>
                    </div>
                ) : undefined
            }
        />
    );
}

/**
 * What a party's page shows, for the change news to be heard about it.
 *
 * The party and its parts are named by their events collections. A link names
 * its party in its key, so the page hears only of its own party's links; the
 * parts are keyed by something else and make the page stale for any party's.
 */
function partyWatches(row: RecordRow): readonly WatchedEntity[] {
    const id = show(row['id']);
    return [
        {
            component: 'refdata',
            entity: 'parties',
            record: { short_code: show(row['short_code']) },
        },
        { component: 'refdata', entity: 'party_identifiers' },
        { component: 'refdata', entity: 'party_contact_informations' },
        { component: 'refdata', entity: 'business_units' },
        { component: 'refdata', entity: 'party_countries', record: { party_id: id } },
        { component: 'refdata', entity: 'party_currencies', record: { party_id: id } },
        { component: 'refdata', entity: 'party_counterparties', record: { party_id: id } },
        { component: 'refdata', entity: 'party_product_types', record: { party_id: id } },
    ];
}

/**
 * The reads a party's page shows, named by the start of their keys.
 *
 * Refresh reads these again and nothing else, and the load time under it is the
 * oldest of them. A pick list that only names a link is not one of them.
 */
function partyQueries(id: string): readonly (readonly string[])[] {
    return [
        ['records', PARTIES, 'key', id],
        ['records', IDENTIFIERS, id],
        ['records', CONTACTS, id],
        ['records', UNITS, id],
        ['records', 'party-countries', id],
        ['records', 'party-currencies', id],
        ['records', 'party-counterparties', id],
        ['records', APPROVALS],
        ['product-types'],
        ['timeline', 'party', id],
    ];
}

/**
 * A tab of the page. Once the person has opened it, it stays drawn and is hidden
 * while another is open, so leaving a tab never unmounts its reads and coming
 * back to it reads nothing.
 */
export function TabPane({
    name,
    tab,
    seen,
    children,
}: {
    readonly name: string;
    readonly tab: string;
    readonly seen: ReadonlySet<string>;
    readonly children: ReactNode;
}): ReactNode {
    if (tab !== name && !seen.has(name)) {
        return null;
    }
    return <div hidden={tab !== name}>{children}</div>;
}

function IdentifiersTab({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const identifiers = useRecords(IDENTIFIERS, partyId);
    return (
        <PartsPanel
            resource={IDENTIFIERS}
            titles={{
                add: t('refdata.parties.addPart.party-identifiers'),
                one: t('refdata.parties.editPart.party-identifiers'),
                remove: t('refdata.parties.removePart.party-identifiers'),
            }}
            entityType="ores.refdata.party_identifier"
            specs={IDENTIFIER_FIELDS}
            parentField="party_id"
            parent={partyId}
            rows={identifiers.data ?? []}
            error={identifiers.error?.message}
            lead={t('refdata.parties.identifiersLead')}
            columns={[
                {
                    header: t('refdata.fields.id_scheme'),
                    cell: (row) => show(row['id_scheme']),
                },
                {
                    header: t('refdata.fields.id_value'),
                    cell: (row) => show(row['id_value']),
                    mono: true,
                },
                {
                    header: t('refdata.fields.description'),
                    cell: (row) => show(row['description']),
                },
            ]}
            sort={(row) => `${show(row['id_scheme'])}${show(row['id_value'])}`}
        />
    );
}

function ContactsTab({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const contacts = useRecords(CONTACTS, partyId);
    return (
        <PartsPanel
            resource={CONTACTS}
            titles={{
                add: t('refdata.parties.addPart.party-contacts'),
                one: t('refdata.parties.editPart.party-contacts'),
                remove: t('refdata.parties.removePart.party-contacts'),
            }}
            entityType="ores.refdata.party_contact_information"
            specs={CONTACT_FIELDS}
            parentField="party_id"
            parent={partyId}
            rows={contacts.data ?? []}
            error={contacts.error?.message}
            initial={{ is_primary: 'false' }}
            columns={[
                {
                    header: t('refdata.fields.contact_type'),
                    cell: (row) => (
                        <ClassifiedValue list="contact-type" code={show(row['contact_type'])} />
                    ),
                },
                {
                    header: t('refdata.parties.address'),
                    cell: (row) =>
                        [show(row['street_line_1']), show(row['city']), show(row['postal_code'])]
                            .filter((part) => part !== '')
                            .join(', '),
                },
                {
                    header: t('refdata.fields.country_code'),
                    cell: (row) => (
                        <FlaggedCode source="country" code={show(row['country_code'])} />
                    ),
                },
                {
                    header: t('refdata.fields.phone'),
                    cell: (row) => show(row['phone']),
                },
                {
                    header: t('refdata.fields.email'),
                    cell: (row) => (
                        <Address text={show(row['email'])} link={mailtoLink(show(row['email']))} />
                    ),
                },
                {
                    header: t('refdata.fields.web_page'),
                    cell: (row) => (
                        <Address
                            text={show(row['web_page'])}
                            link={webLink(show(row['web_page']))}
                        />
                    ),
                },
            ]}
            sort={(row) => show(row['contact_type'])}
        />
    );
}

function UnitsTab({ partyId }: { readonly partyId: string }): ReactNode {
    const { t } = useTranslation();
    const units = useRecords(UNITS, partyId);
    return (
        <PartsPanel
            resource={UNITS}
            titles={{
                add: t('refdata.parties.addPart.business-units'),
                one: t('refdata.parties.editPart.business-units'),
                remove: t('refdata.parties.removePart.business-units'),
            }}
            entityType="ores.refdata.business_unit"
            specs={UNIT_FIELDS}
            parentField="party_id"
            parent={partyId}
            keep={['parent_business_unit_id']}
            rows={units.data ?? []}
            error={units.error?.message}
            lead={t('refdata.parties.unitsLead')}
            columns={[
                {
                    header: t('refdata.fields.unit_name'),
                    cell: (row) => show(row['unit_name']),
                },
                {
                    header: t('refdata.fields.unit_code'),
                    cell: (row) => show(row['unit_code']),
                    mono: true,
                },
                {
                    header: t('refdata.fields.business_centre_code'),
                    cell: (row) => (
                        <FlaggedCode
                            source="businessCentre"
                            code={show(row['business_centre_code'])}
                        />
                    ),
                },
                {
                    header: t('refdata.fields.status'),
                    cell: (row) => show(row['status']),
                },
            ]}
            sort={(row) => show(row['unit_code'])}
        />
    );
}

/**
 * The product types the party permits, which every desk and book of the party
 * narrows in turn. The set is staged: /Change/ opens it, and /Save/ writes the
 * party's state and its set together.
 */
function ApprovalsTab({
    row,
    partyId,
}: {
    readonly row: RecordRow;
    readonly partyId: string;
}): ReactNode {
    const { t } = useTranslation();
    const store = useRecordStore();
    const queries = useQueryClient();
    const mayWriteParty = useRecordPermissions(PARTIES).write;
    const mayWriteSet = useRecordPermissions(APPROVALS).write;
    const sets = useRecords(APPROVALS);
    const rows = (sets.data ?? []).filter((row) => show(row['party_id']) === partyId);
    const catalogue = useQuery({
        queryKey: ['product-types'],
        queryFn: productApprovals.productTypes,
    });
    const restricts = show(row['restricts_product_types']) === 'true';
    const acting = useActingPartyId();

    // A session reads the set of the party it acts in and no other, so the rows
    // of another party are absent and not empty: the panel says so and does not
    // draw a party that states a set as one that permits nothing.
    if (acting !== undefined && acting !== partyId) {
        return (
            <section className="rounded-md border border-line">
                <header className="border-b border-line px-4 py-2">
                    <h3 className="text-sm font-medium">{t('refdata.parties.approvals.title')}</h3>
                </header>
                <div className="space-y-3 px-4 py-3">
                    <p className="text-sm text-ink-muted">{t('refdata.parties.approvals.lead')}</p>
                    <Notice>
                        {t('refdata.parties.approvals.otherParty', {
                            name: show(row['full_name']),
                        })}
                    </Notice>
                </div>
            </section>
        );
    }

    if (catalogue.isPending) {
        return (
            <p className="text-sm text-ink-muted" role="status">
                {t('common.loading')}
            </p>
        );
    }
    if (catalogue.isError) {
        return <Notice tone="error">{catalogue.error.message}</Notice>;
    }
    if (sets.isError) {
        return <Notice tone="error">{sets.error.message}</Notice>;
    }

    return (
        <ProductSetPanel
            title={t('refdata.parties.approvals.title')}
            lead={t('refdata.parties.approvals.lead')}
            catalogue={catalogue.data}
            rows={rows}
            childField="product_type_code"
            restricts={restricts}
            mayWrite={mayWriteParty && mayWriteSet}
            words={{
                all: t('refdata.parties.approvals.all'),
                set: t('refdata.parties.approvals.set'),
            }}
            pathOf={productPath}
            empty={t('refdata.parties.approvals.empty')}
            hint={t('refdata.parties.approvals.hint')}
            onSave={async (change) => {
                await writeProductSet(store, {
                    junction: APPROVALS,
                    parentField: 'party_id',
                    parent: partyId,
                    childField: 'product_type_code',
                    reason: { reasonCode: RECTIFICATION, commentary: '' },
                    change,
                    flipsFlag: change.restrict !== restricts,
                    writeFlag: async () => {
                        await store.save(PARTIES, {
                            write: { ...row, restricts_product_types: change.restrict },
                            version: row.version,
                            reasonCode: RECTIFICATION,
                            commentary: '',
                        });
                    },
                });
                markStale(queries, [
                    ['records', APPROVALS],
                    ['records', PARTIES, 'key', partyId],
                ]);
            }}
        />
    );
}

function PartyBody({ row }: { readonly row: RecordRow }): ReactNode {
    const { t } = useTranslation();
    const id = show(row['id']);
    const name = show(row['full_name']);
    const may = useRecordPermissions(PARTIES);
    const mayRead = useMayRead();
    const root = useAreaRoot('refdata');
    // A tab the reader may not read is not drawn. History is always drawn, and
    // its timeline says what it cannot answer.
    const { tab, bar } = useRecordTabs({
        label: name,
        tabs: [
            'details',
            ...(mayRead(IDENTIFIERS) ? ['identifiers'] : []),
            ...(mayRead(CONTACTS) ? ['contacts'] : []),
            ...(mayRead('party-countries') || mayRead('party-currencies') ? ['memberships'] : []),
            ...(mayRead(UNITS) ? ['centres'] : []),
            ...(mayRead('party-counterparties') ? ['counterparties'] : []),
            ...(mayRead(APPROVALS) ? ['approvals'] : []),
            'history',
        ],
    });
    const [seen, setSeen] = useState<ReadonlySet<string>>(() => new Set([tab]));
    useEffect(() => {
        setSeen((before) => (before.has(tab) ? before : new Set(before).add(tab)));
    }, [tab]);
    const [editing, setEditing] = useState(false);
    const [reverting, setReverting] = useState<HistoryVersion | null>(null);
    const image = show(row['image_id']);
    const queries = useQueryClient();
    // The page never reloads by itself: a change makes Refresh stale, and one
    // Refresh reads the record, its parts and its history again.
    const load = useLoadState(partyQueries(id));
    const news = useEntityChanges(partyWatches(row), load);
    const refreshPage = (): void => {
        for (const key of partyQueries(id)) {
            void queries.invalidateQueries({ queryKey: key });
        }
    };
    const pane = (name: string, children: ReactNode): ReactNode => (
        <TabPane name={name} tab={tab} seen={seen}>
            {children}
        </TabPane>
    );

    return (
        <div className="space-y-4">
            <RecordHeader
                crumbs={[
                    ...root,
                    { label: t('parties.title'), to: PATHS.parties },
                    { label: name },
                ]}
                title={name}
                recordKey={show(row['short_code'])}
                version={null}
                access={null}
                own={<RefreshButton onClick={refreshPage} load={load} news={news} />}
                {...(image === '' ? {} : { mark: <Flag src={imageUrl(image)} size="lg" /> })}
            />
            {bar}
            {pane(
                'details',
                <RecordDetails
                    specs={PARTY_FIELDS}
                    row={row}
                    heading={{
                        title: t('refdata.parties.card'),
                        onEdit: may.write ? () => setEditing(true) : undefined,
                    }}
                />,
            )}
            {pane('identifiers', <IdentifiersTab partyId={id} />)}
            {pane('contacts', <ContactsTab partyId={id} />)}
            {pane('memberships', <Memberships partyId={id} />)}
            {pane('centres', <UnitsTab partyId={id} />)}
            {pane('counterparties', <TradingCounterparties partyId={id} />)}
            {pane('approvals', <ApprovalsTab row={row} partyId={id} />)}
            {pane(
                'history',
                <PartyHistory
                    row={row}
                    onRevert={may.write ? (version) => setReverting(version) : undefined}
                />,
            )}
            {editing && (
                <RecordDialog
                    title={t('refdata.parties.editTitle', { name })}
                    resource={PARTIES}
                    specs={PARTY_FIELDS}
                    row={row}
                    keep={PARTY_KEPT}
                    onClose={() => setEditing(false)}
                />
            )}
            {reverting !== null && (
                <RevertDialog
                    resource={PARTIES}
                    specs={PARTY_FIELDS}
                    row={row}
                    version={reverting}
                    keep={PARTY_KEPT}
                    onClose={() => setReverting(null)}
                />
            )}
        </div>
    );
}
