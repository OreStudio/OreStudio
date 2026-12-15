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

import { useQuery } from '@tanstack/react-query';
import { createContext, useContext, useMemo, useState, type ReactNode } from 'react';
import { Link } from 'react-router';
import type { BookLineInput, BookRaise, PortfolioLineInput } from '@ores/wire-protocol/browser';
import type { Book } from '@ores/wire-protocol/generated/refdata/domain/book';
import type { Portfolio } from '@ores/wire-protocol/generated/refdata/domain/portfolio';
import { books } from '../api/books.js';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Notice } from '../ui/Primitives.js';
import { BOOKS, PORTFOLIOS } from './bookStructure.js';
import { useRegistry } from './records.js';
import { RecordStoreProvider, refdataStore, type RecordStore } from './store.js';

type Fields = Readonly<Record<string, unknown>>;
type Operation = 'put' | 'delete';

const text = (value: unknown): string =>
    value === null || value === undefined ? '' : String(value);
const optional = (value: unknown): string | null => (text(value) === '' ? null : text(value));

/** A book, as a record screen holds it, as one line of a request. */
export function bookLineOf(
    operation: Operation,
    row: Fields,
    version: number | null,
): BookLineInput {
    return {
        operation,
        entityId: text(row['id']),
        baseVersion: version ?? 0,
        partyId: text(row['party_id']),
        name: text(row['name']),
        description: text(row['description']),
        parentPortfolioId: text(row['parent_portfolio_id']),
        ownerUnitId: optional(row['owner_unit_id']),
        functionalCurrency: text(row['functional_currency']),
        glAccountRef: text(row['gl_account_ref']),
        costCenter: text(row['cost_center']),
        bookStatus: text(row['book_status']),
        regulatoryBookType: text(row['regulatory_book_type']),
        bookPurposeType: text(row['book_purpose_type']),
        ledgerFeedType: text(row['ledger_feed_type']),
        valuationRoute: text(row['valuation_route']),
        isSweepable: row['is_sweepable'] === true,
        restrictsProductTypes: row['restricts_product_types'] === true,
        ratesCentreCode: text(row['rates_centre_code']),
        sandboxId: optional(row['sandbox_id']),
    };
}

/** A portfolio, as a record screen holds it, as one line of a request. */
export function portfolioLineOf(
    operation: Operation,
    row: Fields,
    version: number | null,
): PortfolioLineInput {
    return {
        operation,
        entityId: text(row['id']),
        baseVersion: version ?? 0,
        partyId: text(row['party_id']),
        name: text(row['name']),
        description: text(row['description']),
        parentPortfolioId: optional(row['parent_portfolio_id']),
        ownerUnitId: optional(row['owner_unit_id']),
        purposeType: text(row['purpose_type']),
        aggregationCcy: text(row['aggregation_ccy']),
        isVirtual: row['is_virtual'] === true,
        status: text(row['status']),
        sandboxId: optional(row['sandbox_id']),
    };
}

/** A book as the direct write reads it: the columns of the line, named as the row names them. */
function bookWriteOf(line: BookLineInput): Book {
    return {
        id: line.entityId,
        party_id: line.partyId,
        name: line.name,
        description: line.description,
        parent_portfolio_id: line.parentPortfolioId,
        owner_unit_id: line.ownerUnitId,
        functional_currency: line.functionalCurrency,
        gl_account_ref: line.glAccountRef,
        cost_center: line.costCenter,
        book_status: line.bookStatus,
        regulatory_book_type: line.regulatoryBookType,
        book_purpose_type: line.bookPurposeType,
        ledger_feed_type: line.ledgerFeedType,
        valuation_route: line.valuationRoute,
        is_sweepable: line.isSweepable,
        restricts_product_types: line.restrictsProductTypes,
        rates_centre_code: line.ratesCentreCode,
        sandbox_id: line.sandboxId,
    } as unknown as Book;
}

/** A portfolio as the direct write reads it. */
function portfolioWriteOf(line: PortfolioLineInput): Portfolio {
    return {
        id: line.entityId,
        party_id: line.partyId,
        name: line.name,
        description: line.description,
        parent_portfolio_id: line.parentPortfolioId,
        owner_unit_id: line.ownerUnitId,
        purpose_type: line.purposeType,
        aggregation_ccy: line.aggregationCcy,
        is_virtual: line.isVirtual,
        status: line.status,
        sandbox_id: line.sandboxId,
    } as unknown as Portfolio;
}

/** What became of a change: a request another person decides, or a write made at once. */
export type ProposalOutcome =
    { readonly kind: 'raised'; readonly requestId: string } | { readonly kind: 'written' };

/**
 * Whether the server raised nothing because the lines need no request. The
 * policy names no part for a change to a column it does not guard, and such a
 * change is a direct write. A refused line is not this case: its reason is the
 * error the dialog shows, because the maker has something to correct. The
 * direct write is a second call, and the server gates it again, so a policy
 * that changed between the two calls refuses the write and nothing is lost.
 */
function needsNoRequest(raised: BookRaise): boolean {
    if (raised.requestId !== null) return false;
    if (raised.partCodes.length > 0 || raised.lines.some((line) => line.refusal !== '')) {
        throw new Error(
            raised.lines.find((line) => line.refusal !== '')?.refusal ??
                (raised.refusalMessage !== '' ? raised.refusalMessage : raised.refusalCode),
        );
    }
    return true;
}

function written(outcome: {
    readonly success: boolean;
    readonly code: string;
    readonly message: string;
}): void {
    if (!outcome.success) {
        throw new Error(outcome.message === '' ? outcome.code : outcome.message);
    }
}

/** The longest reason a request takes. A longer commentary is refused, so no word of it is lost. */
const MAX_REASON = 500;

const raisedAs = (requestId: string): ProposalOutcome => ({ kind: 'raised', requestId });

const KIND_OF: Readonly<Record<string, 'book' | 'portfolio'>> = {
    [BOOKS]: 'book',
    [PORTFOLIOS]: 'portfolio',
};

/**
 * The store of the book and portfolio screens. It reads as the refdata store
 * reads. A write to a book or a portfolio raises one request with one line,
 * and the record stands as it was until the request is approved. A change the
 * policy names no part for needs no request, and is written at once. The
 * reason of the request is what the person wrote, or a sentence that names the
 * change when they wrote nothing.
 */
export function proposalStore(
    t: (key: string, values?: Readonly<Record<string, string>>) => string,
    onOutcome: (outcome: ProposalOutcome | null) => void,
): RecordStore {
    const raise = async (
        resource: string,
        operation: Operation,
        row: Fields,
        version: number | null,
        reasonCode: string,
        commentary: string,
    ): Promise<void> => {
        // What the screen said of the last change no longer holds once a new one starts.
        onOutcome(null);
        if (commentary.trim().length > MAX_REASON) {
            throw new Error(t('refdata.proposals.reasonTooLong'));
        }
        const verb = operation === 'delete' ? 'remove' : version === null ? 'add' : 'change';
        const reason =
            commentary.trim() !== ''
                ? commentary.trim()
                : t(`refdata.proposals.reason.${verb}.${KIND_OF[resource] ?? 'book'}`, {
                      name: text(row['name']),
                  });
        const intent = { reason_code: reasonCode, commentary: commentary.trim() };
        if (resource === BOOKS) {
            const line = bookLineOf(operation, row, version);
            const raised = await api.raiseBookChanges({ reason, lines: [line] });
            if (raised.requestId !== null) return onOutcome(raisedAs(raised.requestId));
            if (needsNoRequest(raised) && operation === 'put') {
                written(await books.writeBook(bookWriteOf(line), version, intent));
                return onOutcome({ kind: 'written' });
            }
        } else {
            const line = portfolioLineOf(operation, row, version);
            const raised = await api.raisePortfolioChanges({ reason, lines: [line] });
            if (raised.requestId !== null) return onOutcome(raisedAs(raised.requestId));
            if (needsNoRequest(raised) && operation === 'put') {
                written(await books.writePortfolio(portfolioWriteOf(line), version, intent));
                return onOutcome({ kind: 'written' });
            }
        }
        throw new Error(t('refdata.proposals.nothingRaised'));
    };
    return {
        ...refdataStore,
        proposes: true,
        save: (resource, input) =>
            resource in KIND_OF
                ? raise(
                      resource,
                      'put',
                      input.write,
                      input.version,
                      input.reasonCode,
                      input.commentary,
                  )
                : refdataStore.save(resource, input),
        remove: async (resource, input) => {
            if (!(resource in KIND_OF)) return refdataStore.remove(resource, input);
            const row = await refdataStore.record(resource, text(input.key['id']));
            return raise(
                resource,
                'delete',
                row,
                input.version ?? row.version,
                input.reasonCode,
                input.commentary,
            );
        },
    };
}

/**
 * Whether the signed-in person may propose a change to a book or a portfolio.
 * The registry names the kind as not writable, because no direct write to it
 * stands, so the permission is read here and not from the shared record parts.
 */
export function useMayPropose(resource: string): {
    readonly write: boolean;
    readonly remove: boolean;
} {
    const registry = useRegistry();
    const access = useQuery({ queryKey: ['my-access'], queryFn: api.myAccess });
    const entry = registry.data?.find((candidate) => candidate.key === resource);
    const codes = new Set((access.data?.roles ?? []).flatMap((role) => role.permissionCodes));
    const holds = (code: string): boolean =>
        codes.has('*') || codes.has('refdata::*') || codes.has(code);
    if (entry === undefined) return { write: false, remove: false };
    return { write: holds(entry.writePermission), remove: holds(entry.deletePermission) };
}

const OutcomeContext = createContext<ProposalOutcome | null>(null);

/**
 * Makes every write under it to a book or a portfolio a proposal, and keeps
 * what became of the last one so the screen can say it.
 */
export function BookStructureProposals({ children }: { readonly children: ReactNode }): ReactNode {
    const { t } = useTranslation();
    const [outcome, setOutcome] = useState<ProposalOutcome | null>(null);
    const store = useMemo(() => proposalStore(t, setOutcome), [t]);
    return (
        <RecordStoreProvider store={store}>
            <OutcomeContext value={outcome}>{children}</OutcomeContext>
        </RecordStoreProvider>
    );
}

/**
 * What became of the last change made on this screen: the request raised, with
 * the way to follow it (ES-PROPOSE-02), or that the change was written at once.
 */
export function ProposalRaised(): ReactNode {
    const { t } = useTranslation();
    const outcome = useContext(OutcomeContext);
    if (outcome === null) return null;
    if (outcome.kind === 'written') {
        return <Notice tone="success">{t('refdata.proposals.written')}</Notice>;
    }
    return (
        <Notice tone="success">
            <span className="mr-2">{t('refdata.proposals.raised')}</span>
            <Link to={`/requests/${outcome.requestId}`} className="underline">
                {t('refdata.proposals.follow')}
            </Link>
        </Notice>
    );
}
