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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
import type { BondIssue } from '../domain/bond_issue.js';
import type { BondIssueCallDate } from '../domain/bond_issue_call_date.js';
import type { BondIssueConversionTarget } from '../domain/bond_issue_conversion_target.js';
import type { BondIssueLeg } from '../domain/bond_issue_leg.js';
import type { BondIssueLegAmortization } from '../domain/bond_issue_leg_amortization.js';
import type { BondIssueLegAmount } from '../domain/bond_issue_leg_amount.js';
import type { BondIssueLegRate } from '../domain/bond_issue_leg_rate.js';
import type { BondIssueLegSchedule } from '../domain/bond_issue_leg_schedule.js';
import type { BondIssueLegScheduleDate } from '../domain/bond_issue_leg_schedule_date.js';
import type { Structure } from '../domain/structure.js';
import type { StructureMember } from '../domain/structure_member.js';
import type { Trade } from '../domain/trade.js';
import type { TradeBooking } from '../domain/trade_booking.js';
import type { TradeIdentifier } from '../domain/trade_identifier.js';
import type { InstrumentBatch } from '../../../generated/trading/instrument_batch.js';
import type { Result } from '../../../utility/protocol.js';
import type { TradeEnvelopeData } from '../../../trading/payload.js';

/**
 * @brief Books a trade: its anchor, its booking, its first state, its
 * identifiers and its instrument.
 *
 * The rows are written in one transaction. The booking's trade id,
 * party and counterparty are taken from the anchor, so the caller states
 * them once.
 */
export interface BookTradeRequest {
    /**
     * @brief The trade's immutable facts.
     */
    anchor: Trade;
    /**
     * @brief Where the trade is booked. Its trade id, party and counterparty
     * are replaced by the anchor's.
     */
    booking: TradeBooking;
    /**
     * @brief The activity that books the trade, which names the transition
     * that starts its state: new_booking for a live trade, draft_capture for a
     * draft.
     */
    activity_type_code: string;
    /**
     * @brief Why the trade is a draft, when the activity books one. Empty for a
     * booking that goes live, because a concluded deal waits on nothing.
     */
    draft_reason_code: string;
    /**
     * @brief The trade's identifiers. The service states the trade id and the
     * activity id on each one, so the caller states the scheme and the value.
     */
    identifiers: TradeIdentifier[];
    /**
     * @brief The trade's instrument, as one array for each instrument table. The
     * service states the trade id, the trade type and the activity id on each
     * row. A row for a kind with no writer yet refuses the booking by name.
     */
    instruments: InstrumentBatch;
    /**
     * @brief The product the trade is booked as, as describe_product names it; empty when the caller states none, and the trade then records no product.
     */
    product_code: string;
    /**
     * @brief The form the product is booked in, native or scripted; stated with the product.
     */
    booking_form: string;
}

/**
 * @brief The outcome of booking a trade.
 */
export interface BookTradeResponse {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when
     * the trade id is already booked.
     */
    result: Result;
    /**
     * @brief The activity that booked the trade; absent when the booking was
     * refused.
     */
    activity_id: string | null;
}

/**
 * @brief Books a product type in a form it admits, from its native terms: in its native form as its own element, or in its scripted form as the ScriptedTrade its twin recipe reads over those terms.
 */
export interface BookProductRequest {
    /**
     * @brief The trade's anchor; the service states its trade type from the form.
     */
    anchor: Trade;
    /**
     * @brief The trade's booking, as book_trade takes it.
     */
    booking: TradeBooking;
    /**
     * @brief The activity that books the trade, as book_trade takes it.
     */
    activity_type_code: string;
    /**
     * @brief Why a draft is not live, as book_trade takes it.
     */
    draft_reason_code: string;
    /**
     * @brief The trade's identifiers, as book_trade takes them.
     */
    identifiers: TradeIdentifier[];
    /**
     * @brief The product type to book.
     */
    product_code: string;
    /**
     * @brief The form to book it in: native, or scripted.
     */
    booking_form: string;
    /**
     * @brief The script of the scripted form, where the product carries more than one; empty for its twin.
     */
    script_name: string;
    /**
     * @brief The product's native terms, as the rows of its own element.
     */
    instruments: InstrumentBatch;
}

/**
 * @brief The outcome of a product's booking.
 */
export interface BookProductResponse {
    /**
     * @brief The booking's outcome, as book_trade states it; form_not_offered when the product has no such form.
     */
    result: Result;
    /**
     * @brief The activity that booked the trade, when it was booked.
     */
    activity_id: string | null;
}

/**
 * @brief Takes a draft trade live: the activity that executes it, and the
 * state that activity moves it to.
 *
 * The activity, the state and the authorisation request join one
 * transaction, so an actual trade is never live without a request.
 */
export interface ExecuteTradeRequest {
    /**
     * @brief The draft to execute.
     */
    trade_id: string;
    /**
     * @brief The version the caller read. A draft that moved since is refused
     * rather than executed on terms nobody read.
     */
    expected_version: number;
    /**
     * @brief When the deal executed; the clock when absent.
     */
    occurred_at: string | null;
    /**
     * @brief Why the draft was executed.
     */
    change_reason_code: string;
    /**
     * @brief The note that goes with the reason.
     */
    change_commentary: string;
}

/**
 * @brief The outcome of executing a draft.
 */
export interface ExecuteTradeResponse {
    /**
     * @brief Outcome of the operation: conflict when the trade is not a draft or
     * has moved since the caller read it, not found when no such trade exists.
     */
    result: Result;
    /**
     * @brief The activity that executed the trade; absent when it was refused.
     */
    activity_id: string | null;
}

/**
 * @brief Completes a structure: its anchor, its legs, and the execution of
 * every leg, in one transaction.
 *
 * The legs are drafts when the request arrives. A completion that is refused
 * leaves every one of them a draft and writes no member, which is why the
 * structure, the members and the executions are one unit of work rather than
 * a sequence a caller drives.
 */
export interface CompleteStructureRequest {
    /**
     * @brief The structure to write. The service names it, so the caller states
     * the party, the kind and the template, and no reference.
     */
    structure: Structure;
    /**
     * @brief The legs the structure holds, in the order they are given. The
     * service states the structure id and the sequence number on each one.
     */
    legs: StructureMember[];
    /**
     * @brief How many legs the caller means to complete. A request whose list is
     * not this long is refused, so a truncated list never completes a structure
     * that is missing a leg.
     */
    leg_count: number;
    /**
     * @brief Why the structure is being completed.
     */
    change_reason_code: string;
    /**
     * @brief The note that goes with the reason.
     */
    change_commentary: string;
}

/**
 * @brief The outcome of completing a structure.
 */
export interface CompleteStructureResponse {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when the
     * structure is already made, conflict with code not_a_draft when a leg is not
     * a draft, not found when a leg is not booked.
     */
    result: Result;
    /**
     * @brief The structure written; absent when the completion was refused.
     */
    structure_id: string | null;
    /**
     * @brief The version the structure is at after the write, so a caller can
     * address the structure it just made.
     */
    structure_version: number;
}

/**
 * @brief Creates a bond issue with its legs, in one transaction.
 *
 * The issue is the security master. It is whole or absent: a refused child
 * write leaves no issue row. The issue is create-only. An issue that already
 * exists is answered with a conflict and the stored issue stays as it is:
 * already_exists when its terms equal the request, content_differs when they
 * do not. Each child row names its issue and leg, and the caller states them
 * once on the row.
 */
export interface PutBondIssueCompositeRequest {
    /**
     * @brief The security's terms.
     */
    issue: BondIssue;
    /**
     * @brief The issue's legs.
     */
    legs: BondIssueLeg[];
    /**
     * @brief The amounts of the legs: notionals, coupons and the like.
     */
    amounts: BondIssueLegAmount[];
    /**
     * @brief The rate terms of the legs.
     */
    rates: BondIssueLegRate[];
    /**
     * @brief The schedules of the legs.
     */
    schedules: BondIssueLegSchedule[];
    /**
     * @brief The dates of the schedules that state a date list.
     */
    schedule_dates: BondIssueLegScheduleDate[];
    /**
     * @brief The amortisation terms of the legs.
     */
    amortizations: BondIssueLegAmortization[];
    /**
     * @brief The dates on which the issuer may call the issue.
     */
    call_dates: BondIssueCallDate[];
    /**
     * @brief The securities a convertible issue converts into.
     */
    conversion_targets: BondIssueConversionTarget[];
}

/**
 * @brief The outcome of creating a bond issue.
 */
export interface PutBondIssueCompositeResponse {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when
     * the same issue is stored, and conflict with code content_differs when an
     * issue with this id or security id is stored with other terms.
     */
    result: Result;
}

/**
 * @brief One trade's anchor, its ORE identifier and its envelope, as an
 * export writes it.
 *
 * The trade's instrument is not here. The export carries it in the batch's
 * typed array for the table the trade type routes to, and every element of
 * that array names the trade id this item states, so a reader joins the two
 * without an element tag.
 */
export interface TradeExportItem {
    /**
     * @brief The trade's immutable facts.
     */
    anchor: Trade;
    /**
     * @brief The id the package names the trade by, which is the trade's own UUID.
     */
    ore_id: string;
    /**
     * @brief The ids of the trade's counterparty, netting set and portfolios, and the additional fields: the names and codes of those entities as context, beside any field the trade's source recorded. Absent when the trade has none.
     */
    envelope: TradeEnvelopeData | null;
}

/**
 * @brief Exports the trades under a taxonomy node.
 *
 * The node is a book, a portfolio or a business unit, resolved to its books on
 * the server; the trades are those booked in them.
 */
export interface ExportPortfolioRequest {
    /**
     * @brief The book, portfolio or business unit to export.
     */
    node_id: string;
    /**
     * @brief The first trade to export, in trade id order.
     */
    offset: number;
    /**
     * @brief The most trades to export.
     */
    limit: number;
}

/**
 * @brief The exported trades.
 */
export interface ExportPortfolioResponse {
    /**
     * @brief Whether the export ran.
     */
    success: boolean;
    /**
     * @brief Why the export failed, when it did.
     */
    message: string;
    /**
     * @brief The trades, in trade id order.
     */
    items: TradeExportItem[];
    /**
     * @brief The trades' instruments, one typed array per instrument entity and
     * per child table, every element keyed by its trade id.
     *
     * An instrument is not a field of the item above: a std::variant cannot cross
     * the wire, because the codec names no alternative, and an encoded payload
     * would be an untyped field. So the tag sits on the container: a reader takes
     * the trade's type from the anchor, routes it with instrument_table_for, and
     * joins the array that table names by the trade id.
     */
    instruments: InstrumentBatch;
}

/**
 * @brief Exports the trades booked in a set of books to object storage.
 *
 * The handler serialises the export items to MsgPack, compresses them with
 * gzip and uploads them, so a report run passes a storage key rather than the
 * trades through NATS.
 */
export interface ExportTradesToStorageRequest {
    /**
     * @brief The books whose trades to export.
     */
    book_ids: string[];
    /**
     * @brief The target bucket: the platform bucket, ores.
     */
    storage_bucket: string;
    /**
     * @brief The target key, such as reporting/runs/{instance_id}/trades.msgpack.
     */
    storage_key: string;
    /**
     * @brief The trades to write, or every trade of the books when empty.
     *
     * A run decides which trades its market can answer before it exports any and
     * writes only those, because an incomplete trade never reaches the engine.
     */
    trade_ids: string[];
}

/**
 * @brief The outcome of an export to storage.
 */
export interface ExportTradesToStorageResponse {
    /**
     * @brief Whether the export ran.
     */
    success: boolean;
    /**
     * @brief Why the export failed, when it did.
     */
    message: string;
    /**
     * @brief How many trades were written.
     */
    trade_count: number;
    /**
     * @brief The key written, echoed from the request.
     */
    storage_key: string;
    /**
     * @brief The version of each trade written, keyed by trade id.
     *
     * The blob holds the trades, so a reader of it needs no manifest to read them.
     * This is for the caller that holds a trade id and has to say which version of
     * that trade the export read: a report run writes the errors its engine raises,
     * and an error about a trade names the version the engine was given.
     */
    trade_versions: Record<string, number>;
}

/**
 * @brief The addresses one trade needs.
 */
export interface TradeRequirement {
    trade_id: string;
    /**
     * @brief The distinct addresses this trade needs, in ascending byte order; empty
     * when its instrument rows hold none, or when the caller cannot read them.
     */
    oresmd_uris: string[];
}

/**
 * @brief The market data a set of trades needs, as oresmd addresses.
 *
 * A run gathers the market data its trade set resolves to, and only trading can
 * read the addresses out of the trades: they sit in the instrument rows, which
 * this service owns. A set whose instrument rows hold no address resolves to
 * fewer requirements rather than to an error, which is the state an imported
 * trade is in until its names are resolved.
 */
export interface ResolveMarketDataRequirementsRequest {
    /**
     * @brief The trades whose requirements are read, as trade ids.
     */
    trade_ids: string[];
    /**
     * @brief The transaction time the trades are read at, as an ISO 8601 date or timestamp, or empty for the current rows.
     *
     * A trade's rows are read as they stood at this time, so a run repeats the
     * requirements it was priced from rather than the ones the trades hold today.
     */
    as_of: string | null;
}

export interface ResolveMarketDataRequirementsResponse {
    success: boolean;
    message: string;
    /**
     * @brief The distinct addresses the trades need, in ascending byte order.
     *
     * The union of the per-trade answer, for the caller that gathers market data and
     * has no use for which trade asked for what.
     */
    requirements: string[];
    /**
     * @brief What each trade the request named needs, one entry per trade, in the
     * order the request named them.
     *
     * A trade the request names twice answers once. A trade that names nothing keeps
     * its entry with no addresses; one the caller cannot read answers the same way,
     * because the store tells a caller who may not see a row nothing about why.
     */
    trade_requirements: TradeRequirement[];
}

/**
 * @brief Reads the instruments of a set of trades, as the export reads them.
 *
 * Each trade's type routes it to its instrument table, and the rows of that
 * table and of every child table beneath it come back keyed by trade id. A
 * composite trade brings the instruments of its components with it.
 */
export interface GetTradeInstrumentsRequest {
    /**
     * @brief The trades whose instruments to read.
     */
    trade_ids: string[];
}

/**
 * @brief The instruments of the trades the request named.
 */
export interface GetTradeInstrumentsResponse {
    /**
     * @brief Whether the read ran.
     */
    success: boolean;
    /**
     * @brief Why the read failed, when it did.
     */
    message: string;
    /**
     * @brief The trades' instruments, one typed array per instrument entity and
     * per child table, every element keyed by its trade id.
     */
    instruments: InstrumentBatch;
}

/**
 * @brief Asks which trades a set of books holds.
 *
 * A run decides which trades its market can answer before it exports any, so it
 * needs the set itself rather than the trades' contents. Asking for the ids
 * alone keeps that decision off the export, which writes a blob the run has not
 * earned yet.
 */
export interface ListBookTradeIdsRequest {
    /**
     * @brief The books whose trades to name.
     */
    book_ids: string[];
}

/**
 * @brief The trades one book holds.
 *
 * The set is stated per book because a caller that decides what a run may value
 * has to place every trade in its book: a trade is not merely complete, it is
 * complete in a book, and the book is the level a firm grants a mandate to. One
 * flat set would answer which trades there are and lose the level at which a
 * reader asks why one of them was left out.
 */
export interface BookTradeIds {
    /**
     * @brief The book the trades are booked in.
     */
    book_id: string;
    /**
     * @brief The trade ids the book holds, in ascending order so two reads of one
     * book read alike.
     *
     * A book that holds no trade has no entry in the answer rather than one with an
     * empty set: the absence is what tells a reader the book contributed nothing.
     */
    trade_ids: string[];
}

/**
 * @brief The trades each book holds.
 */
export interface ListBookTradeIdsResponse {
    /**
     * @brief Whether the read ran.
     */
    success: boolean;
    /**
     * @brief Why the read failed, when it did.
     */
    message: string;
    /**
     * @brief One entry per book that holds a trade, in ascending book order.
     *
     * A book that holds no trade has no entry, and a set of books with no trades
     * between them answers with none rather than with an error: an empty scope is
     * the definition's problem, which the run states when it gathers.
     */
    books: BookTradeIds[];
}

export const subjects = {
    book_trade_request: 'trading.v1.ops.book_trade',
    book_product_request: 'trading.v1.ops.book_product',
    execute_trade_request: 'trading.v1.ops.execute_trade',
    complete_structure_request: 'trading.v1.ops.complete_structure',
    put_bond_issue_composite_request: 'trading.v1.ops.put_bond_issue_composite',
    export_portfolio_request: 'trading.v1.ops.export_portfolio',
    export_trades_to_storage_request: 'trading.v1.ops.export_trades_to_storage',
    resolve_market_data_requirements_request: 'trading.v1.ops.resolve_market_data_requirements',
    get_trade_instruments_request: 'trading.v1.ops.get_trade_instruments',
    list_book_trade_ids_request: 'trading.v1.ops.list_book_trade_ids',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    book_trade_request: true,
    book_product_request: true,
    execute_trade_request: true,
    complete_structure_request: true,
    put_bond_issue_composite_request: true,
    export_portfolio_request: true,
    export_trades_to_storage_request: true,
    resolve_market_data_requirements_request: true,
    get_trade_instruments_request: true,
    list_book_trade_ids_request: true,
} as const;
