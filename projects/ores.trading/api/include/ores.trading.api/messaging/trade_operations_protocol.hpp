/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_TRADING_API_MESSAGING_TRADE_OPERATIONS_PROTOCOL_HPP
#define ORES_TRADING_API_MESSAGING_TRADE_OPERATIONS_PROTOCOL_HPP

#include "ores.trading.api/domain/bond_issue.hpp"
#include "ores.trading.api/domain/bond_issue_call_date.hpp"
#include "ores.trading.api/domain/bond_issue_conversion_target.hpp"
#include "ores.trading.api/domain/bond_issue_leg.hpp"
#include "ores.trading.api/domain/bond_issue_leg_amortization.hpp"
#include "ores.trading.api/domain/bond_issue_leg_amount.hpp"
#include "ores.trading.api/domain/bond_issue_leg_rate.hpp"
#include "ores.trading.api/domain/bond_issue_leg_schedule.hpp"
#include "ores.trading.api/domain/bond_issue_leg_schedule_date.hpp"
#include "ores.trading.api/domain/instrument_batch.hpp"
#include "ores.trading.api/domain/structure.hpp"
#include "ores.trading.api/domain/structure_member.hpp"
#include "ores.trading.api/domain/trade.hpp"
#include "ores.trading.api/domain/trade_booking.hpp"
#include "ores.trading.api/domain/trade_envelope_data.hpp"
#include "ores.trading.api/domain/trade_identifier.hpp"
#include "ores.trading.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <chrono>
#include <cstddef>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::trading::messaging {

/**
 * @brief Books a trade: its anchor, its booking, its first state, its
 * identifiers and its instrument.
 *
 * The rows are written in one transaction. The booking's trade id,
 * party and counterparty are taken from the anchor, so the caller states
 * them once.
 */
struct book_trade_request {
    using response_type = struct book_trade_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.book_trade";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The trade's immutable facts.
     */
    ores::trading::domain::trade anchor;
    /**
     * @brief Where the trade is booked. Its trade id, party and counterparty
     * are replaced by the anchor's.
     */
    ores::trading::domain::trade_booking booking;
    /**
     * @brief The activity that books the trade, which names the transition
     * that starts its state: new_booking for a live trade, draft_capture for a
     * draft.
     */
    std::string activity_type_code;
    /**
     * @brief Why the trade is a draft, when the activity books one. Empty for a
     * booking that goes live, because a concluded deal waits on nothing.
     */
    std::string draft_reason_code;
    /**
     * @brief The trade's identifiers. The service states the trade id and the
     * activity id on each one, so the caller states the scheme and the value.
     */
    std::vector<ores::trading::domain::trade_identifier> identifiers;
    /**
     * @brief The trade's instrument, as one array for each instrument table. The
     * service states the trade id, the trade type and the activity id on each
     * row. A row for a kind with no writer yet refuses the booking by name.
     */
    ores::trading::domain::instrument_batch instruments;
    /**
     * @brief The product the trade is booked as, as describe_product names it; empty when the
     * caller states none, and the trade then records no product.
     */
    std::string product_code;
    /**
     * @brief The form the product is booked in, native or scripted; stated with the product.
     */
    std::string booking_form;

    friend bool operator==(const book_trade_request&, const book_trade_request&) = default;
};

/**
 * @brief The outcome of booking a trade.
 */
struct book_trade_response {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when
     * the trade id is already booked.
     */
    ores::utility::domain::result result;
    /**
     * @brief The activity that booked the trade; absent when the booking was
     * refused.
     */
    std::optional<boost::uuids::uuid> activity_id;

    friend bool operator==(const book_trade_response&, const book_trade_response&) = default;
};

/**
 * @brief Books a product type in a form it admits, from its native terms: in its native form as its
 * own element, or in its scripted form as the ScriptedTrade its twin recipe reads over those terms.
 */
struct book_product_request {
    using response_type = struct book_product_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.book_product";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The trade's anchor; the service states its trade type from the form.
     */
    ores::trading::domain::trade anchor;
    /**
     * @brief The trade's booking, as book_trade takes it.
     */
    ores::trading::domain::trade_booking booking;
    /**
     * @brief The activity that books the trade, as book_trade takes it.
     */
    std::string activity_type_code;
    /**
     * @brief Why a draft is not live, as book_trade takes it.
     */
    std::string draft_reason_code;
    /**
     * @brief The trade's identifiers, as book_trade takes them.
     */
    std::vector<ores::trading::domain::trade_identifier> identifiers;
    /**
     * @brief The product type to book.
     */
    std::string product_code;
    /**
     * @brief The form to book it in: native, or scripted.
     */
    std::string booking_form;
    /**
     * @brief The script of the scripted form, where the product carries more than one; empty for
     * its twin.
     */
    std::string script_name;
    /**
     * @brief The product's native terms, as the rows of its own element.
     */
    ores::trading::domain::instrument_batch instruments;

    friend bool operator==(const book_product_request&, const book_product_request&) = default;
};

/**
 * @brief The outcome of a product's booking.
 */
struct book_product_response {
    /**
     * @brief The booking's outcome, as book_trade states it; form_not_offered when the product has
     * no such form.
     */
    ores::utility::domain::result result;
    /**
     * @brief The activity that booked the trade, when it was booked.
     */
    std::optional<boost::uuids::uuid> activity_id;

    friend bool operator==(const book_product_response&, const book_product_response&) = default;
};

/**
 * @brief Takes a draft trade live: the activity that executes it, and the
 * state that activity moves it to.
 *
 * The activity, the state and the authorisation request join one
 * transaction, so an actual trade is never live without a request.
 */
struct execute_trade_request {
    using response_type = struct execute_trade_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.execute_trade";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The draft to execute.
     */
    boost::uuids::uuid trade_id;
    /**
     * @brief The version the caller read. A draft that moved since is refused
     * rather than executed on terms nobody read.
     */
    int expected_version{};
    /**
     * @brief When the deal executed; the clock when absent.
     */
    std::optional<std::chrono::system_clock::time_point> occurred_at;
    /**
     * @brief Why the draft was executed.
     */
    std::string change_reason_code;
    /**
     * @brief The note that goes with the reason.
     */
    std::string change_commentary;

    friend bool operator==(const execute_trade_request&, const execute_trade_request&) = default;
};

/**
 * @brief The outcome of executing a draft.
 */
struct execute_trade_response {
    /**
     * @brief Outcome of the operation: conflict when the trade is not a draft or
     * has moved since the caller read it, not found when no such trade exists.
     */
    ores::utility::domain::result result;
    /**
     * @brief The activity that executed the trade; absent when it was refused.
     */
    std::optional<boost::uuids::uuid> activity_id;

    friend bool operator==(const execute_trade_response&, const execute_trade_response&) = default;
};

/**
 * @brief Completes a structure: its anchor, its legs, and the execution of
 * every leg, in one transaction.
 *
 * The legs are drafts when the request arrives. A completion that is refused
 * leaves every one of them a draft and writes no member, which is why the
 * structure, the members and the executions are one unit of work rather than
 * a sequence a caller drives.
 */
struct complete_structure_request {
    using response_type = struct complete_structure_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.complete_structure";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The structure to write. The service names it, so the caller states
     * the party, the kind and the template, and no reference.
     */
    ores::trading::domain::structure structure;
    /**
     * @brief The legs the structure holds, in the order they are given. The
     * service states the structure id and the sequence number on each one.
     */
    std::vector<ores::trading::domain::structure_member> legs;
    /**
     * @brief How many legs the caller means to complete. A request whose list is
     * not this long is refused, so a truncated list never completes a structure
     * that is missing a leg.
     */
    int leg_count{};
    /**
     * @brief Why the structure is being completed.
     */
    std::string change_reason_code;
    /**
     * @brief The note that goes with the reason.
     */
    std::string change_commentary;

    friend bool operator==(const complete_structure_request&,
                           const complete_structure_request&) = default;
};

/**
 * @brief The outcome of completing a structure.
 */
struct complete_structure_response {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when the
     * structure is already made, conflict with code not_a_draft when a leg is not
     * a draft, not found when a leg is not booked.
     */
    ores::utility::domain::result result;
    /**
     * @brief The structure written; absent when the completion was refused.
     */
    std::optional<boost::uuids::uuid> structure_id;
    /**
     * @brief The version the structure is at after the write, so a caller can
     * address the structure it just made.
     */
    int structure_version{};

    friend bool operator==(const complete_structure_response&,
                           const complete_structure_response&) = default;
};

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
struct put_bond_issue_composite_request {
    using response_type = struct put_bond_issue_composite_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.put_bond_issue_composite";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The security's terms.
     */
    ores::trading::domain::bond_issue issue;
    /**
     * @brief The issue's legs.
     */
    std::vector<ores::trading::domain::bond_issue_leg> legs;
    /**
     * @brief The amounts of the legs: notionals, coupons and the like.
     */
    std::vector<ores::trading::domain::bond_issue_leg_amount> amounts;
    /**
     * @brief The rate terms of the legs.
     */
    std::vector<ores::trading::domain::bond_issue_leg_rate> rates;
    /**
     * @brief The schedules of the legs.
     */
    std::vector<ores::trading::domain::bond_issue_leg_schedule> schedules;
    /**
     * @brief The dates of the schedules that state a date list.
     */
    std::vector<ores::trading::domain::bond_issue_leg_schedule_date> schedule_dates;
    /**
     * @brief The amortisation terms of the legs.
     */
    std::vector<ores::trading::domain::bond_issue_leg_amortization> amortizations;
    /**
     * @brief The dates on which the issuer may call the issue.
     */
    std::vector<ores::trading::domain::bond_issue_call_date> call_dates;
    /**
     * @brief The securities a convertible issue converts into.
     */
    std::vector<ores::trading::domain::bond_issue_conversion_target> conversion_targets;

    friend bool operator==(const put_bond_issue_composite_request&,
                           const put_bond_issue_composite_request&) = default;
};

/**
 * @brief The outcome of creating a bond issue.
 */
struct put_bond_issue_composite_response {
    /**
     * @brief Outcome of the operation: conflict with code already_exists when
     * the same issue is stored, and conflict with code content_differs when an
     * issue with this id or security id is stored with other terms.
     */
    ores::utility::domain::result result;

    friend bool operator==(const put_bond_issue_composite_response&,
                           const put_bond_issue_composite_response&) = default;
};

/**
 * @brief One trade's anchor, its ORE identifier and its envelope, as an
 * export writes it.
 *
 * The trade's instrument is not here. The export carries it in the batch's
 * typed array for the table the trade type routes to, and every element of
 * that array names the trade id this item states, so a reader joins the two
 * without an element tag.
 */
struct trade_export_item {
    /**
     * @brief The trade's immutable facts.
     */
    ores::trading::domain::trade anchor;
    /**
     * @brief The id the package names the trade by, which is the trade's own UUID.
     */
    std::string ore_id;
    /**
     * @brief The ids of the trade's counterparty, netting set and portfolios, and the additional
     * fields: the names and codes of those entities as context, beside any field the trade's source
     * recorded. Absent when the trade has none.
     */
    std::optional<ores::trading::domain::trade_envelope_data> envelope;

    friend bool operator==(const trade_export_item&, const trade_export_item&) = default;
};

/**
 * @brief Exports the trades under a taxonomy node.
 *
 * The node is a book, a portfolio or a business unit, resolved to its books on
 * the server; the trades are those booked in them.
 */
struct export_portfolio_request {
    using response_type = struct export_portfolio_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.export_portfolio";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The book, portfolio or business unit to export.
     */
    std::string node_id;
    /**
     * @brief The first trade to export, in trade id order.
     */
    int offset = 0;
    /**
     * @brief The most trades to export.
     */
    int limit = 10000;

    friend bool operator==(const export_portfolio_request&,
                           const export_portfolio_request&) = default;
};

/**
 * @brief The exported trades.
 */
struct export_portfolio_response {
    /**
     * @brief Whether the export ran.
     */
    bool success = false;
    /**
     * @brief Why the export failed, when it did.
     */
    std::string message;
    /**
     * @brief The trades, in trade id order.
     */
    std::vector<trade_export_item> items;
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
    ores::trading::domain::instrument_batch instruments;

    friend bool operator==(const export_portfolio_response&,
                           const export_portfolio_response&) = default;
};

/**
 * @brief Exports the trades booked in a set of books to object storage.
 *
 * The handler serialises the export items to MsgPack, compresses them with
 * gzip and uploads them, so a report run passes a storage key rather than the
 * trades through NATS.
 */
struct export_trades_to_storage_request {
    using response_type = struct export_trades_to_storage_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.export_trades_to_storage";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The books whose trades to export.
     */
    std::vector<std::string> book_ids;
    /**
     * @brief The target bucket: the platform bucket, ores.
     */
    std::string storage_bucket;
    /**
     * @brief The target key, such as reporting/runs/{instance_id}/trades.msgpack.
     */
    std::string storage_key;
    /**
     * @brief The trades to write, or every trade of the books when empty.
     *
     * A run decides which trades its market can answer before it exports any and
     * writes only those, because an incomplete trade never reaches the engine.
     */
    std::vector<std::string> trade_ids;

    friend bool operator==(const export_trades_to_storage_request&,
                           const export_trades_to_storage_request&) = default;
};

/**
 * @brief The outcome of an export to storage.
 */
struct export_trades_to_storage_response {
    /**
     * @brief Whether the export ran.
     */
    bool success = false;
    /**
     * @brief Why the export failed, when it did.
     */
    std::string message;
    /**
     * @brief How many trades were written.
     */
    int trade_count = 0;
    /**
     * @brief The key written, echoed from the request.
     */
    std::string storage_key;
    /**
     * @brief The version of each trade written, keyed by trade id.
     *
     * The blob holds the trades, so a reader of it needs no manifest to read them.
     * This is for the caller that holds a trade id and has to say which version of
     * that trade the export read: a report run writes the errors its engine raises,
     * and an error about a trade names the version the engine was given.
     */
    std::map<std::string, int> trade_versions;

    friend bool operator==(const export_trades_to_storage_response&,
                           const export_trades_to_storage_response&) = default;
};

/**
 * @brief The addresses one trade needs.
 */
struct trade_requirement {
    std::string trade_id;
    /**
     * @brief The distinct addresses this trade needs, in ascending byte order; empty
     * when its instrument rows hold none, or when the caller cannot read them.
     */
    std::vector<std::string> oresmd_uris;

    friend bool operator==(const trade_requirement&, const trade_requirement&) = default;
};

/**
 * @brief The market data a set of trades needs, as oresmd addresses.
 *
 * A run gathers the market data its trade set resolves to, and only trading can
 * read the addresses out of the trades: they sit in the instrument rows, which
 * this service owns. A set whose instrument rows hold no address resolves to
 * fewer requirements rather than to an error, which is the state an imported
 * trade is in until its names are resolved.
 */
struct resolve_market_data_requirements_request {
    using response_type = struct resolve_market_data_requirements_response;
    static constexpr std::string_view nats_subject =
        "trading.v1.ops.resolve_market_data_requirements";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The trades whose requirements are read, as trade ids.
     */
    std::vector<std::string> trade_ids;
    /**
     * @brief The transaction time the trades are read at, as an ISO 8601 date or timestamp, or
     * empty for the current rows.
     *
     * A trade's rows are read as they stood at this time, so a run repeats the
     * requirements it was priced from rather than the ones the trades hold today.
     */
    std::optional<std::string> as_of;

    friend bool operator==(const resolve_market_data_requirements_request&,
                           const resolve_market_data_requirements_request&) = default;
};

struct resolve_market_data_requirements_response {
    bool success = false;
    std::string message;
    /**
     * @brief The distinct addresses the trades need, in ascending byte order.
     *
     * The union of the per-trade answer, for the caller that gathers market data and
     * has no use for which trade asked for what.
     */
    std::vector<std::string> requirements;
    /**
     * @brief What each trade the request named needs, one entry per trade, in the
     * order the request named them.
     *
     * A trade the request names twice answers once. A trade that names nothing keeps
     * its entry with no addresses; one the caller cannot read answers the same way,
     * because the store tells a caller who may not see a row nothing about why.
     */
    std::vector<trade_requirement> trade_requirements;

    friend bool operator==(const resolve_market_data_requirements_response&,
                           const resolve_market_data_requirements_response&) = default;
};

/**
 * @brief Reads the instruments of a set of trades, as the export reads them.
 *
 * Each trade's type routes it to its instrument table, and the rows of that
 * table and of every child table beneath it come back keyed by trade id. A
 * composite trade brings the instruments of its components with it.
 */
struct get_trade_instruments_request {
    using response_type = struct get_trade_instruments_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.get_trade_instruments";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The trades whose instruments to read.
     */
    std::vector<std::string> trade_ids;

    friend bool operator==(const get_trade_instruments_request&,
                           const get_trade_instruments_request&) = default;
};

/**
 * @brief The instruments of the trades the request named.
 */
struct get_trade_instruments_response {
    /**
     * @brief Whether the read ran.
     */
    bool success = false;
    /**
     * @brief Why the read failed, when it did.
     */
    std::string message;
    /**
     * @brief The trades' instruments, one typed array per instrument entity and
     * per child table, every element keyed by its trade id.
     */
    ores::trading::domain::instrument_batch instruments;

    friend bool operator==(const get_trade_instruments_response&,
                           const get_trade_instruments_response&) = default;
};

/**
 * @brief Asks which trades a set of books holds.
 *
 * A run decides which trades its market can answer before it exports any, so it
 * needs the set itself rather than the trades' contents. Asking for the ids
 * alone keeps that decision off the export, which writes a blob the run has not
 * earned yet.
 */
struct list_book_trade_ids_request {
    using response_type = struct list_book_trade_ids_response;
    static constexpr std::string_view nats_subject = "trading.v1.ops.list_book_trade_ids";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The books whose trades to name.
     */
    std::vector<std::string> book_ids;

    friend bool operator==(const list_book_trade_ids_request&,
                           const list_book_trade_ids_request&) = default;
};

/**
 * @brief The trades one book holds.
 *
 * The set is stated per book because a caller that decides what a run may value
 * has to place every trade in its book: a trade is not merely complete, it is
 * complete in a book, and the book is the level a firm grants a mandate to. One
 * flat set would answer which trades there are and lose the level at which a
 * reader asks why one of them was left out.
 */
struct book_trade_ids {
    /**
     * @brief The book the trades are booked in.
     */
    std::string book_id;
    /**
     * @brief The trade ids the book holds, in ascending order so two reads of one
     * book read alike.
     *
     * A book that holds no trade has no entry in the answer rather than one with an
     * empty set: the absence is what tells a reader the book contributed nothing.
     */
    std::vector<std::string> trade_ids;

    friend bool operator==(const book_trade_ids&, const book_trade_ids&) = default;
};

/**
 * @brief The trades each book holds.
 */
struct list_book_trade_ids_response {
    /**
     * @brief Whether the read ran.
     */
    bool success = false;
    /**
     * @brief Why the read failed, when it did.
     */
    std::string message;
    /**
     * @brief One entry per book that holds a trade, in ascending book order.
     *
     * A book that holds no trade has no entry, and a set of books with no trades
     * between them answers with none rather than with an error: an empty scope is
     * the definition's problem, which the run states when it gathers.
     */
    std::vector<book_trade_ids> books;

    friend bool operator==(const list_book_trade_ids_response&,
                           const list_book_trade_ids_response&) = default;
};

/**
 * @brief The members of book_trade_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book_trade_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"anchor", &book_trade_request::anchor},
        ::ores::utility::codec::field{"booking", &book_trade_request::booking},
        ::ores::utility::codec::field{"activity_type_code",
                                      &book_trade_request::activity_type_code},
        ::ores::utility::codec::field{"draft_reason_code", &book_trade_request::draft_reason_code},
        ::ores::utility::codec::field{"identifiers", &book_trade_request::identifiers},
        ::ores::utility::codec::field{"instruments", &book_trade_request::instruments},
        ::ores::utility::codec::field{"product_code", &book_trade_request::product_code},
        ::ores::utility::codec::field{"booking_form", &book_trade_request::booking_form},
    };
}

/**
 * @brief The members of book_trade_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book_trade_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &book_trade_response::result},
        ::ores::utility::codec::field{"activity_id", &book_trade_response::activity_id},
    };
}

/**
 * @brief The members of book_product_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book_product_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"anchor", &book_product_request::anchor},
        ::ores::utility::codec::field{"booking", &book_product_request::booking},
        ::ores::utility::codec::field{"activity_type_code",
                                      &book_product_request::activity_type_code},
        ::ores::utility::codec::field{"draft_reason_code",
                                      &book_product_request::draft_reason_code},
        ::ores::utility::codec::field{"identifiers", &book_product_request::identifiers},
        ::ores::utility::codec::field{"product_code", &book_product_request::product_code},
        ::ores::utility::codec::field{"booking_form", &book_product_request::booking_form},
        ::ores::utility::codec::field{"script_name", &book_product_request::script_name},
        ::ores::utility::codec::field{"instruments", &book_product_request::instruments},
    };
}

/**
 * @brief The members of book_product_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book_product_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &book_product_response::result},
        ::ores::utility::codec::field{"activity_id", &book_product_response::activity_id},
    };
}

/**
 * @brief The members of execute_trade_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<execute_trade_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_id", &execute_trade_request::trade_id},
        ::ores::utility::codec::field{"expected_version", &execute_trade_request::expected_version},
        ::ores::utility::codec::field{"occurred_at", &execute_trade_request::occurred_at},
        ::ores::utility::codec::field{"change_reason_code",
                                      &execute_trade_request::change_reason_code},
        ::ores::utility::codec::field{"change_commentary",
                                      &execute_trade_request::change_commentary},
    };
}

/**
 * @brief The members of execute_trade_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<execute_trade_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &execute_trade_response::result},
        ::ores::utility::codec::field{"activity_id", &execute_trade_response::activity_id},
    };
}

/**
 * @brief The members of complete_structure_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_structure_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"structure", &complete_structure_request::structure},
        ::ores::utility::codec::field{"legs", &complete_structure_request::legs},
        ::ores::utility::codec::field{"leg_count", &complete_structure_request::leg_count},
        ::ores::utility::codec::field{"change_reason_code",
                                      &complete_structure_request::change_reason_code},
        ::ores::utility::codec::field{"change_commentary",
                                      &complete_structure_request::change_commentary},
    };
}

/**
 * @brief The members of complete_structure_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<complete_structure_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &complete_structure_response::result},
        ::ores::utility::codec::field{"structure_id", &complete_structure_response::structure_id},
        ::ores::utility::codec::field{"structure_version",
                                      &complete_structure_response::structure_version},
    };
}

/**
 * @brief The members of put_bond_issue_composite_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_bond_issue_composite_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"issue", &put_bond_issue_composite_request::issue},
        ::ores::utility::codec::field{"legs", &put_bond_issue_composite_request::legs},
        ::ores::utility::codec::field{"amounts", &put_bond_issue_composite_request::amounts},
        ::ores::utility::codec::field{"rates", &put_bond_issue_composite_request::rates},
        ::ores::utility::codec::field{"schedules", &put_bond_issue_composite_request::schedules},
        ::ores::utility::codec::field{"schedule_dates",
                                      &put_bond_issue_composite_request::schedule_dates},
        ::ores::utility::codec::field{"amortizations",
                                      &put_bond_issue_composite_request::amortizations},
        ::ores::utility::codec::field{"call_dates", &put_bond_issue_composite_request::call_dates},
        ::ores::utility::codec::field{"conversion_targets",
                                      &put_bond_issue_composite_request::conversion_targets},
    };
}

/**
 * @brief The members of put_bond_issue_composite_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<put_bond_issue_composite_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &put_bond_issue_composite_response::result},
    };
}

/**
 * @brief The members of trade_export_item, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<trade_export_item>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"anchor", &trade_export_item::anchor},
        ::ores::utility::codec::field{"ore_id", &trade_export_item::ore_id},
        ::ores::utility::codec::field{"envelope", &trade_export_item::envelope},
    };
}

/**
 * @brief The members of export_portfolio_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<export_portfolio_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"node_id", &export_portfolio_request::node_id},
        ::ores::utility::codec::field{"offset", &export_portfolio_request::offset},
        ::ores::utility::codec::field{"limit", &export_portfolio_request::limit},
    };
}

/**
 * @brief The members of export_portfolio_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<export_portfolio_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &export_portfolio_response::success},
        ::ores::utility::codec::field{"message", &export_portfolio_response::message},
        ::ores::utility::codec::field{"items", &export_portfolio_response::items},
        ::ores::utility::codec::field{"instruments", &export_portfolio_response::instruments},
    };
}

/**
 * @brief The members of export_trades_to_storage_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<export_trades_to_storage_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_ids", &export_trades_to_storage_request::book_ids},
        ::ores::utility::codec::field{"storage_bucket",
                                      &export_trades_to_storage_request::storage_bucket},
        ::ores::utility::codec::field{"storage_key",
                                      &export_trades_to_storage_request::storage_key},
        ::ores::utility::codec::field{"trade_ids", &export_trades_to_storage_request::trade_ids},
    };
}

/**
 * @brief The members of export_trades_to_storage_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<export_trades_to_storage_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &export_trades_to_storage_response::success},
        ::ores::utility::codec::field{"message", &export_trades_to_storage_response::message},
        ::ores::utility::codec::field{"trade_count",
                                      &export_trades_to_storage_response::trade_count},
        ::ores::utility::codec::field{"storage_key",
                                      &export_trades_to_storage_response::storage_key},
        ::ores::utility::codec::field{"trade_versions",
                                      &export_trades_to_storage_response::trade_versions},
    };
}

/**
 * @brief The members of trade_requirement, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<trade_requirement>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_id", &trade_requirement::trade_id},
        ::ores::utility::codec::field{"oresmd_uris", &trade_requirement::oresmd_uris},
    };
}

/**
 * @brief The members of resolve_market_data_requirements_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<resolve_market_data_requirements_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_ids",
                                      &resolve_market_data_requirements_request::trade_ids},
        ::ores::utility::codec::field{"as_of", &resolve_market_data_requirements_request::as_of},
    };
}

/**
 * @brief The members of resolve_market_data_requirements_response, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<resolve_market_data_requirements_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success",
                                      &resolve_market_data_requirements_response::success},
        ::ores::utility::codec::field{"message",
                                      &resolve_market_data_requirements_response::message},
        ::ores::utility::codec::field{"requirements",
                                      &resolve_market_data_requirements_response::requirements},
        ::ores::utility::codec::field{
            "trade_requirements", &resolve_market_data_requirements_response::trade_requirements},
    };
}

/**
 * @brief The members of get_trade_instruments_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_trade_instruments_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"trade_ids", &get_trade_instruments_request::trade_ids},
    };
}

/**
 * @brief The members of get_trade_instruments_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_trade_instruments_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_trade_instruments_response::success},
        ::ores::utility::codec::field{"message", &get_trade_instruments_response::message},
        ::ores::utility::codec::field{"instruments", &get_trade_instruments_response::instruments},
    };
}

/**
 * @brief The members of list_book_trade_ids_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_book_trade_ids_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_ids", &list_book_trade_ids_request::book_ids},
    };
}

/**
 * @brief The members of book_trade_ids, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book_trade_ids>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"book_id", &book_trade_ids::book_id},
        ::ores::utility::codec::field{"trade_ids", &book_trade_ids::trade_ids},
    };
}

/**
 * @brief The members of list_book_trade_ids_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_book_trade_ids_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &list_book_trade_ids_response::success},
        ::ores::utility::codec::field{"message", &list_book_trade_ids_response::message},
        ::ores::utility::codec::field{"books", &list_book_trade_ids_response::books},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::book_trade_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::book_trade_request& v);
    static ores::trading::messaging::book_trade_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::book_trade_request& v);
    static ores::trading::messaging::book_trade_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::book_trade_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::book_trade_response& v);
    static ores::trading::messaging::book_trade_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::book_trade_response& v);
    static ores::trading::messaging::book_trade_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::book_product_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::book_product_request& v);
    static ores::trading::messaging::book_product_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::book_product_request& v);
    static ores::trading::messaging::book_product_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::book_product_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::book_product_response& v);
    static ores::trading::messaging::book_product_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::book_product_response& v);
    static ores::trading::messaging::book_product_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::execute_trade_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::execute_trade_request& v);
    static ores::trading::messaging::execute_trade_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::execute_trade_request& v);
    static ores::trading::messaging::execute_trade_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::execute_trade_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::execute_trade_response& v);
    static ores::trading::messaging::execute_trade_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::execute_trade_response& v);
    static ores::trading::messaging::execute_trade_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::complete_structure_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::complete_structure_request& v);
    static ores::trading::messaging::complete_structure_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::complete_structure_request& v);
    static ores::trading::messaging::complete_structure_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::complete_structure_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::complete_structure_response& v);
    static ores::trading::messaging::complete_structure_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::complete_structure_response& v);
    static ores::trading::messaging::complete_structure_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_bond_issue_composite_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_bond_issue_composite_request& v);
    static ores::trading::messaging::put_bond_issue_composite_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_bond_issue_composite_request& v);
    static ores::trading::messaging::put_bond_issue_composite_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::put_bond_issue_composite_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::put_bond_issue_composite_response& v);
    static ores::trading::messaging::put_bond_issue_composite_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::put_bond_issue_composite_response& v);
    static ores::trading::messaging::put_bond_issue_composite_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::trade_export_item> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::trade_export_item& v);
    static ores::trading::messaging::trade_export_item read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::trade_export_item& v);
    static ores::trading::messaging::trade_export_item
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::export_portfolio_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::export_portfolio_request& v);
    static ores::trading::messaging::export_portfolio_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::export_portfolio_request& v);
    static ores::trading::messaging::export_portfolio_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::export_portfolio_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::export_portfolio_response& v);
    static ores::trading::messaging::export_portfolio_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::export_portfolio_response& v);
    static ores::trading::messaging::export_portfolio_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::export_trades_to_storage_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::export_trades_to_storage_request& v);
    static ores::trading::messaging::export_trades_to_storage_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::export_trades_to_storage_request& v);
    static ores::trading::messaging::export_trades_to_storage_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::export_trades_to_storage_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::export_trades_to_storage_response& v);
    static ores::trading::messaging::export_trades_to_storage_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::export_trades_to_storage_response& v);
    static ores::trading::messaging::export_trades_to_storage_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::trade_requirement> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::trade_requirement& v);
    static ores::trading::messaging::trade_requirement read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::trade_requirement& v);
    static ores::trading::messaging::trade_requirement
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::resolve_market_data_requirements_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::resolve_market_data_requirements_request& v);
    static ores::trading::messaging::resolve_market_data_requirements_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::resolve_market_data_requirements_request& v);
    static ores::trading::messaging::resolve_market_data_requirements_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::resolve_market_data_requirements_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::resolve_market_data_requirements_response& v);
    static ores::trading::messaging::resolve_market_data_requirements_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::resolve_market_data_requirements_response& v);
    static ores::trading::messaging::resolve_market_data_requirements_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_trade_instruments_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::get_trade_instruments_request& v);
    static ores::trading::messaging::get_trade_instruments_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_trade_instruments_request& v);
    static ores::trading::messaging::get_trade_instruments_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT
    wire_traits<ores::trading::messaging::get_trade_instruments_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::trading::messaging::get_trade_instruments_response& v);
    static ores::trading::messaging::get_trade_instruments_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::get_trade_instruments_response& v);
    static ores::trading::messaging::get_trade_instruments_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::list_book_trade_ids_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::list_book_trade_ids_request& v);
    static ores::trading::messaging::list_book_trade_ids_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_book_trade_ids_request& v);
    static ores::trading::messaging::list_book_trade_ids_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::book_trade_ids> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::book_trade_ids& v);
    static ores::trading::messaging::book_trade_ids read_json(std::string_view text);
    static std::string write_msgpack(const ores::trading::messaging::book_trade_ids& v);
    static ores::trading::messaging::book_trade_ids read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::messaging::list_book_trade_ids_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::trading::messaging::list_book_trade_ids_response& v);
    static ores::trading::messaging::list_book_trade_ids_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::trading::messaging::list_book_trade_ids_response& v);
    static ores::trading::messaging::list_book_trade_ids_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
