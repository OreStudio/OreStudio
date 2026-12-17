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
#include "ores.marketdata.service/app/party_fixing_statement.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/party_fixing.hpp"
#include "ores.marketdata.core/repository/party_fixing_repository.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cctype>
#include <exception>
#include <optional>
#include <stdexcept>
#include <string>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

[[nodiscard]] auto& party_fixing_statement_lg() {
    static auto instance = make_logger("ores.marketdata.service.party_fixing_statement");
    return instance;
}

/**
 * @brief Whether the text is a decimal number as the store holds one.
 *
 * The table refuses anything else at its check, in words a person cannot read,
 * so the same rule is stated here: an optional sign, digits, and an optional
 * fraction of at least one digit.
 */
[[nodiscard]] bool is_decimal(std::string_view text) {
    if (!text.empty() && text.front() == '-')
        text.remove_prefix(1);
    const auto digits = [](std::string_view s) {
        return !s.empty() &&
               std::ranges::all_of(s, [](unsigned char c) { return std::isdigit(c) != 0; });
    };
    const auto dot = text.find('.');
    if (dot == std::string_view::npos)
        return digits(text);
    return digits(text.substr(0, dot)) && digits(text.substr(dot + 1));
}

/**
 * @brief The party a statement is for, or why it names none the caller may state for.
 *
 * The record is tenant-scoped and names its party, so nothing below this stops
 * a caller from naming a party it does not work in. The statement is therefore
 * for the party of the caller's session, and a statement that names another is
 * refused here.
 */
[[nodiscard]] std::optional<boost::uuids::uuid>
party_of(const ores::database::context& ctx, const std::string& named, std::string& refusal) {
    const auto session = ctx.party_id();
    if (named.empty()) {
        if (!session)
            refusal = "Name the party the fixing is for, because this session works in none.";
        return session;
    }
    boost::uuids::uuid party;
    try {
        party = boost::uuids::string_generator{}(named);
    } catch (const std::exception&) {
        refusal = "No party has the id " + named + ".";
        return std::nullopt;
    }
    if (session && *session != party) {
        refusal =
            "A fixing is stated for the party you work in, and " + named + " is another party.";
        return std::nullopt;
    }
    return party;
}

/**
 * @brief Holds the subject for the rest of the transaction.
 *
 * The rule that one statement waits per subject spans two tables: the state is
 * the inbox's and the subject is this component's, so no index states it. Two
 * statements raised at the same instant would both read no waiting request and
 * both wait. The lock makes the second one read after the first has committed.
 */
void lock_subject(const ores::database::context& tx,
                  const boost::uuids::uuid& party,
                  const party_fixing_statement& statement) {
    const auto key = "marketdata.party_fixing:" + tx.tenant_id().to_string() + ":" +
                     boost::uuids::to_string(party) + ":" + statement.oresmd_uri + ":" +
                     ores::platform::time::datetime::to_iso8601_date(statement.fixing_date);
    ores::database::query_builder::execute_parameterized_multi_column_query(
        tx,
        "select (pg_advisory_xact_lock(hashtextextended($1, 0)) is null)::text",
        {key},
        party_fixing_statement_lg(),
        "Holding a party, a fixing and a day for one statement");
}

/**
 * @brief The request that already waits on this party, fixing and day, if one does.
 *
 * One statement waits per subject, so a decider is never asked to choose
 * between two values for one day. A day whose earlier statement was decided may
 * be stated again, which is how a party overrides it. Call it inside the
 * transaction that holds the subject, so the answer cannot go stale before the
 * raise.
 */
[[nodiscard]] std::optional<std::string>
waiting_request_of(const ores::database::context& ctx,
                   const boost::uuids::uuid& party,
                   const party_fixing_statement& statement) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select r.id::text"
        "  from ores_marketdata_party_fixings_tbl pf"
        "  join ores_inbox_approval_requests_tbl r"
        "    on r.tenant_id = pf.tenant_id"
        "   and r.id = pf.request_id"
        "   and r.valid_to = ores_utility_infinity_timestamp_fn()"
        "   and r.state_code in ('waiting', 'held')"
        " where pf.tenant_id = $1::uuid"
        "   and pf.party_id = $2::uuid"
        "   and pf.oresmd_uri = $3"
        "   and pf.fixing_date = $4::date"
        "   and pf.valid_to = ores_utility_infinity_timestamp_fn()"
        " limit 1",
        {ctx.tenant_id().to_string(),
         boost::uuids::to_string(party),
         statement.oresmd_uri,
         ores::platform::time::datetime::to_iso8601_date(statement.fixing_date)},
        party_fixing_statement_lg(),
        "Reading the statement that waits on a party, a fixing and a day");
    if (rows.empty() || !rows.front()[0])
        return std::nullopt;
    return *rows.front()[0];
}

}

party_fixing_statement_result state_party_fixing(const ores::database::context& ctx,
                                                 const party_fixing_statement& statement) {
    party_fixing_statement_result result;

    const auto party = party_of(ctx, statement.party_id, result.message);
    if (!party)
        return result;

    // The four rules below are the table's own checks, stated first so the
    // refusal is in words a person reads. The table stays the authority: a
    // statement these let through and the table refuses fails the write.
    if (!statement.oresmd_uri.starts_with("oresmd://") ||
        statement.oresmd_uri.find("type=fixing") == std::string::npos) {
        result.message = "Name the fixing by its oresmd address, such as the one a floating leg "
                         "states, so the value is for one fixing.";
        return result;
    }
    if (!statement.fixing_date.ok()) {
        result.message = "Name the day the value fixes.";
        return result;
    }
    if (!is_decimal(statement.value)) {
        result.message = "State the value as a decimal number, such as 0.0425.";
        return result;
    }
    if (!statement.reason_code.starts_with("fixing.")) {
        result.message = "Say why the party states the value, with a reason of the fixing "
                         "category.";
        return result;
    }
    if (statement.explanation.empty()) {
        result.message = "Explain where the value came from, so the person who authorises it "
                         "reads why.";
        return result;
    }

    // The kind, the asker and the rule that may close the raise are read before
    // the transaction opens, as every raise of this service reads them.
    ores::inbox::service::approval_lifecycle reader(ctx);
    const auto kind = reader.kind(std::string(party_fixing_kind_code));
    if (!kind)
        throw std::runtime_error("No such kind of request: " + std::string(party_fixing_kind_code) +
                                 ".");
    const auto me = reader.actor_account_id();
    if (!me)
        throw std::runtime_error("The signed-in account was not found.");
    const auto policy = reader.policy_for(*kind, false);

    // The request and the fixing it details are one act, so no request names a
    // fixing the store does not hold.
    ores::database::repository::unit_of_work uow(ctx);
    const auto& tx = uow.ctx();

    lock_subject(tx, *party, statement);
    if (const auto waiting = waiting_request_of(tx, *party, statement)) {
        result.message = "Request " + *waiting +
                         " already states this fixing for the day and waits on a decider. "
                         "Withdraw it, or wait for its decision, before stating another value.";
        return result;
    }

    const auto raised = ores::inbox::service::approval_lifecycle(tx).raise_under(
        policy, *kind, statement.explanation, *me);

    domain::party_fixing record;
    record.id = boost::uuids::random_generator{}();
    record.tenant_id = tx.tenant_id();
    record.request_id = raised.id;
    record.party_id = *party;
    record.oresmd_uri = statement.oresmd_uri;
    record.fixing_date = statement.fixing_date;
    record.value = statement.value;
    record.reason_code = statement.reason_code;
    record.explanation = statement.explanation;
    record.modified_by = ores::service::messaging::delegated_actor(tx);
    record.performed_by = tx.service_account();
    record.change_reason_code = "system.new_record";
    record.change_commentary =
        "The fixing that request " + boost::uuids::to_string(raised.id) + " states";
    ores::marketdata::repository::party_fixing_repository{}.write(tx, record);
    uow.commit();

    ORES_LOG_SEV(party_fixing_statement_lg(), info)
        << "Stated a fixing of " << statement.oresmd_uri << " for party "
        << boost::uuids::to_string(*party) << " as request " << raised.id;

    result.success = true;
    result.request_id = boost::uuids::to_string(raised.id);
    result.state_code = raised.state_code;
    return result;
}

}
