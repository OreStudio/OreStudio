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
#include "ores.marketdata.service/app/party_fixing_withdrawal.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/party_fixing_withdrawal.hpp"
#include "ores.marketdata.core/repository/party_fixing_repository.hpp"
#include "ores.marketdata.core/repository/party_fixing_withdrawal_repository.hpp"
#include "ores.marketdata.service/app/party_fixing_statement.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <exception>
#include <optional>
#include <stdexcept>
#include <string>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

[[nodiscard]] auto& party_fixing_withdrawal_lg() {
    static auto instance = make_logger("ores.marketdata.service.party_fixing_withdrawal");
    return instance;
}

/**
 * @brief Holds the fixing for the rest of the transaction.
 *
 * The rule that one withdrawal names a fixing spans this component's table and
 * the inbox's state, so no index states it. The lock makes a second withdrawal
 * raised at the same instant read after the first has committed.
 */
void lock_fixing(const ores::database::context& tx, const std::string& fixing_request_id) {
    const auto key = "marketdata.party_fixing_withdrawal:" + tx.tenant_id().to_string() + ":" +
                     fixing_request_id;
    ores::database::query_builder::execute_parameterized_multi_column_query(
        tx,
        "select (pg_advisory_xact_lock(hashtextextended($1, 0)) is null)::text",
        {key},
        party_fixing_withdrawal_lg(),
        "Holding a party fixing for one withdrawal");
}

/// A withdrawal that already names a fixing, and the state its request stands in.
struct standing_withdrawal {
    std::string request_id;
    std::string state_code;
};

/**
 * @brief The withdrawal that already ended the fixing or waits to, if one does.
 *
 * An approved one is answered before a waiting one, because it is the stronger
 * fact. Call it inside the transaction that holds the fixing.
 */
[[nodiscard]] std::optional<standing_withdrawal>
standing_withdrawal_of(const ores::database::context& tx, const std::string& fixing_request_id) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        tx,
        "select r.id::text, r.state_code"
        "  from ores_marketdata_party_fixing_withdrawals_tbl w"
        "  join ores_inbox_approval_requests_tbl r"
        "    on r.tenant_id = w.tenant_id"
        "   and r.id = w.request_id"
        "   and r.valid_to = ores_utility_infinity_timestamp_fn()"
        "   and r.state_code in ('approved', 'waiting', 'held')"
        " where w.tenant_id = $1::uuid"
        "   and w.fixing_request_id = $2::uuid"
        "   and w.valid_to = ores_utility_infinity_timestamp_fn()"
        " order by (r.state_code = 'approved') desc"
        " limit 1",
        {tx.tenant_id().to_string(), fixing_request_id},
        party_fixing_withdrawal_lg(),
        "Reading the withdrawal that names a party fixing");
    if (rows.empty() || !rows.front()[0] || !rows.front()[1])
        return std::nullopt;
    return standing_withdrawal{.request_id = *rows.front()[0], .state_code = *rows.front()[1]};
}

}

party_fixing_withdrawal_result withdraw_party_fixing(const ores::database::context& ctx,
                                                     const party_fixing_withdrawal_ask& ask) {
    party_fixing_withdrawal_result result;

    boost::uuids::uuid fixing_request;
    try {
        fixing_request = boost::uuids::string_generator{}(ask.fixing_request_id);
    } catch (const std::exception&) {
        result.message = "No party fixing has the request id " + ask.fixing_request_id + ".";
        return result;
    }
    const auto fixing_request_id = boost::uuids::to_string(fixing_request);

    if (!ask.reason_code.starts_with("fixing.")) {
        result.message = "Say why the fixing leaves force, with a reason of the fixing category.";
        return result;
    }
    if (ask.explanation.empty()) {
        result.message = "Explain why the fixing leaves force, so the person who decides reads "
                         "why.";
        return result;
    }

    const auto fixing =
        ores::marketdata::repository::party_fixing_repository{}.read_latest_by_request(
            ctx, fixing_request_id);
    if (!fixing) {
        result.message = "No party fixing has the request id " + ask.fixing_request_id + ".";
        return result;
    }
    if (const auto session = ctx.party_id(); session && *session != fixing->party_id) {
        result.message = "That fixing is another party's, and a fixing is withdrawn by the party "
                         "that stated it.";
        return result;
    }

    ores::inbox::service::approval_lifecycle reader(ctx);
    const auto kind = reader.kind(std::string(party_fixing_withdrawal_kind_code));
    if (!kind)
        throw std::runtime_error(
            "No such kind of request: " + std::string(party_fixing_withdrawal_kind_code) + ".");
    const auto me = reader.actor_account_id();
    if (!me)
        throw std::runtime_error("The signed-in account was not found.");
    const auto policy = reader.policy_for(*kind, false);

    // The request and the withdrawal it details are one act, as a statement is.
    ores::database::repository::unit_of_work uow(ctx);
    const auto& tx = uow.ctx();

    lock_fixing(tx, fixing_request_id);

    // The fixing's state is read inside the transaction, so the raise acts on
    // the state it read. The lock orders withdrawals and not the inbox's
    // decisions, and none of those moves an approved request today.
    const auto stated = ores::inbox::service::approval_lifecycle(tx).request(fixing_request_id);
    if (!stated || stated->kind_code != party_fixing_kind_code) {
        result.message = "No party fixing has the request id " + ask.fixing_request_id + ".";
        return result;
    }
    if (stated->state_code != "approved") {
        result.message = "The fixing's request is " + stated->state_code +
                         ", so the fixing is not in force and there is nothing to withdraw.";
        return result;
    }
    if (const auto standing = standing_withdrawal_of(tx, fixing_request_id)) {
        result.message =
            standing->state_code == "approved" ?
                "Request " + standing->request_id + " already took this fixing out of force." :
                "Request " + standing->request_id +
                    " already asks to take this fixing out of force and waits on a "
                    "decider.";
        return result;
    }

    const auto raised = ores::inbox::service::approval_lifecycle(tx).raise_under(
        policy, *kind, ask.explanation, *me);

    domain::party_fixing_withdrawal record;
    record.id = boost::uuids::random_generator{}();
    record.tenant_id = tx.tenant_id();
    record.request_id = raised.id;
    record.fixing_request_id = fixing_request;
    record.reason_code = ask.reason_code;
    record.explanation = ask.explanation;
    record.modified_by = ores::service::messaging::delegated_actor(tx);
    record.performed_by = tx.service_account();
    record.change_reason_code = "system.new_record";
    record.change_commentary =
        "The withdrawal that request " + boost::uuids::to_string(raised.id) + " asks for";
    ores::marketdata::repository::party_fixing_withdrawal_repository{}.write(tx, record);
    uow.commit();

    ORES_LOG_SEV(party_fixing_withdrawal_lg(), info)
        << "Asked to withdraw the party fixing of request " << fixing_request_id << " as request "
        << raised.id;

    result.success = true;
    result.request_id = boost::uuids::to_string(raised.id);
    result.state_code = raised.state_code;
    return result;
}

}
