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
#include "ores.reporting.core/service/market_readiness_read_service.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.reporting.core/service/nats_call.hpp"
#include "ores.trading.api/messaging/trade_operations_protocol.hpp"
#include <format>
#include <set>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace ores::reporting::service {

namespace {

/*
 * What an owner said, or what the call failed with when it said nothing. A
 * refusal by the owner is the owner's sentence, not a paraphrase of it.
 */
std::string refused_by(std::string_view what,
                       const std::string& error,
                       const std::string& owner_message) {
    return std::format("Could not read {}: {}", what, owner_message.empty() ? error :
                                                                             owner_message);
}

}

market_readiness_read_service::market_readiness_read_service(ores::nats::service::nats_client nats,
                                                            renew_client renew)
    : nats_(std::move(nats))
    , renew_(std::move(renew)) {}

market_readiness
market_readiness_read_service::read(const std::vector<std::string>& book_ids,
                                    const std::optional<std::string>& as_of) {
    if (book_ids.empty())
        throw std::invalid_argument("market readiness: a read names the books it judges");

    std::string err;

    // Which trades the books hold. Trading owns the set, so the read does not
    // look inside the trades to find them.
    ores::trading::messaging::list_book_trade_ids_request ids_req;
    ids_req.book_ids = book_ids;
    const auto ids_resp = call(ids_req, err);
    if (!ids_resp || !ids_resp->success)
        throw std::runtime_error(refused_by("the trades of the books in scope",
                                            err,
                                            ids_resp ? ids_resp->message : std::string{}));

    std::vector<booked_trade> trades;
    std::vector<std::string> trade_ids;
    for (const auto& book : ids_resp->books) {
        for (const auto& trade_id : book.trade_ids) {
            trades.push_back(booked_trade{.book_id = book.book_id, .trade_id = trade_id});
            trade_ids.push_back(trade_id);
        }
    }
    if (trade_ids.empty())
        return market_readiness{};

    // What each of them needs. A trade with no resolvable instrument still
    // answers, with no addresses, because an unanswered requirement is not the
    // same as a trade that needs nothing; only the decision can tell them apart.
    ores::trading::messaging::resolve_market_data_requirements_request req_req;
    req_req.trade_ids = trade_ids;
    req_req.as_of = as_of;
    const auto req_resp = call(req_req, err);
    if (!req_resp || !req_resp->success)
        throw std::runtime_error(refused_by("what the trades of the books in scope need",
                                            err,
                                            req_resp ? req_resp->message : std::string{}));

    std::set<std::string> addresses;
    std::vector<trade_requirement> requirements;
    requirements.reserve(req_resp->trade_requirements.size());
    for (const auto& one : req_resp->trade_requirements) {
        for (const auto& uri : one.oresmd_uris)
            addresses.insert(uri);
        requirements.push_back(trade_requirement{.trade_id = one.trade_id,
                                                 .oresmd_uris = one.oresmd_uris});
    }

    // Whether the market answers them, asked once for the whole set.
    ores::marketdata::messaging::get_requirement_coverage_request cov_req;
    cov_req.as_of = as_of;
    cov_req.requirements.assign(addresses.begin(), addresses.end());
    const auto cov_resp = call(cov_req, err);
    if (!cov_resp || !cov_resp->success)
        throw std::runtime_error(refused_by("the market's coverage of those addresses",
                                            err,
                                            cov_resp ? cov_resp->message : std::string{}));

    std::vector<address_readiness> answers;
    answers.reserve(cov_resp->answers.size());
    for (const auto& one : cov_resp->answers)
        answers.push_back(address_readiness{.oresmd_uri = one.oresmd_uri,
                                            .series_id = one.series_id,
                                            .gap_cause = one.gap_cause,
                                            .remedy_code = one.remedy_code});

    return decide_market_readiness(trades, requirements, answers);
}

}
