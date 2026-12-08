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
#ifndef ORES_REFDATA_CORE_TESTS_PORTFOLIO_PROPOSAL_FIXTURES_HPP
#define ORES_REFDATA_CORE_TESTS_PORTFOLIO_PROPOSAL_FIXTURES_HPP

#include "book_proposal_fixtures.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.core/repository/approval_policy_repository.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.refdata.api/generators/currency_generator.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.api/generators/portfolio_change_generator.hpp"
#include "ores.refdata.api/generators/portfolio_generator.hpp"
#include "ores.refdata.core/repository/currency_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.refdata.core/repository/portfolio_change_repository.hpp"
#include "ores.refdata.core/repository/portfolio_repository.hpp"
#include "ores.refdata.core/service/portfolio_service.hpp"
#include "ores.refdata.service/service/portfolio_proposal.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace ores::refdata::tests {

using ores::refdata::domain::portfolio_change;

/**
 * @brief A line that creates a valid portfolio.
 */
inline portfolio_change new_portfolio_line(ores::testing::scoped_database_helper& h,
                                           const world& w) {
    static boost::uuids::random_generator gen;
    auto gctx = ores::testing::make_generation_context(h);
    auto line = ores::refdata::generators::generate_synthetic_portfolio_change(gctx);
    line.entity_id = gen();
    line.party_id = w.party_id;
    line.parent_portfolio_id = w.portfolio_id;
    line.aggregation_ccy = w.currency;
    line.owner_unit_id = std::nullopt;
    line.sandbox_id = std::nullopt;
    line.operation = "put";
    line.base_version = 0;
    line.change_reason_code = "system.test";
    return line;
}

/**
 * @brief The line that rewrites a live portfolio as it stands, for the maker to
 * edit one column of.
 */
inline portfolio_change edit_line(const ores::refdata::domain::portfolio& live,
                                  portfolio_change like) {
    like.entity_id = live.id;
    like.party_id = live.party_id;
    like.name = live.name;
    like.description = live.description;
    like.parent_portfolio_id = live.parent_portfolio_id;
    like.owner_unit_id = live.owner_unit_id;
    like.purpose_type = live.purpose_type;
    like.aggregation_ccy = live.aggregation_ccy;
    like.is_virtual = live.is_virtual;
    like.status = live.status;
    like.sandbox_id = live.sandbox_id;
    like.operation = "put";
    like.base_version = live.version;
    return like;
}

/**
 * @brief Writes a portfolio to the live table through the repository.
 *
 * The approval gate sits in the service, so a fixture that arranges a live row
 * goes under it, to a store the gate does not guard.
 */
inline ores::refdata::domain::portfolio write_live(const world& w,
                                                   ores::refdata::domain::portfolio b) {
    ores::service::messaging::stamp(b, w.ctx);
    ores::refdata::repository::portfolio_repository{}.write(w.ctx, b);
    return *ores::refdata::service::portfolio_service(w.ctx).get_portfolio(b.id);
}

/**
 * @brief Writes the line's portfolio to the live table, as an unapproved write would.
 */
inline ores::refdata::domain::portfolio make_live(const world& w, const portfolio_change& line) {
    ores::refdata::domain::portfolio b;
    b.id = line.entity_id;
    b.party_id = line.party_id;
    b.name = line.name;
    b.description = line.description;
    b.parent_portfolio_id = line.parent_portfolio_id;
    b.purpose_type = line.purpose_type;
    b.aggregation_ccy = line.aggregation_ccy;
    b.is_virtual = line.is_virtual;
    b.status = line.status;
    b.change_reason_code = "system.test";
    return write_live(w, b);
}

inline std::size_t pending_portfolio_count(const world& w) {
    return ores::refdata::repository::portfolio_change_repository{}.read_latest(w.ctx).size();
}

}

#endif
