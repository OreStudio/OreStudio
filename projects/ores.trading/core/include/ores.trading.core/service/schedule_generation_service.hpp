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
#ifndef ORES_TRADING_CORE_SERVICE_SCHEDULE_GENERATION_SERVICE_HPP
#define ORES_TRADING_CORE_SERVICE_SCHEDULE_GENERATION_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/business_day_port.hpp"
#include "ores.trading.core/service/index_convention_port.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/// One leg whose schedule was not generated, and why.
struct schedule_generation_refusal final {
    boost::uuids::uuid trade_id;
    std::string owner_role;
    int owner_number{};
    std::string reason;
};

/// What one run of the schedule engine over a batch of trades did.
struct schedule_generation_result final {
    /// How many generated schedules were written.
    std::size_t schedules_written{};
    /// How many generated dates were written. A date the store already
    /// holds as generated is not written again.
    std::size_t dates_written{};
    /// How many dates of an earlier, longer run were retired.
    std::size_t dates_retired{};
    /// How many schedules of an earlier run were marked stale, because this
    /// run did not generate them again.
    std::size_t schedules_marked_stale{};
    std::vector<schedule_generation_refusal> refusals;
};

/**
 * @brief Generates the schedules of a batch of trades and stores them.
 *
 * A trade states the schedule of a leg as rules. This service expands the
 * rules of every swap leg of a batch of trades into period dates, in one
 * pass of the schedule engine. From the period dates of each floating leg it
 * derives the fixing dates, in one pass of the fixing date engine, with the
 * rule @c generate_fixing_dates states. It writes both to the generated
 * schedule tables with their provenance: the stated schedule they came from,
 * the horizon of the calendar the engine read, and the time of the run.
 *
 * The run of a batch is one transaction. A leg generated before is replaced:
 * its dates are written again, and the dates of a longer earlier run that the
 * new run does not reach are retired.
 *
 * A leg that is not generated is named in the result with a reason. A leg is
 * refused when it states several schedule blocks, when it states dates and
 * not rules, and for each reason of @c generate_period_dates. A leg with
 * period dates can still have no fixing dates: its refusal then starts with
 * @c fixing @c dates and gives a reason of @c generate_fixing_dates, or says
 * that the leg states a fixing schedule by rule. A leg that states its
 * fixing days as dates needs none derived and is not refused.
 *
 * What an earlier run stored for a leg, of a kind this run did not generate
 * for it, stays and is marked stale: it no longer answers the trade, or could
 * not be checked against it. What an earlier run stored for a leg that states
 * no schedule any more is not touched.
 *
 * The rows are stamped with the actor of the context. The caller passes the
 * token of that same actor, so the calendars and the index conventions are
 * the ones the actor reads.
 */
class ORES_TRADING_CORE_EXPORT schedule_generation_service {
public:
    using context = ores::database::context;

    /// @p calendars and @p indexes must outlive the service.
    schedule_generation_service(const context& ctx,
                                const business_day_port& calendars,
                                const index_convention_port& indexes);

    /**
     * @brief Generates and stores the period dates of the swap legs of
     * @p trade_ids and the fixing dates of the floating ones, asking refdata
     * as @p actor_token.
     */
    [[nodiscard]] schedule_generation_result
    generate(const std::vector<boost::uuids::uuid>& trade_ids, std::string_view actor_token) const;

private:
    context ctx_;
    const business_day_port& calendars_;
    const index_convention_port& indexes_;
};

} // namespace ores::trading::service

#endif
