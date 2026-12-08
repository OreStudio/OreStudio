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
#include "ores.trading.core/repository/parent_scoped_queries.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.trading.core/repository/bond_forward_entity.hpp"
#include "ores.trading.core/repository/bond_forward_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_call_date_entity.hpp"
#include "ores.trading.core/repository/bond_issue_call_date_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_conversion_target_entity.hpp"
#include "ores.trading.core/repository/bond_issue_conversion_target_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_amortization_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_amortization_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_amount_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_amount_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_rate_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_rate_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_schedule_date_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_schedule_date_mapper.hpp"
#include "ores.trading.core/repository/bond_issue_leg_schedule_entity.hpp"
#include "ores.trading.core/repository/bond_issue_leg_schedule_mapper.hpp"
#include "ores.trading.core/repository/bond_leg_amortization_entity.hpp"
#include "ores.trading.core/repository/bond_leg_amortization_mapper.hpp"
#include "ores.trading.core/repository/bond_leg_amount_entity.hpp"
#include "ores.trading.core/repository/bond_leg_amount_mapper.hpp"
#include "ores.trading.core/repository/bond_leg_entity.hpp"
#include "ores.trading.core/repository/bond_leg_mapper.hpp"
#include "ores.trading.core/repository/bond_leg_rate_entity.hpp"
#include "ores.trading.core/repository/bond_leg_rate_mapper.hpp"
#include "ores.trading.core/repository/generated_schedule_date_entity.hpp"
#include "ores.trading.core/repository/generated_schedule_date_mapper.hpp"
#include "ores.trading.core/repository/instrument_option_entity.hpp"
#include "ores.trading.core/repository/instrument_option_exercise_fee_entity.hpp"
#include "ores.trading.core/repository/instrument_option_exercise_fee_mapper.hpp"
#include "ores.trading.core/repository/instrument_option_exercise_price_entity.hpp"
#include "ores.trading.core/repository/instrument_option_exercise_price_mapper.hpp"
#include "ores.trading.core/repository/instrument_option_mapper.hpp"
#include "ores.trading.core/repository/instrument_option_payment_date_entity.hpp"
#include "ores.trading.core/repository/instrument_option_payment_date_mapper.hpp"
#include "ores.trading.core/repository/instrument_option_premium_entity.hpp"
#include "ores.trading.core/repository/instrument_option_premium_mapper.hpp"
#include "ores.trading.core/repository/instrument_schedule_date_entity.hpp"
#include "ores.trading.core/repository/instrument_schedule_date_mapper.hpp"
#include "ores.trading.core/repository/instrument_schedule_entity.hpp"
#include "ores.trading.core/repository/instrument_schedule_mapper.hpp"
#include "ores.trading.core/repository/instrument_strike_entity.hpp"
#include "ores.trading.core/repository/instrument_strike_mapper.hpp"
#include "ores.trading.core/repository/range_bound_entity.hpp"
#include "ores.trading.core/repository/range_bound_mapper.hpp"

namespace ores::trading::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

namespace {

auto& lg() {
    static auto instance =
        ores::logging::make_logger("ores.trading.repository.parent_scoped_queries");
    return instance;
}

}

std::vector<domain::bond_issue_call_date>
read_call_dates_by_issue_ids(const context& ctx, const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_call_date_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_call_date_entity,
                                             domain::bond_issue_call_date>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_call_date_mapper::map(entities); },
        lg(),
        "Reading bond issue call dates by issue ids.");
}

std::vector<domain::bond_issue_conversion_target>
read_conversion_targets_by_issue_ids(const context& ctx,
                                     const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_conversion_target_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_conversion_target_entity,
                                             domain::bond_issue_conversion_target>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_conversion_target_mapper::map(entities); },
        lg(),
        "Reading bond issue conversion targets by issue ids.");
}

std::vector<domain::bond_leg> read_legs_by_trade_ids(const context& ctx,
                                                     const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_leg_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "leg_role"_c, "leg_number"_c);

    return query_builder::execute_read_query<bond_leg_entity, domain::bond_leg>(
        ctx,
        query,
        [](const auto& entities) { return bond_leg_mapper::map(entities); },
        lg(),
        "Reading bond legs by instrument ids.");
}

std::vector<domain::bond_leg_amount>
read_leg_amounts_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<bond_leg_amount_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                             "valid_to"_c == max) |
        query_builder::order_by(
            "trade_id"_c, "leg_role"_c, "leg_number"_c, "amount_role"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_leg_amount_entity, domain::bond_leg_amount>(
        ctx,
        query,
        [](const auto& entities) { return bond_leg_amount_mapper::map(entities); },
        lg(),
        "Reading bond leg amounts by instrument ids.");
}

std::vector<domain::bond_leg_rate>
read_leg_rates_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_leg_rate_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "leg_role"_c, "leg_number"_c);

    return query_builder::execute_read_query<bond_leg_rate_entity, domain::bond_leg_rate>(
        ctx,
        query,
        [](const auto& entities) { return bond_leg_rate_mapper::map(entities); },
        lg(),
        "Reading bond leg rates by instrument ids.");
}

std::vector<domain::bond_leg_amortization>
read_leg_amortizations_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<bond_leg_amortization_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                             "valid_to"_c == max) |
        query_builder::order_by("trade_id"_c, "leg_role"_c, "leg_number"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_leg_amortization_entity,
                                             domain::bond_leg_amortization>(
        ctx,
        query,
        [](const auto& entities) { return bond_leg_amortization_mapper::map(entities); },
        lg(),
        "Reading bond leg amortizations by instrument ids.");
}

std::vector<domain::bond_issue_leg>
read_issue_legs_by_issue_ids(const context& ctx, const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_leg_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c, "leg_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_entity, domain::bond_issue_leg>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_mapper::map(entities); },
        lg(),
        "Reading bond issue legs by issue ids.");
}

std::vector<domain::bond_issue_leg_amount>
read_issue_leg_amounts_by_issue_ids(const context& ctx, const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<bond_issue_leg_amount_entity>> |
        query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                             "valid_to"_c == max) |
        query_builder::order_by("issue_id"_c, "leg_number"_c, "amount_role"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_amount_entity,
                                             domain::bond_issue_leg_amount>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_amount_mapper::map(entities); },
        lg(),
        "Reading bond issue leg amounts by issue ids.");
}

std::vector<domain::bond_issue_leg_rate>
read_issue_leg_rates_by_issue_ids(const context& ctx, const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_leg_rate_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c, "leg_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_rate_entity,
                                             domain::bond_issue_leg_rate>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_rate_mapper::map(entities); },
        lg(),
        "Reading bond issue leg rates by issue ids.");
}

std::vector<domain::bond_issue_leg_amortization>
read_issue_leg_amortizations_by_issue_ids(const context& ctx,
                                          const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_leg_amortization_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c, "leg_number"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_amortization_entity,
                                             domain::bond_issue_leg_amortization>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_amortization_mapper::map(entities); },
        lg(),
        "Reading bond issue leg amortizations by issue ids.");
}

std::vector<domain::bond_issue_leg_schedule>
read_issue_schedules_by_issue_ids(const context& ctx, const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_leg_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by(
                           "issue_id"_c, "leg_number"_c, "schedule_role"_c, "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_schedule_entity,
                                             domain::bond_issue_leg_schedule>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_schedule_mapper::map(entities); },
        lg(),
        "Reading bond issue leg schedules by issue ids.");
}

std::vector<domain::bond_issue_leg_schedule_date>
read_issue_schedule_dates_by_issue_ids(const context& ctx,
                                       const std::vector<std::string>& issue_ids) {
    if (issue_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_issue_leg_schedule_date_entity>> |
                       query_builder::where("tenant_id"_c == tid && "issue_id"_c.in(issue_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("issue_id"_c,
                                               "leg_number"_c,
                                               "schedule_role"_c,
                                               "schedule_sequence_number"_c,
                                               "sequence_number"_c);

    return query_builder::execute_read_query<bond_issue_leg_schedule_date_entity,
                                             domain::bond_issue_leg_schedule_date>(
        ctx,
        query,
        [](const auto& entities) { return bond_issue_leg_schedule_date_mapper::map(entities); },
        lg(),
        "Reading bond issue leg schedule dates by issue ids.");
}

std::vector<domain::instrument_schedule>
read_schedules_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<instrument_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                             "valid_to"_c == max) |
        query_builder::order_by(
            "trade_id"_c, "owner_role"_c, "owner_number"_c, "schedule_role"_c, "sequence_number"_c);

    return query_builder::execute_read_query<instrument_schedule_entity,
                                             domain::instrument_schedule>(
        ctx,
        query,
        [](const auto& entities) { return instrument_schedule_mapper::map(entities); },
        lg(),
        "Reading instrument schedules by instrument ids.");
}

std::vector<domain::instrument_schedule_date>
read_schedule_dates_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_schedule_date_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c,
                                               "owner_role"_c,
                                               "owner_number"_c,
                                               "schedule_role"_c,
                                               "schedule_sequence_number"_c,
                                               "sequence_number"_c);

    return query_builder::execute_read_query<instrument_schedule_date_entity,
                                             domain::instrument_schedule_date>(
        ctx,
        query,
        [](const auto& entities) { return instrument_schedule_date_mapper::map(entities); },
        lg(),
        "Reading instrument schedule dates by instrument ids.");
}

std::vector<domain::generated_schedule_date>
read_generated_schedule_dates_by_trade_ids(const context& ctx,
                                           const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_date_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c,
                                               "owner_role"_c,
                                               "owner_number"_c,
                                               "generated_kind"_c,
                                               "sequence_number"_c);

    return query_builder::execute_read_query<generated_schedule_date_entity,
                                             domain::generated_schedule_date>(
        ctx,
        query,
        [](const auto& entities) { return generated_schedule_date_mapper::map(entities); },
        lg(),
        "Reading generated schedule dates by trade ids.");
}

std::vector<domain::instrument_option>
read_options_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_option_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c);

    return query_builder::execute_read_query<instrument_option_entity, domain::instrument_option>(
        ctx,
        query,
        [](const auto& entities) { return instrument_option_mapper::map(entities); },
        lg(),
        "Reading instrument options by instrument ids.");
}

std::vector<domain::instrument_option_premium>
read_option_premiums_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_option_premium_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<instrument_option_premium_entity,
                                             domain::instrument_option_premium>(
        ctx,
        query,
        [](const auto& entities) { return instrument_option_premium_mapper::map(entities); },
        lg(),
        "Reading instrument option premiums by instrument ids.");
}

std::vector<domain::instrument_option_exercise_fee>
read_option_exercise_fees_by_trade_ids(const context& ctx,
                                       const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_option_exercise_fee_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<instrument_option_exercise_fee_entity,
                                             domain::instrument_option_exercise_fee>(
        ctx,
        query,
        [](const auto& entities) { return instrument_option_exercise_fee_mapper::map(entities); },
        lg(),
        "Reading instrument option exercise fees by instrument ids.");
}

std::vector<domain::instrument_option_payment_date>
read_option_payment_dates_by_trade_ids(const context& ctx,
                                       const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_option_payment_date_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<instrument_option_payment_date_entity,
                                             domain::instrument_option_payment_date>(
        ctx,
        query,
        [](const auto& entities) { return instrument_option_payment_date_mapper::map(entities); },
        lg(),
        "Reading instrument option payment dates by instrument ids.");
}

std::vector<domain::instrument_option_exercise_price>
read_option_exercise_prices_by_trade_ids(const context& ctx,
                                         const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_option_exercise_price_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<instrument_option_exercise_price_entity,
                                             domain::instrument_option_exercise_price>(
        ctx,
        query,
        [](const auto& entities) { return instrument_option_exercise_price_mapper::map(entities); },
        lg(),
        "Reading instrument option exercise prices by instrument ids.");
}

std::vector<domain::range_bound>
read_range_bounds_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<range_bound_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c, "sequence_number"_c);

    return query_builder::execute_read_query<range_bound_entity, domain::range_bound>(
        ctx,
        query,
        [](const auto& entities) { return range_bound_mapper::map(entities); },
        lg(),
        "Reading range bounds by instrument ids.");
}

std::vector<domain::instrument_strike>
read_strikes_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<instrument_strike_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c);

    return query_builder::execute_read_query<instrument_strike_entity, domain::instrument_strike>(
        ctx,
        query,
        [](const auto& entities) { return instrument_strike_mapper::map(entities); },
        lg(),
        "Reading instrument strikes by instrument ids.");
}

std::vector<domain::bond_forward>
read_forwards_by_trade_ids(const context& ctx, const std::vector<std::string>& trade_ids) {
    if (trade_ids.empty())
        return {};
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<bond_forward_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("trade_id"_c);

    return query_builder::execute_read_query<bond_forward_entity, domain::bond_forward>(
        ctx,
        query,
        [](const auto& entities) { return bond_forward_mapper::map(entities); },
        lg(),
        "Reading bond forwards by instrument ids.");
}

}
