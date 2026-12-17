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
#include "ores.trading.api/builders/vanilla_swap_builder.hpp"
#include "leg_rows.hpp"
#include "ores.trading.api/builders/cadence.hpp"
#include "ores.trading.api/builders/day_count.hpp"
#include <optional>
#include <string_view>
#include <utility>
#include <variant>

namespace ores::trading::builders {

namespace {

using marketdata::conventions::lookup_error;

struct leg_conventions final {
    cadence period;
    std::string day_count;
    std::string calendar;
    std::string adjustment;
};

build_error index_error(const lookup_error& error) {
    return {"index", error.reference + ": " + error.reason};
}

/// An overnight index states no adjustment of its own, and accrues modified following.
template <typename Definition>
std::string adjustment_of(const Definition& definition) {
    if constexpr (requires { definition.business_day_convention; })
        return definition.business_day_convention;
    else
        return "MF";
}

/// An Ibor index name ends in its tenor, which is the floating leg's frequency.
std::string tenor_of(const std::string& index_name) {
    return index_name.substr(index_name.rfind('-') + 1);
}

domain::instrument_schedule
schedule_of(int leg_number, const vanilla_swap_terms& terms, const leg_conventions& leg) {
    domain::instrument_schedule row{};
    row.owner_role = "swap";
    row.owner_number = leg_number;
    row.schedule_role = "schedule";
    row.sequence_number = 1;
    row.schedule_kind = "rules";
    row.start_date = terms.start.get();
    row.end_date = terms.maturity.get();
    row.tenor = std::string(leg.period.tenor);
    row.calendar = leg.calendar;
    row.convention = leg.adjustment;
    row.term_convention = leg.adjustment;
    row.rule = "Forward";
    return row;
}

domain::swap_leg conventional_leg(int leg_number,
                                  bool payer,
                                  std::string type,
                                  const vanilla_swap_terms& terms,
                                  const leg_conventions& leg) {
    auto row = rows::swap_leg(leg_number, payer, std::move(type), terms.currency.get());
    row.day_count_fraction_code = leg.day_count;
    row.business_day_convention_code = leg.adjustment;
    row.payment_frequency_code = std::string(leg.period.frequency);
    return row;
}

struct overnight_terms final {
    std::optional<std::string> payment_lag;
    std::optional<int> rate_cutoff;
};

/// The two legs a swap convention gives, and the convention that gave them.
struct swap_legs final {
    leg_conventions floating;
    leg_conventions fixed;
    int fixing_days = 0;
    std::optional<overnight_terms> overnight;
    std::string convention;
};

struct leg_context final {
    const marketdata::conventions::convention_lookup& conventions;
    const vanilla_swap_terms& terms;
    const std::optional<std::string>& fixed_day_count;
    const std::optional<std::string>& fixed_adjustment;
};

std::expected<swap_legs, build_error>
term_legs(const leg_context& context, const marketdata::conventions::index_definition& index) {
    const auto swap = context.terms.convention ?
                          context.conventions.swap_convention_by_id(*context.terms.convention,
                                                                    context.terms.index.get()) :
                          context.conventions.swap_convention_of(context.terms.index.get());
    if (!swap)
        return std::unexpected(index_error(swap.error()));

    const auto float_stated = swap->float_frequency.value_or(tenor_of(swap->index));
    const auto float_period = cadence_of(float_stated);
    if (!float_period)
        return std::unexpected(build_error{"index", swap->id + ": no tenor for " + float_stated});
    const auto fixed_period = cadence_of(swap->fixed_frequency);
    if (!fixed_period)
        return std::unexpected(
            build_error{"index", swap->id + ": no tenor for " + swap->fixed_frequency});

    const auto [floating, fixing_days] = std::visit(
        [&](const auto& definition) {
            return std::pair{leg_conventions{*float_period,
                                             definition.day_count_fraction,
                                             context.conventions.fixing_calendar_of(index),
                                             adjustment_of(definition)},
                             definition.settlement_days};
        },
        index);
    leg_conventions fixed{
        *fixed_period,
        context.fixed_day_count.value_or(swap->fixed_day_count_fraction),
        context.conventions.fixed_calendar_of(*swap).value_or(floating.calendar),
        context.fixed_adjustment.value_or(swap->fixed_convention.value_or(floating.adjustment))};
    return swap_legs{floating, std::move(fixed), fixing_days, std::nullopt, swap->id};
}

/*
 * An overnight swap compounds the index over each period and pays the period's
 * rate at its end, so its floating leg is in arrears and fixes on no lag of its
 * own. Both legs pay on the frequency the OIS convention states for its fixed
 * leg, which is annual where it states none.
 */
std::expected<swap_legs, build_error>
overnight_legs(const leg_context& context,
               const refdata::domain::overnight_index_convention& index) {
    const auto ois = context.terms.convention ?
                         context.conventions.ois_convention_by_id(*context.terms.convention,
                                                                  context.terms.index.get()) :
                         context.conventions.ois_convention_of(context.terms.index.get());
    if (!ois)
        return std::unexpected(index_error(ois.error()));
    const auto stated = ois->fixed_frequency.value_or("1Y");
    const auto period = cadence_of(stated);
    if (!period)
        return std::unexpected(build_error{"index", ois->id + ": no tenor for " + stated});

    leg_conventions floating{*period, index.day_count_fraction, index.fixing_calendar, "MF"};
    leg_conventions fixed{
        *period,
        context.fixed_day_count.value_or(ois->fixed_day_count_fraction),
        ois->fixed_calendar.value_or(floating.calendar),
        context.fixed_adjustment.value_or(ois->fixed_convention.value_or(floating.adjustment))};
    overnight_terms overnight{.payment_lag = ois->payment_lag ?
                                                 std::optional(std::to_string(*ois->payment_lag)) :
                                                 std::nullopt,
                              .rate_cutoff = ois->rate_cutoff};
    return swap_legs{std::move(floating), std::move(fixed), 0, std::move(overnight), ois->id};
}

}

vanilla_swap_builder::vanilla_swap_builder(
    const marketdata::conventions::convention_lookup& conventions, vanilla_swap_terms terms)
    : conventions_(conventions)
    , terms_(std::move(terms)) {}

vanilla_swap_builder& vanilla_swap_builder::fixed_day_count(std::string value) {
    fixed_day_count_ = std::move(value);
    return *this;
}

vanilla_swap_builder& vanilla_swap_builder::fixed_adjustment(std::string value) {
    fixed_adjustment_ = std::move(value);
    return *this;
}

std::expected<domain::swap_instrument_data, build_error> vanilla_swap_builder::build() const {
    if (terms_.notional.get() <= utility::decimal::decimal{})
        return std::unexpected(build_error{"notional", "must be positive"});
    if (terms_.currency.get().empty())
        return std::unexpected(build_error{"currency", "must not be empty"});
    if (terms_.maturity.get() <= terms_.start.get())
        return std::unexpected(build_error{"maturity", "must be after the start"});

    const auto index = conventions_.index_definition_of(terms_.index.get());
    if (!index)
        return std::unexpected(index_error(index.error()));
    const leg_context context{conventions_, terms_, fixed_day_count_, fixed_adjustment_};
    const auto* overnight_index = std::get_if<refdata::domain::overnight_index_convention>(&*index);
    const auto legs = overnight_index != nullptr ? overnight_legs(context, *overnight_index) :
                                                   term_legs(context, *index);
    if (!legs)
        return std::unexpected(legs.error());
    const auto& [floating, fixed, fixing_days, overnight, convention] = *legs;

    const auto fixed_count = trade_day_count_of(fixed.day_count);
    if (!fixed_count)
        return std::unexpected(
            build_error{"index", convention + ": no trade day count for " + fixed.day_count});
    const auto floating_count = trade_day_count_of(floating.day_count);
    if (!floating_count)
        return std::unexpected(
            build_error{"index", convention + ": no trade day count for " + floating.day_count});

    const bool fixed_pays = terms_.fixed_side.get() == side::pay;
    // Built inside the result: gcc 16 misreads the strings of a value-initialised
    // local once it is copied into the expected, and warns that they are uninitialised.
    std::expected<domain::swap_instrument_data, build_error> result(std::in_place);
    auto& out = *result;
    out.header.start_date = terms_.start.get();
    out.header.maturity_date = terms_.maturity.get();
    out.facts = domain::vanilla_swap_instrument{};
    out.legs.push_back(conventional_leg(1, fixed_pays, "Fixed", terms_, fixed));
    out.legs.back().day_count_fraction_code = std::string(*fixed_count);
    auto floating_leg = conventional_leg(2, !fixed_pays, "Floating", terms_, floating);
    floating_leg.day_count_fraction_code = std::string(*floating_count);
    floating_leg.floating_index_code = terms_.index.get().uri();
    floating_leg.fixing_days = fixing_days;
    floating_leg.is_in_arrears = overnight.has_value();
    if (overnight) {
        floating_leg.payment_lag = overnight->payment_lag;
        floating_leg.rate_cutoff = overnight->rate_cutoff;
    }
    out.legs.push_back(std::move(floating_leg));
    out.leg_amounts = {rows::leg_amount(1, terms_.notional.get()),
                       rows::leg_amount(2, terms_.notional.get())};
    out.leg_rates = {rows::leg_rate(1, "fixed", terms_.fixed_rate.get()),
                     rows::leg_rate(2, "spread", utility::decimal::decimal{})};
    out.schedules = {schedule_of(1, terms_, fixed), schedule_of(2, terms_, floating)};
    return result;
}

}
