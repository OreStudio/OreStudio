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
 * Template: cpp_trade_type_batch.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_TRADING_API_DOMAIN_INSTRUMENT_BATCH_HPP
#define ORES_TRADING_API_DOMAIN_INSTRUMENT_BATCH_HPP

#include "ores.trading.api/domain/ascot_codec.hpp"
#include "ores.trading.api/domain/autocallable_instrument_codec.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_tranche_codec.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_tranche_notional_codec.hpp"
#include "ores.trading.api/domain/basket_swap_period_codec.hpp"
#include "ores.trading.api/domain/bond_amortization_data.hpp"
#include "ores.trading.api/domain/bond_fixed_leg_data.hpp"
#include "ores.trading.api/domain/bond_float_data.hpp"
#include "ores.trading.api/domain/bond_floating_leg_data.hpp"
#include "ores.trading.api/domain/bond_formula_based_leg_data.hpp"
#include "ores.trading.api/domain/bond_forward_codec.hpp"
#include "ores.trading.api/domain/bond_forward_premium.hpp"
#include "ores.trading.api/domain/bond_forward_settlement.hpp"
#include "ores.trading.api/domain/bond_future_codec.hpp"
#include "ores.trading.api/domain/bond_instrument_codec.hpp"
#include "ores.trading.api/domain/bond_instrument_data.hpp"
#include "ores.trading.api/domain/bond_issue_call_date_codec.hpp"
#include "ores.trading.api/domain/bond_issue_codec.hpp"
#include "ores.trading.api/domain/bond_issue_conversion_target_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_amortization_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_amount_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_rate_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_schedule_codec.hpp"
#include "ores.trading.api/domain/bond_issue_leg_schedule_date_codec.hpp"
#include "ores.trading.api/domain/bond_leg_amortization_codec.hpp"
#include "ores.trading.api/domain/bond_leg_amount_codec.hpp"
#include "ores.trading.api/domain/bond_leg_codec.hpp"
#include "ores.trading.api/domain/bond_leg_data.hpp"
#include "ores.trading.api/domain/bond_leg_rate_codec.hpp"
#include "ores.trading.api/domain/bond_leg_rate_data.hpp"
#include "ores.trading.api/domain/bond_option_codec.hpp"
#include "ores.trading.api/domain/bond_option_data.hpp"
#include "ores.trading.api/domain/bond_option_exercise.hpp"
#include "ores.trading.api/domain/bond_option_exercise_fee.hpp"
#include "ores.trading.api/domain/bond_option_payment_data.hpp"
#include "ores.trading.api/domain/bond_option_payment_rules.hpp"
#include "ores.trading.api/domain/bond_option_premium.hpp"
#include "ores.trading.api/domain/bond_option_settlement.hpp"
#include "ores.trading.api/domain/bond_repo_codec.hpp"
#include "ores.trading.api/domain/bond_schedule_data.hpp"
#include "ores.trading.api/domain/bond_schedule_dates.hpp"
#include "ores.trading.api/domain/bond_schedule_rules.hpp"
#include "ores.trading.api/domain/bond_settlement_data.hpp"
#include "ores.trading.api/domain/bond_strike_data.hpp"
#include "ores.trading.api/domain/bond_stub_interpolation.hpp"
#include "ores.trading.api/domain/bond_trs_codec.hpp"
#include "ores.trading.api/domain/callable_swap_call_date_codec.hpp"
#include "ores.trading.api/domain/callable_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/cap_floor_instrument_codec.hpp"
#include "ores.trading.api/domain/cash_position_instrument_codec.hpp"
#include "ores.trading.api/domain/cbo_basket_member_codec.hpp"
#include "ores.trading.api/domain/cbo_instrument_codec.hpp"
#include "ores.trading.api/domain/cbo_structure_codec.hpp"
#include "ores.trading.api/domain/cbo_tranche_codec.hpp"
#include "ores.trading.api/domain/commodity_basket_constituent_codec.hpp"
#include "ores.trading.api/domain/commodity_instrument_codec.hpp"
#include "ores.trading.api/domain/composite_instrument_codec.hpp"
#include "ores.trading.api/domain/credit_basket_constituent_codec.hpp"
#include "ores.trading.api/domain/credit_default_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/credit_instrument_codec.hpp"
#include "ores.trading.api/domain/credit_linked_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/double_digital_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_accumulator_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_asian_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_barrier_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_basket_constituent_codec.hpp"
#include "ores.trading.api/domain/equity_basket_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_basket_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_best_entry_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_digital_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_forward_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_forward_volatility_agreement_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_generic_barrier_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_pairwise_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_position_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_position_option_underlying_codec.hpp"
#include "ores.trading.api/domain/equity_strike_resettable_option_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/equity_window_barrier_option_instrument_codec.hpp"
#include "ores.trading.api/domain/european_option_barrier_instrument_codec.hpp"
#include "ores.trading.api/domain/flexi_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/flexi_swap_lower_notional_codec.hpp"
#include "ores.trading.api/domain/fra_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_accumulator_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_asian_forward_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_asian_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_barrier_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_basket_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_basket_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_best_entry_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_digital_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_forward_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_forward_volatility_agreement_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_pairwise_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_strike_resettable_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_vanilla_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_variance_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_window_barrier_option_instrument_codec.hpp"
#include "ores.trading.api/domain/fx_worst_of_basket_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/index_credit_default_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/index_credit_default_swap_option_instrument_codec.hpp"
#include "ores.trading.api/domain/inflation_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/instrument_barrier_codec.hpp"
#include "ores.trading.api/domain/instrument_barrier_level_codec.hpp"
#include "ores.trading.api/domain/instrument_option_codec.hpp"
#include "ores.trading.api/domain/instrument_option_exercise_fee_codec.hpp"
#include "ores.trading.api/domain/instrument_option_exercise_price_codec.hpp"
#include "ores.trading.api/domain/instrument_option_payment_date_codec.hpp"
#include "ores.trading.api/domain/instrument_option_premium_codec.hpp"
#include "ores.trading.api/domain/instrument_schedule_codec.hpp"
#include "ores.trading.api/domain/instrument_schedule_date_codec.hpp"
#include "ores.trading.api/domain/instrument_strike_codec.hpp"
#include "ores.trading.api/domain/instrument_underlying_codec.hpp"
#include "ores.trading.api/domain/instrument_value_codec.hpp"
#include "ores.trading.api/domain/knock_out_swap_instrument_codec.hpp"
#include "ores.trading.api/domain/performance_option_instrument_codec.hpp"
#include "ores.trading.api/domain/range_bound_codec.hpp"
#include "ores.trading.api/domain/rate_digital_option_instrument_codec.hpp"
#include "ores.trading.api/domain/rate_instrument_codec.hpp"
#include "ores.trading.api/domain/risk_participation_agreement_instrument_codec.hpp"
#include "ores.trading.api/domain/scripted_instrument_codec.hpp"
#include "ores.trading.api/domain/scripted_parameter_codec.hpp"
#include "ores.trading.api/domain/scripted_parameter_value_codec.hpp"
#include "ores.trading.api/domain/structure_member_codec.hpp"
#include "ores.trading.api/domain/swap_leg_amortization_codec.hpp"
#include "ores.trading.api/domain/swap_leg_amount_codec.hpp"
#include "ores.trading.api/domain/swap_leg_codec.hpp"
#include "ores.trading.api/domain/swap_leg_indexing_codec.hpp"
#include "ores.trading.api/domain/swap_leg_rate_codec.hpp"
#include "ores.trading.api/domain/swaption_instrument_codec.hpp"
#include "ores.trading.api/domain/synthetic_cdo_instrument_codec.hpp"
#include "ores.trading.api/domain/trade_type_routing.hpp"
#include "ores.trading.api/domain/vanilla_swap_instrument_codec.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <boost/uuid/uuid.hpp>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

namespace ores::trading::domain {

/**
 * @brief Every instrument and instrument child an export carries, one typed
 * array per entity.
 *
 * Generated from ores.trading.trade_type_catalogue. A std::variant cannot
 * cross the wire, because the wire names no alternative, and neither can a payload
 * that encodes one in a string. The tag therefore lives on the container
 * instead of on every element: each element carries the trade id it belongs
 * to, and the array it sits in states its type. A receiver joins an array to a
 * trade by that id, so no element needs a discriminator.
 */
struct instrument_batch {
    /**
     * @brief The autocallable_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::autocallable_instrument> autocallable_instruments;
    /**
     * @brief The bond_instrument_data rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_instrument_data> bond_instruments;
    /**
     * @brief The cash_position_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cash_position_instrument> cash_position_instruments;
    /**
     * @brief The commodity_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::commodity_instrument> commodity_instruments;
    /**
     * @brief The composite_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::composite_instrument> composite_instruments;
    /**
     * @brief The credit_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::credit_instrument> credit_instruments;
    /**
     * @brief The double_digital_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::double_digital_option_instrument>
        double_digital_option_instruments;
    /**
     * @brief The equity_accumulator_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_accumulator_instrument>
        equity_accumulator_instruments;
    /**
     * @brief The equity_asian_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_asian_option_instrument>
        equity_asian_option_instruments;
    /**
     * @brief The equity_barrier_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_barrier_option_instrument>
        equity_barrier_option_instruments;
    /**
     * @brief The equity_basket_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_basket_option_instrument>
        equity_basket_option_instruments;
    /**
     * @brief The equity_basket_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_basket_variance_swap_instrument>
        equity_basket_variance_swap_instruments;
    /**
     * @brief The equity_best_entry_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_best_entry_option_instrument>
        equity_best_entry_option_instruments;
    /**
     * @brief The equity_digital_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_digital_option_instrument>
        equity_digital_option_instruments;
    /**
     * @brief The equity_forward_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_forward_instrument> equity_forward_instruments;
    /**
     * @brief The equity_forward_volatility_agreement_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_forward_volatility_agreement_instrument>
        equity_forward_volatility_agreement_instruments;
    /**
     * @brief The equity_generic_barrier_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_generic_barrier_option_instrument>
        equity_generic_barrier_option_instruments;
    /**
     * @brief The equity_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_option_instrument> equity_option_instruments;
    /**
     * @brief The equity_pairwise_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_pairwise_variance_swap_instrument>
        equity_pairwise_variance_swap_instruments;
    /**
     * @brief The equity_position_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_position_instrument> equity_position_instruments;
    /**
     * @brief The equity_strike_resettable_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_strike_resettable_option_instrument>
        equity_strike_resettable_option_instruments;
    /**
     * @brief The equity_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_swap_instrument> equity_swap_instruments;
    /**
     * @brief The equity_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_variance_swap_instrument>
        equity_variance_swap_instruments;
    /**
     * @brief The equity_window_barrier_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_window_barrier_option_instrument>
        equity_window_barrier_option_instruments;
    /**
     * @brief The european_option_barrier_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::european_option_barrier_instrument>
        european_option_barrier_instruments;
    /**
     * @brief The fx_accumulator_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_accumulator_instrument> fx_accumulator_instruments;
    /**
     * @brief The fx_asian_forward_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_asian_forward_instrument> fx_asian_forward_instruments;
    /**
     * @brief The fx_asian_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_asian_option_instrument> fx_asian_option_instruments;
    /**
     * @brief The fx_barrier_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_barrier_option_instrument> fx_barrier_option_instruments;
    /**
     * @brief The fx_basket_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_basket_option_instrument> fx_basket_option_instruments;
    /**
     * @brief The fx_basket_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_basket_variance_swap_instrument>
        fx_basket_variance_swap_instruments;
    /**
     * @brief The fx_best_entry_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_best_entry_option_instrument>
        fx_best_entry_option_instruments;
    /**
     * @brief The fx_digital_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_digital_option_instrument> fx_digital_option_instruments;
    /**
     * @brief The fx_forward_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_forward_instrument> fx_forward_instruments;
    /**
     * @brief The fx_forward_volatility_agreement_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_forward_volatility_agreement_instrument>
        fx_forward_volatility_agreement_instruments;
    /**
     * @brief The fx_pairwise_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_pairwise_variance_swap_instrument>
        fx_pairwise_variance_swap_instruments;
    /**
     * @brief The fx_strike_resettable_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_strike_resettable_option_instrument>
        fx_strike_resettable_option_instruments;
    /**
     * @brief The fx_vanilla_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_vanilla_option_instrument> fx_vanilla_option_instruments;
    /**
     * @brief The fx_variance_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_variance_swap_instrument> fx_variance_swap_instruments;
    /**
     * @brief The fx_window_barrier_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_window_barrier_option_instrument>
        fx_window_barrier_option_instruments;
    /**
     * @brief The fx_worst_of_basket_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fx_worst_of_basket_swap_instrument>
        fx_worst_of_basket_swap_instruments;
    /**
     * @brief The performance_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::performance_option_instrument>
        performance_option_instruments;
    /**
     * @brief The rate_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::rate_instrument> rate_instruments;
    /**
     * @brief The scripted_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::scripted_instrument> scripted_instruments;
    /**
     * @brief The bond_issue rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue> bond_issues;
    /**
     * @brief The bond_issue_call_date rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_call_date> bond_issue_call_dates;
    /**
     * @brief The bond_issue_conversion_target rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_conversion_target> bond_issue_conversion_targets;
    /**
     * @brief The bond_issue_leg rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg> bond_issue_legs;
    /**
     * @brief The bond_issue_leg_amortization rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg_amortization> bond_issue_leg_amortizations;
    /**
     * @brief The bond_issue_leg_amount rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg_amount> bond_issue_leg_amounts;
    /**
     * @brief The bond_issue_leg_rate rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg_rate> bond_issue_leg_rates;
    /**
     * @brief The bond_issue_leg_schedule rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg_schedule> bond_issue_leg_schedules;
    /**
     * @brief The bond_issue_leg_schedule_date rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_issue_leg_schedule_date> bond_issue_leg_schedule_dates;
    /**
     * @brief The ascot rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::ascot> ascots;
    /**
     * @brief The bond_forward rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_forward> bond_forwards;
    /**
     * @brief The bond_future rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_future> bond_futures;
    /**
     * @brief The bond_leg rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_leg> bond_legs;
    /**
     * @brief The bond_leg_amortization rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_leg_amortization> bond_leg_amortizations;
    /**
     * @brief The bond_leg_amount rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_leg_amount> bond_leg_amounts;
    /**
     * @brief The bond_leg_rate rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_leg_rate> bond_leg_rates;
    /**
     * @brief The bond_option rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_option> bond_options;
    /**
     * @brief The bond_repo rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_repo> bond_repos;
    /**
     * @brief The bond_trs rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::bond_trs> bond_trs;
    /**
     * @brief The balance_guaranteed_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::balance_guaranteed_swap_instrument>
        balance_guaranteed_swap_instruments;
    /**
     * @brief The balance_guaranteed_swap_tranche rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::balance_guaranteed_swap_tranche>
        balance_guaranteed_swap_tranches;
    /**
     * @brief The balance_guaranteed_swap_tranche_notional rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::balance_guaranteed_swap_tranche_notional>
        balance_guaranteed_swap_tranche_notionals;
    /**
     * @brief The callable_swap_call_date rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::callable_swap_call_date> callable_swap_call_dates;
    /**
     * @brief The callable_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::callable_swap_instrument> callable_swap_instruments;
    /**
     * @brief The cap_floor_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cap_floor_instrument> cap_floor_instruments;
    /**
     * @brief The cbo_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cbo_instrument> cbo_instruments;
    /**
     * @brief The cbo_basket_member rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cbo_basket_member> cbo_basket_members;
    /**
     * @brief The cbo_structure rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cbo_structure> cbo_structures;
    /**
     * @brief The cbo_tranche rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::cbo_tranche> cbo_tranches;
    /**
     * @brief The commodity_basket_constituent rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::commodity_basket_constituent> commodity_basket_constituents;
    /**
     * @brief The credit_basket_constituent rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::credit_basket_constituent> credit_basket_constituents;
    /**
     * @brief The credit_default_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::credit_default_swap_instrument>
        credit_default_swap_instruments;
    /**
     * @brief The credit_linked_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::credit_linked_swap_instrument>
        credit_linked_swap_instruments;
    /**
     * @brief The equity_basket_constituent rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_basket_constituent> equity_basket_constituents;
    /**
     * @brief The basket_swap_period rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::basket_swap_period> basket_swap_periods;
    /**
     * @brief The equity_position_option_underlying rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::equity_position_option_underlying>
        equity_position_option_underlyings;
    /**
     * @brief The flexi_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::flexi_swap_instrument> flexi_swap_instruments;
    /**
     * @brief The flexi_swap_lower_notional rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::flexi_swap_lower_notional> flexi_swap_lower_notionals;
    /**
     * @brief The fra_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::fra_instrument> fra_instruments;
    /**
     * @brief The index_credit_default_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::index_credit_default_swap_instrument>
        index_credit_default_swap_instruments;
    /**
     * @brief The index_credit_default_swap_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::index_credit_default_swap_option_instrument>
        index_credit_default_swap_option_instruments;
    /**
     * @brief The inflation_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::inflation_swap_instrument> inflation_swap_instruments;
    /**
     * @brief The instrument_barrier rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_barrier> instrument_barriers;
    /**
     * @brief The instrument_barrier_level rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_barrier_level> instrument_barrier_levels;
    /**
     * @brief The instrument_option rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_option> instrument_options;
    /**
     * @brief The instrument_option_exercise_fee rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_option_exercise_fee>
        instrument_option_exercise_fees;
    /**
     * @brief The instrument_option_exercise_price rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_option_exercise_price>
        instrument_option_exercise_prices;
    /**
     * @brief The instrument_option_payment_date rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_option_payment_date>
        instrument_option_payment_dates;
    /**
     * @brief The instrument_option_premium rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_option_premium> instrument_option_premiums;
    /**
     * @brief The instrument_schedule rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_schedule> instrument_schedules;
    /**
     * @brief The instrument_schedule_date rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_schedule_date> instrument_schedule_dates;
    /**
     * @brief The instrument_strike rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_strike> instrument_strikes;
    /**
     * @brief The instrument_underlying rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_underlying> instrument_underlyings;
    /**
     * @brief The instrument_value rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::instrument_value> instrument_values;
    /**
     * @brief The knock_out_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::knock_out_swap_instrument> knock_out_swap_instruments;
    /**
     * @brief The range_bound rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::range_bound> range_bounds;
    /**
     * @brief The rate_digital_option_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::rate_digital_option_instrument>
        rate_digital_option_instruments;
    /**
     * @brief The risk_participation_agreement_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::risk_participation_agreement_instrument>
        risk_participation_agreement_instruments;
    /**
     * @brief The swap_leg rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swap_leg> swap_legs;
    /**
     * @brief The swap_leg_amount rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swap_leg_amount> swap_leg_amounts;
    /**
     * @brief The swap_leg_indexing rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swap_leg_indexing> swap_leg_indexings;
    /**
     * @brief The swap_leg_amortization rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swap_leg_amortization> swap_leg_amortizations;
    /**
     * @brief The swap_leg_rate rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swap_leg_rate> swap_leg_rates;
    /**
     * @brief The scripted_parameter rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::scripted_parameter> scripted_parameters;
    /**
     * @brief The scripted_parameter_value rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::scripted_parameter_value> scripted_parameter_values;
    /**
     * @brief The structure_member rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::structure_member> structure_members;
    /**
     * @brief The swaption_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::swaption_instrument> swaption_instruments;
    /**
     * @brief The synthetic_cdo_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::synthetic_cdo_instrument> synthetic_cdo_instruments;
    /**
     * @brief The vanilla_swap_instrument rows, keyed by trade id.
     */
    std::vector<ores::trading::domain::vanilla_swap_instrument> vanilla_swap_instruments;

    friend bool operator==(const instrument_batch&, const instrument_batch&) = default;
};

/**
 * @brief Whether a batch member is keyed by a trade id. A security's own rows,
 * such as a bond issue and its legs, are keyed by the security instead.
 */
template <typename T>
concept keyed_by_trade = requires(const T& v) { v.identity.trade_id; } || requires(const T& v) {
    v.instrument.identity.trade_id;
} || requires(const T& v) { v.trade_id; };

/**
 * @brief The trade id a batch member is keyed by.
 *
 * A generated entity nests its key in an identity group, a document container
 * holds the entity that does, and a flat child states it directly. The reader
 * picks the shape the member has, so no member needs its own accessor and a
 * model that gains or loses the group needs no change here.
 */
template <keyed_by_trade T>
[[nodiscard]] boost::uuids::uuid trade_id_of(const T& v) {
    if constexpr (requires { v.identity.trade_id; })
        return v.identity.trade_id;
    else if constexpr (requires { v.instrument.identity.trade_id; })
        return v.instrument.identity.trade_id;
    else
        return v.trade_id;
}

/**
 * @brief Adds one autocallable_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, autocallable_instrument v) {
    batch.autocallable_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one bond_instrument_data to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_instrument_data v) {
    batch.bond_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one cash_position_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, cash_position_instrument v) {
    batch.cash_position_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one commodity_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, commodity_instrument v) {
    batch.commodity_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one composite_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, composite_instrument v) {
    batch.composite_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one credit_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, credit_instrument v) {
    batch.credit_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one double_digital_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, double_digital_option_instrument v) {
    batch.double_digital_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_accumulator_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_accumulator_instrument v) {
    batch.equity_accumulator_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_asian_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_asian_option_instrument v) {
    batch.equity_asian_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_barrier_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_barrier_option_instrument v) {
    batch.equity_barrier_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_basket_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_basket_option_instrument v) {
    batch.equity_basket_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_basket_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_basket_variance_swap_instrument v) {
    batch.equity_basket_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_best_entry_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_best_entry_option_instrument v) {
    batch.equity_best_entry_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_digital_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_digital_option_instrument v) {
    batch.equity_digital_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_forward_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_forward_instrument v) {
    batch.equity_forward_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_forward_volatility_agreement_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_forward_volatility_agreement_instrument v) {
    batch.equity_forward_volatility_agreement_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_generic_barrier_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_generic_barrier_option_instrument v) {
    batch.equity_generic_barrier_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_option_instrument v) {
    batch.equity_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_pairwise_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_pairwise_variance_swap_instrument v) {
    batch.equity_pairwise_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_position_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_position_instrument v) {
    batch.equity_position_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_strike_resettable_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_strike_resettable_option_instrument v) {
    batch.equity_strike_resettable_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_swap_instrument v) {
    batch.equity_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_variance_swap_instrument v) {
    batch.equity_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_window_barrier_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_window_barrier_option_instrument v) {
    batch.equity_window_barrier_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one european_option_barrier_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, european_option_barrier_instrument v) {
    batch.european_option_barrier_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_accumulator_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_accumulator_instrument v) {
    batch.fx_accumulator_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_asian_forward_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_asian_forward_instrument v) {
    batch.fx_asian_forward_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_asian_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_asian_option_instrument v) {
    batch.fx_asian_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_barrier_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_barrier_option_instrument v) {
    batch.fx_barrier_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_basket_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_basket_option_instrument v) {
    batch.fx_basket_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_basket_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_basket_variance_swap_instrument v) {
    batch.fx_basket_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_best_entry_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_best_entry_option_instrument v) {
    batch.fx_best_entry_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_digital_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_digital_option_instrument v) {
    batch.fx_digital_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_forward_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_forward_instrument v) {
    batch.fx_forward_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_forward_volatility_agreement_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_forward_volatility_agreement_instrument v) {
    batch.fx_forward_volatility_agreement_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_pairwise_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_pairwise_variance_swap_instrument v) {
    batch.fx_pairwise_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_strike_resettable_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_strike_resettable_option_instrument v) {
    batch.fx_strike_resettable_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_vanilla_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_vanilla_option_instrument v) {
    batch.fx_vanilla_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_variance_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_variance_swap_instrument v) {
    batch.fx_variance_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_window_barrier_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_window_barrier_option_instrument v) {
    batch.fx_window_barrier_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one fx_worst_of_basket_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fx_worst_of_basket_swap_instrument v) {
    batch.fx_worst_of_basket_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one performance_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, performance_option_instrument v) {
    batch.performance_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one rate_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, rate_instrument v) {
    batch.rate_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one scripted_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, scripted_instrument v) {
    batch.scripted_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue v) {
    batch.bond_issues.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_call_date to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_call_date v) {
    batch.bond_issue_call_dates.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_conversion_target to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_conversion_target v) {
    batch.bond_issue_conversion_targets.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg v) {
    batch.bond_issue_legs.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg_amortization to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg_amortization v) {
    batch.bond_issue_leg_amortizations.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg_amount to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg_amount v) {
    batch.bond_issue_leg_amounts.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg_rate to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg_rate v) {
    batch.bond_issue_leg_rates.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg_schedule to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg_schedule v) {
    batch.bond_issue_leg_schedules.push_back(std::move(v));
}

/**
 * @brief Adds one bond_issue_leg_schedule_date to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_issue_leg_schedule_date v) {
    batch.bond_issue_leg_schedule_dates.push_back(std::move(v));
}

/**
 * @brief Adds one ascot to the array that holds its type.
 */
inline void append(instrument_batch& batch, ascot v) {
    batch.ascots.push_back(std::move(v));
}

/**
 * @brief Adds one bond_forward to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_forward v) {
    batch.bond_forwards.push_back(std::move(v));
}

/**
 * @brief Adds one bond_future to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_future v) {
    batch.bond_futures.push_back(std::move(v));
}

/**
 * @brief Adds one bond_leg to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_leg v) {
    batch.bond_legs.push_back(std::move(v));
}

/**
 * @brief Adds one bond_leg_amortization to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_leg_amortization v) {
    batch.bond_leg_amortizations.push_back(std::move(v));
}

/**
 * @brief Adds one bond_leg_amount to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_leg_amount v) {
    batch.bond_leg_amounts.push_back(std::move(v));
}

/**
 * @brief Adds one bond_leg_rate to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_leg_rate v) {
    batch.bond_leg_rates.push_back(std::move(v));
}

/**
 * @brief Adds one bond_option to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_option v) {
    batch.bond_options.push_back(std::move(v));
}

/**
 * @brief Adds one bond_repo to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_repo v) {
    batch.bond_repos.push_back(std::move(v));
}

/**
 * @brief Adds one bond_trs to the array that holds its type.
 */
inline void append(instrument_batch& batch, bond_trs v) {
    batch.bond_trs.push_back(std::move(v));
}

/**
 * @brief Adds one balance_guaranteed_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, balance_guaranteed_swap_instrument v) {
    batch.balance_guaranteed_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one balance_guaranteed_swap_tranche to the array that holds its type.
 */
inline void append(instrument_batch& batch, balance_guaranteed_swap_tranche v) {
    batch.balance_guaranteed_swap_tranches.push_back(std::move(v));
}

/**
 * @brief Adds one balance_guaranteed_swap_tranche_notional to the array that holds its type.
 */
inline void append(instrument_batch& batch, balance_guaranteed_swap_tranche_notional v) {
    batch.balance_guaranteed_swap_tranche_notionals.push_back(std::move(v));
}

/**
 * @brief Adds one callable_swap_call_date to the array that holds its type.
 */
inline void append(instrument_batch& batch, callable_swap_call_date v) {
    batch.callable_swap_call_dates.push_back(std::move(v));
}

/**
 * @brief Adds one callable_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, callable_swap_instrument v) {
    batch.callable_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one cap_floor_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, cap_floor_instrument v) {
    batch.cap_floor_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one cbo_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, cbo_instrument v) {
    batch.cbo_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one cbo_basket_member to the array that holds its type.
 */
inline void append(instrument_batch& batch, cbo_basket_member v) {
    batch.cbo_basket_members.push_back(std::move(v));
}

/**
 * @brief Adds one cbo_structure to the array that holds its type.
 */
inline void append(instrument_batch& batch, cbo_structure v) {
    batch.cbo_structures.push_back(std::move(v));
}

/**
 * @brief Adds one cbo_tranche to the array that holds its type.
 */
inline void append(instrument_batch& batch, cbo_tranche v) {
    batch.cbo_tranches.push_back(std::move(v));
}

/**
 * @brief Adds one commodity_basket_constituent to the array that holds its type.
 */
inline void append(instrument_batch& batch, commodity_basket_constituent v) {
    batch.commodity_basket_constituents.push_back(std::move(v));
}

/**
 * @brief Adds one credit_basket_constituent to the array that holds its type.
 */
inline void append(instrument_batch& batch, credit_basket_constituent v) {
    batch.credit_basket_constituents.push_back(std::move(v));
}

/**
 * @brief Adds one credit_default_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, credit_default_swap_instrument v) {
    batch.credit_default_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one credit_linked_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, credit_linked_swap_instrument v) {
    batch.credit_linked_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one equity_basket_constituent to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_basket_constituent v) {
    batch.equity_basket_constituents.push_back(std::move(v));
}

/**
 * @brief Adds one basket_swap_period to the array that holds its type.
 */
inline void append(instrument_batch& batch, basket_swap_period v) {
    batch.basket_swap_periods.push_back(std::move(v));
}

/**
 * @brief Adds one equity_position_option_underlying to the array that holds its type.
 */
inline void append(instrument_batch& batch, equity_position_option_underlying v) {
    batch.equity_position_option_underlyings.push_back(std::move(v));
}

/**
 * @brief Adds one flexi_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, flexi_swap_instrument v) {
    batch.flexi_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one flexi_swap_lower_notional to the array that holds its type.
 */
inline void append(instrument_batch& batch, flexi_swap_lower_notional v) {
    batch.flexi_swap_lower_notionals.push_back(std::move(v));
}

/**
 * @brief Adds one fra_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, fra_instrument v) {
    batch.fra_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one index_credit_default_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, index_credit_default_swap_instrument v) {
    batch.index_credit_default_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one index_credit_default_swap_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, index_credit_default_swap_option_instrument v) {
    batch.index_credit_default_swap_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one inflation_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, inflation_swap_instrument v) {
    batch.inflation_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_barrier to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_barrier v) {
    batch.instrument_barriers.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_barrier_level to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_barrier_level v) {
    batch.instrument_barrier_levels.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_option to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_option v) {
    batch.instrument_options.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_option_exercise_fee to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_option_exercise_fee v) {
    batch.instrument_option_exercise_fees.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_option_exercise_price to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_option_exercise_price v) {
    batch.instrument_option_exercise_prices.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_option_payment_date to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_option_payment_date v) {
    batch.instrument_option_payment_dates.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_option_premium to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_option_premium v) {
    batch.instrument_option_premiums.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_schedule to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_schedule v) {
    batch.instrument_schedules.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_schedule_date to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_schedule_date v) {
    batch.instrument_schedule_dates.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_strike to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_strike v) {
    batch.instrument_strikes.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_underlying to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_underlying v) {
    batch.instrument_underlyings.push_back(std::move(v));
}

/**
 * @brief Adds one instrument_value to the array that holds its type.
 */
inline void append(instrument_batch& batch, instrument_value v) {
    batch.instrument_values.push_back(std::move(v));
}

/**
 * @brief Adds one knock_out_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, knock_out_swap_instrument v) {
    batch.knock_out_swap_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one range_bound to the array that holds its type.
 */
inline void append(instrument_batch& batch, range_bound v) {
    batch.range_bounds.push_back(std::move(v));
}

/**
 * @brief Adds one rate_digital_option_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, rate_digital_option_instrument v) {
    batch.rate_digital_option_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one risk_participation_agreement_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, risk_participation_agreement_instrument v) {
    batch.risk_participation_agreement_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one swap_leg to the array that holds its type.
 */
inline void append(instrument_batch& batch, swap_leg v) {
    batch.swap_legs.push_back(std::move(v));
}

/**
 * @brief Adds one swap_leg_amount to the array that holds its type.
 */
inline void append(instrument_batch& batch, swap_leg_amount v) {
    batch.swap_leg_amounts.push_back(std::move(v));
}

/**
 * @brief Adds one swap_leg_indexing to the array that holds its type.
 */
inline void append(instrument_batch& batch, swap_leg_indexing v) {
    batch.swap_leg_indexings.push_back(std::move(v));
}

/**
 * @brief Adds one swap_leg_amortization to the array that holds its type.
 */
inline void append(instrument_batch& batch, swap_leg_amortization v) {
    batch.swap_leg_amortizations.push_back(std::move(v));
}

/**
 * @brief Adds one swap_leg_rate to the array that holds its type.
 */
inline void append(instrument_batch& batch, swap_leg_rate v) {
    batch.swap_leg_rates.push_back(std::move(v));
}

/**
 * @brief Adds one scripted_parameter to the array that holds its type.
 */
inline void append(instrument_batch& batch, scripted_parameter v) {
    batch.scripted_parameters.push_back(std::move(v));
}

/**
 * @brief Adds one scripted_parameter_value to the array that holds its type.
 */
inline void append(instrument_batch& batch, scripted_parameter_value v) {
    batch.scripted_parameter_values.push_back(std::move(v));
}

/**
 * @brief Adds one structure_member to the array that holds its type.
 */
inline void append(instrument_batch& batch, structure_member v) {
    batch.structure_members.push_back(std::move(v));
}

/**
 * @brief Adds one swaption_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, swaption_instrument v) {
    batch.swaption_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one synthetic_cdo_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, synthetic_cdo_instrument v) {
    batch.synthetic_cdo_instruments.push_back(std::move(v));
}

/**
 * @brief Adds one vanilla_swap_instrument to the array that holds its type.
 */
inline void append(instrument_batch& batch, vanilla_swap_instrument v) {
    batch.vanilla_swap_instruments.push_back(std::move(v));
}

/**
 * @brief The member of an array that belongs to the trade, or null.
 */
template <typename T>
[[nodiscard]] const T* find(const std::vector<T>& members, boost::uuids::uuid trade_id) {
    for (const auto& member : members)
        if (trade_id_of(member) == trade_id)
            return &member;
    return nullptr;
}

/**
 * @brief Every member of an array that belongs to the trade, in array order.
 */
template <typename T>
[[nodiscard]] std::vector<T> find_all(const std::vector<T>& members, boost::uuids::uuid trade_id) {
    std::vector<T> found;
    for (const auto& member : members)
        if (trade_id_of(member) == trade_id)
            found.push_back(member);
    return found;
}

/**
 * @brief The array that holds the rows of an instrument table, named as the
 * wire names it.
 */
[[nodiscard]] constexpr std::string_view batch_member_of(instrument_table table) {
    switch (table) {
        case instrument_table::autocallable_instrument:
            return "autocallable_instruments";
        case instrument_table::bond_instrument:
            return "bond_instruments";
        case instrument_table::cash_position_instrument:
            return "cash_position_instruments";
        case instrument_table::commodity_instrument:
            return "commodity_instruments";
        case instrument_table::composite_instrument:
            return "composite_instruments";
        case instrument_table::credit_instrument:
            return "credit_instruments";
        case instrument_table::double_digital_option_instrument:
            return "double_digital_option_instruments";
        case instrument_table::equity_accumulator_instrument:
            return "equity_accumulator_instruments";
        case instrument_table::equity_asian_option_instrument:
            return "equity_asian_option_instruments";
        case instrument_table::equity_barrier_option_instrument:
            return "equity_barrier_option_instruments";
        case instrument_table::equity_basket_option_instrument:
            return "equity_basket_option_instruments";
        case instrument_table::equity_basket_variance_swap_instrument:
            return "equity_basket_variance_swap_instruments";
        case instrument_table::equity_best_entry_option_instrument:
            return "equity_best_entry_option_instruments";
        case instrument_table::equity_digital_option_instrument:
            return "equity_digital_option_instruments";
        case instrument_table::equity_forward_instrument:
            return "equity_forward_instruments";
        case instrument_table::equity_forward_volatility_agreement_instrument:
            return "equity_forward_volatility_agreement_instruments";
        case instrument_table::equity_generic_barrier_option_instrument:
            return "equity_generic_barrier_option_instruments";
        case instrument_table::equity_option_instrument:
            return "equity_option_instruments";
        case instrument_table::equity_pairwise_variance_swap_instrument:
            return "equity_pairwise_variance_swap_instruments";
        case instrument_table::equity_position_instrument:
            return "equity_position_instruments";
        case instrument_table::equity_strike_resettable_option_instrument:
            return "equity_strike_resettable_option_instruments";
        case instrument_table::equity_swap_instrument:
            return "equity_swap_instruments";
        case instrument_table::equity_variance_swap_instrument:
            return "equity_variance_swap_instruments";
        case instrument_table::equity_window_barrier_option_instrument:
            return "equity_window_barrier_option_instruments";
        case instrument_table::european_option_barrier_instrument:
            return "european_option_barrier_instruments";
        case instrument_table::fx_accumulator_instrument:
            return "fx_accumulator_instruments";
        case instrument_table::fx_asian_forward_instrument:
            return "fx_asian_forward_instruments";
        case instrument_table::fx_asian_option_instrument:
            return "fx_asian_option_instruments";
        case instrument_table::fx_barrier_option_instrument:
            return "fx_barrier_option_instruments";
        case instrument_table::fx_basket_option_instrument:
            return "fx_basket_option_instruments";
        case instrument_table::fx_basket_variance_swap_instrument:
            return "fx_basket_variance_swap_instruments";
        case instrument_table::fx_best_entry_option_instrument:
            return "fx_best_entry_option_instruments";
        case instrument_table::fx_digital_option_instrument:
            return "fx_digital_option_instruments";
        case instrument_table::fx_forward_instrument:
            return "fx_forward_instruments";
        case instrument_table::fx_forward_volatility_agreement_instrument:
            return "fx_forward_volatility_agreement_instruments";
        case instrument_table::fx_pairwise_variance_swap_instrument:
            return "fx_pairwise_variance_swap_instruments";
        case instrument_table::fx_strike_resettable_option_instrument:
            return "fx_strike_resettable_option_instruments";
        case instrument_table::fx_vanilla_option_instrument:
            return "fx_vanilla_option_instruments";
        case instrument_table::fx_variance_swap_instrument:
            return "fx_variance_swap_instruments";
        case instrument_table::fx_window_barrier_option_instrument:
            return "fx_window_barrier_option_instruments";
        case instrument_table::fx_worst_of_basket_swap_instrument:
            return "fx_worst_of_basket_swap_instruments";
        case instrument_table::performance_option_instrument:
            return "performance_option_instruments";
        case instrument_table::rate_instrument:
            return "rate_instruments";
        case instrument_table::scripted_instrument:
            return "scripted_instruments";
    }
    return {};
}

/**
 * @brief The arrays of a batch, named as the wire names them and in the order
 * the type declares them.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<instrument_batch>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"autocallable_instruments",
                                      &instrument_batch::autocallable_instruments},
        ::ores::utility::codec::field{"bond_instruments", &instrument_batch::bond_instruments},
        ::ores::utility::codec::field{"cash_position_instruments",
                                      &instrument_batch::cash_position_instruments},
        ::ores::utility::codec::field{"commodity_instruments",
                                      &instrument_batch::commodity_instruments},
        ::ores::utility::codec::field{"composite_instruments",
                                      &instrument_batch::composite_instruments},
        ::ores::utility::codec::field{"credit_instruments", &instrument_batch::credit_instruments},
        ::ores::utility::codec::field{"double_digital_option_instruments",
                                      &instrument_batch::double_digital_option_instruments},
        ::ores::utility::codec::field{"equity_accumulator_instruments",
                                      &instrument_batch::equity_accumulator_instruments},
        ::ores::utility::codec::field{"equity_asian_option_instruments",
                                      &instrument_batch::equity_asian_option_instruments},
        ::ores::utility::codec::field{"equity_barrier_option_instruments",
                                      &instrument_batch::equity_barrier_option_instruments},
        ::ores::utility::codec::field{"equity_basket_option_instruments",
                                      &instrument_batch::equity_basket_option_instruments},
        ::ores::utility::codec::field{"equity_basket_variance_swap_instruments",
                                      &instrument_batch::equity_basket_variance_swap_instruments},
        ::ores::utility::codec::field{"equity_best_entry_option_instruments",
                                      &instrument_batch::equity_best_entry_option_instruments},
        ::ores::utility::codec::field{"equity_digital_option_instruments",
                                      &instrument_batch::equity_digital_option_instruments},
        ::ores::utility::codec::field{"equity_forward_instruments",
                                      &instrument_batch::equity_forward_instruments},
        ::ores::utility::codec::field{
            "equity_forward_volatility_agreement_instruments",
            &instrument_batch::equity_forward_volatility_agreement_instruments},
        ::ores::utility::codec::field{"equity_generic_barrier_option_instruments",
                                      &instrument_batch::equity_generic_barrier_option_instruments},
        ::ores::utility::codec::field{"equity_option_instruments",
                                      &instrument_batch::equity_option_instruments},
        ::ores::utility::codec::field{"equity_pairwise_variance_swap_instruments",
                                      &instrument_batch::equity_pairwise_variance_swap_instruments},
        ::ores::utility::codec::field{"equity_position_instruments",
                                      &instrument_batch::equity_position_instruments},
        ::ores::utility::codec::field{
            "equity_strike_resettable_option_instruments",
            &instrument_batch::equity_strike_resettable_option_instruments},
        ::ores::utility::codec::field{"equity_swap_instruments",
                                      &instrument_batch::equity_swap_instruments},
        ::ores::utility::codec::field{"equity_variance_swap_instruments",
                                      &instrument_batch::equity_variance_swap_instruments},
        ::ores::utility::codec::field{"equity_window_barrier_option_instruments",
                                      &instrument_batch::equity_window_barrier_option_instruments},
        ::ores::utility::codec::field{"european_option_barrier_instruments",
                                      &instrument_batch::european_option_barrier_instruments},
        ::ores::utility::codec::field{"fx_accumulator_instruments",
                                      &instrument_batch::fx_accumulator_instruments},
        ::ores::utility::codec::field{"fx_asian_forward_instruments",
                                      &instrument_batch::fx_asian_forward_instruments},
        ::ores::utility::codec::field{"fx_asian_option_instruments",
                                      &instrument_batch::fx_asian_option_instruments},
        ::ores::utility::codec::field{"fx_barrier_option_instruments",
                                      &instrument_batch::fx_barrier_option_instruments},
        ::ores::utility::codec::field{"fx_basket_option_instruments",
                                      &instrument_batch::fx_basket_option_instruments},
        ::ores::utility::codec::field{"fx_basket_variance_swap_instruments",
                                      &instrument_batch::fx_basket_variance_swap_instruments},
        ::ores::utility::codec::field{"fx_best_entry_option_instruments",
                                      &instrument_batch::fx_best_entry_option_instruments},
        ::ores::utility::codec::field{"fx_digital_option_instruments",
                                      &instrument_batch::fx_digital_option_instruments},
        ::ores::utility::codec::field{"fx_forward_instruments",
                                      &instrument_batch::fx_forward_instruments},
        ::ores::utility::codec::field{
            "fx_forward_volatility_agreement_instruments",
            &instrument_batch::fx_forward_volatility_agreement_instruments},
        ::ores::utility::codec::field{"fx_pairwise_variance_swap_instruments",
                                      &instrument_batch::fx_pairwise_variance_swap_instruments},
        ::ores::utility::codec::field{"fx_strike_resettable_option_instruments",
                                      &instrument_batch::fx_strike_resettable_option_instruments},
        ::ores::utility::codec::field{"fx_vanilla_option_instruments",
                                      &instrument_batch::fx_vanilla_option_instruments},
        ::ores::utility::codec::field{"fx_variance_swap_instruments",
                                      &instrument_batch::fx_variance_swap_instruments},
        ::ores::utility::codec::field{"fx_window_barrier_option_instruments",
                                      &instrument_batch::fx_window_barrier_option_instruments},
        ::ores::utility::codec::field{"fx_worst_of_basket_swap_instruments",
                                      &instrument_batch::fx_worst_of_basket_swap_instruments},
        ::ores::utility::codec::field{"performance_option_instruments",
                                      &instrument_batch::performance_option_instruments},
        ::ores::utility::codec::field{"rate_instruments", &instrument_batch::rate_instruments},
        ::ores::utility::codec::field{"scripted_instruments",
                                      &instrument_batch::scripted_instruments},
        ::ores::utility::codec::field{"bond_issues", &instrument_batch::bond_issues},
        ::ores::utility::codec::field{"bond_issue_call_dates",
                                      &instrument_batch::bond_issue_call_dates},
        ::ores::utility::codec::field{"bond_issue_conversion_targets",
                                      &instrument_batch::bond_issue_conversion_targets},
        ::ores::utility::codec::field{"bond_issue_legs", &instrument_batch::bond_issue_legs},
        ::ores::utility::codec::field{"bond_issue_leg_amortizations",
                                      &instrument_batch::bond_issue_leg_amortizations},
        ::ores::utility::codec::field{"bond_issue_leg_amounts",
                                      &instrument_batch::bond_issue_leg_amounts},
        ::ores::utility::codec::field{"bond_issue_leg_rates",
                                      &instrument_batch::bond_issue_leg_rates},
        ::ores::utility::codec::field{"bond_issue_leg_schedules",
                                      &instrument_batch::bond_issue_leg_schedules},
        ::ores::utility::codec::field{"bond_issue_leg_schedule_dates",
                                      &instrument_batch::bond_issue_leg_schedule_dates},
        ::ores::utility::codec::field{"ascots", &instrument_batch::ascots},
        ::ores::utility::codec::field{"bond_forwards", &instrument_batch::bond_forwards},
        ::ores::utility::codec::field{"bond_futures", &instrument_batch::bond_futures},
        ::ores::utility::codec::field{"bond_legs", &instrument_batch::bond_legs},
        ::ores::utility::codec::field{"bond_leg_amortizations",
                                      &instrument_batch::bond_leg_amortizations},
        ::ores::utility::codec::field{"bond_leg_amounts", &instrument_batch::bond_leg_amounts},
        ::ores::utility::codec::field{"bond_leg_rates", &instrument_batch::bond_leg_rates},
        ::ores::utility::codec::field{"bond_options", &instrument_batch::bond_options},
        ::ores::utility::codec::field{"bond_repos", &instrument_batch::bond_repos},
        ::ores::utility::codec::field{"bond_trs", &instrument_batch::bond_trs},
        ::ores::utility::codec::field{"balance_guaranteed_swap_instruments",
                                      &instrument_batch::balance_guaranteed_swap_instruments},
        ::ores::utility::codec::field{"balance_guaranteed_swap_tranches",
                                      &instrument_batch::balance_guaranteed_swap_tranches},
        ::ores::utility::codec::field{"balance_guaranteed_swap_tranche_notionals",
                                      &instrument_batch::balance_guaranteed_swap_tranche_notionals},
        ::ores::utility::codec::field{"callable_swap_call_dates",
                                      &instrument_batch::callable_swap_call_dates},
        ::ores::utility::codec::field{"callable_swap_instruments",
                                      &instrument_batch::callable_swap_instruments},
        ::ores::utility::codec::field{"cap_floor_instruments",
                                      &instrument_batch::cap_floor_instruments},
        ::ores::utility::codec::field{"cbo_instruments", &instrument_batch::cbo_instruments},
        ::ores::utility::codec::field{"cbo_basket_members", &instrument_batch::cbo_basket_members},
        ::ores::utility::codec::field{"cbo_structures", &instrument_batch::cbo_structures},
        ::ores::utility::codec::field{"cbo_tranches", &instrument_batch::cbo_tranches},
        ::ores::utility::codec::field{"commodity_basket_constituents",
                                      &instrument_batch::commodity_basket_constituents},
        ::ores::utility::codec::field{"credit_basket_constituents",
                                      &instrument_batch::credit_basket_constituents},
        ::ores::utility::codec::field{"credit_default_swap_instruments",
                                      &instrument_batch::credit_default_swap_instruments},
        ::ores::utility::codec::field{"credit_linked_swap_instruments",
                                      &instrument_batch::credit_linked_swap_instruments},
        ::ores::utility::codec::field{"equity_basket_constituents",
                                      &instrument_batch::equity_basket_constituents},
        ::ores::utility::codec::field{"basket_swap_periods",
                                      &instrument_batch::basket_swap_periods},
        ::ores::utility::codec::field{"equity_position_option_underlyings",
                                      &instrument_batch::equity_position_option_underlyings},
        ::ores::utility::codec::field{"flexi_swap_instruments",
                                      &instrument_batch::flexi_swap_instruments},
        ::ores::utility::codec::field{"flexi_swap_lower_notionals",
                                      &instrument_batch::flexi_swap_lower_notionals},
        ::ores::utility::codec::field{"fra_instruments", &instrument_batch::fra_instruments},
        ::ores::utility::codec::field{"index_credit_default_swap_instruments",
                                      &instrument_batch::index_credit_default_swap_instruments},
        ::ores::utility::codec::field{
            "index_credit_default_swap_option_instruments",
            &instrument_batch::index_credit_default_swap_option_instruments},
        ::ores::utility::codec::field{"inflation_swap_instruments",
                                      &instrument_batch::inflation_swap_instruments},
        ::ores::utility::codec::field{"instrument_barriers",
                                      &instrument_batch::instrument_barriers},
        ::ores::utility::codec::field{"instrument_barrier_levels",
                                      &instrument_batch::instrument_barrier_levels},
        ::ores::utility::codec::field{"instrument_options", &instrument_batch::instrument_options},
        ::ores::utility::codec::field{"instrument_option_exercise_fees",
                                      &instrument_batch::instrument_option_exercise_fees},
        ::ores::utility::codec::field{"instrument_option_exercise_prices",
                                      &instrument_batch::instrument_option_exercise_prices},
        ::ores::utility::codec::field{"instrument_option_payment_dates",
                                      &instrument_batch::instrument_option_payment_dates},
        ::ores::utility::codec::field{"instrument_option_premiums",
                                      &instrument_batch::instrument_option_premiums},
        ::ores::utility::codec::field{"instrument_schedules",
                                      &instrument_batch::instrument_schedules},
        ::ores::utility::codec::field{"instrument_schedule_dates",
                                      &instrument_batch::instrument_schedule_dates},
        ::ores::utility::codec::field{"instrument_strikes", &instrument_batch::instrument_strikes},
        ::ores::utility::codec::field{"instrument_underlyings",
                                      &instrument_batch::instrument_underlyings},
        ::ores::utility::codec::field{"instrument_values", &instrument_batch::instrument_values},
        ::ores::utility::codec::field{"knock_out_swap_instruments",
                                      &instrument_batch::knock_out_swap_instruments},
        ::ores::utility::codec::field{"range_bounds", &instrument_batch::range_bounds},
        ::ores::utility::codec::field{"rate_digital_option_instruments",
                                      &instrument_batch::rate_digital_option_instruments},
        ::ores::utility::codec::field{"risk_participation_agreement_instruments",
                                      &instrument_batch::risk_participation_agreement_instruments},
        ::ores::utility::codec::field{"swap_legs", &instrument_batch::swap_legs},
        ::ores::utility::codec::field{"swap_leg_amounts", &instrument_batch::swap_leg_amounts},
        ::ores::utility::codec::field{"swap_leg_indexings", &instrument_batch::swap_leg_indexings},
        ::ores::utility::codec::field{"swap_leg_amortizations",
                                      &instrument_batch::swap_leg_amortizations},
        ::ores::utility::codec::field{"swap_leg_rates", &instrument_batch::swap_leg_rates},
        ::ores::utility::codec::field{"scripted_parameters",
                                      &instrument_batch::scripted_parameters},
        ::ores::utility::codec::field{"scripted_parameter_values",
                                      &instrument_batch::scripted_parameter_values},
        ::ores::utility::codec::field{"structure_members", &instrument_batch::structure_members},
        ::ores::utility::codec::field{"swaption_instruments",
                                      &instrument_batch::swaption_instruments},
        ::ores::utility::codec::field{"synthetic_cdo_instruments",
                                      &instrument_batch::synthetic_cdo_instruments},
        ::ores::utility::codec::field{"vanilla_swap_instruments",
                                      &instrument_batch::vanilla_swap_instruments},
    };
}

}

#endif
