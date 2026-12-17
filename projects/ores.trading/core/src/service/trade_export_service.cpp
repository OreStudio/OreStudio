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
#include "ores.trading.core/service/trade_export_service.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.trading.api/domain/instrument.hpp"
#include "ores.trading.api/domain/trade_type_routing.hpp"
#include "ores.trading.core/repository/balance_guaranteed_swap_tranche_notional_repository.hpp"
#include "ores.trading.core/repository/balance_guaranteed_swap_tranche_repository.hpp"
#include "ores.trading.core/repository/basket_swap_period_repository.hpp"
#include "ores.trading.core/repository/callable_swap_call_date_repository.hpp"
#include "ores.trading.core/repository/cbo_basket_member_repository.hpp"
#include "ores.trading.core/repository/cbo_structure_repository.hpp"
#include "ores.trading.core/repository/cbo_tranche_repository.hpp"
#include "ores.trading.core/repository/commodity_basket_constituent_repository.hpp"
#include "ores.trading.core/repository/credit_basket_constituent_repository.hpp"
#include "ores.trading.core/repository/equity_basket_constituent_repository.hpp"
#include "ores.trading.core/repository/equity_position_option_underlying_repository.hpp"
#include "ores.trading.core/repository/flexi_swap_lower_notional_repository.hpp"
#include "ores.trading.core/repository/instrument_barrier_level_repository.hpp"
#include "ores.trading.core/repository/instrument_barrier_repository.hpp"
#include "ores.trading.core/repository/instrument_underlying_repository.hpp"
#include "ores.trading.core/repository/instrument_value_repository.hpp"
#include "ores.trading.core/repository/parent_scoped_queries.hpp"
#include "ores.trading.core/repository/range_bound_repository.hpp"
#include "ores.trading.core/repository/scripted_parameter_repository.hpp"
#include "ores.trading.core/repository/scripted_parameter_value_repository.hpp"
#include "ores.trading.core/repository/structure_member_repository.hpp"
#include "ores.trading.core/repository/swap_leg_amortization_repository.hpp"
#include "ores.trading.core/repository/swap_leg_amount_repository.hpp"
#include "ores.trading.core/repository/swap_leg_indexing_repository.hpp"
#include "ores.trading.core/repository/swap_leg_rate_repository.hpp"
#include "ores.trading.core/repository/swap_leg_repository.hpp"
#include "ores.trading.core/repository/trade_repository.hpp"
#include "ores.trading.core/service/autocallable_instrument_service.hpp"
#include "ores.trading.core/service/balance_guaranteed_swap_instrument_service.hpp"
#include "ores.trading.core/service/bond_instrument_reader.hpp"
#include "ores.trading.core/service/callable_swap_instrument_service.hpp"
#include "ores.trading.core/service/cap_floor_instrument_service.hpp"
#include "ores.trading.core/service/cash_position_instrument_service.hpp"
#include "ores.trading.core/service/cbo_instrument_service.hpp"
#include "ores.trading.core/service/commodity_instrument_service.hpp"
#include "ores.trading.core/service/composite_instrument_service.hpp"
#include "ores.trading.core/service/credit_default_swap_instrument_service.hpp"
#include "ores.trading.core/service/credit_instrument_service.hpp"
#include "ores.trading.core/service/credit_linked_swap_instrument_service.hpp"
#include "ores.trading.core/service/double_digital_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_accumulator_instrument_service.hpp"
#include "ores.trading.core/service/equity_asian_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_barrier_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_basket_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_basket_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/equity_best_entry_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_digital_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_forward_instrument_service.hpp"
#include "ores.trading.core/service/equity_forward_volatility_agreement_instrument_service.hpp"
#include "ores.trading.core/service/equity_generic_barrier_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_pairwise_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/equity_position_instrument_service.hpp"
#include "ores.trading.core/service/equity_strike_resettable_option_instrument_service.hpp"
#include "ores.trading.core/service/equity_swap_instrument_service.hpp"
#include "ores.trading.core/service/equity_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/equity_window_barrier_option_instrument_service.hpp"
#include "ores.trading.core/service/european_option_barrier_instrument_service.hpp"
#include "ores.trading.core/service/flexi_swap_instrument_service.hpp"
#include "ores.trading.core/service/fra_instrument_service.hpp"
#include "ores.trading.core/service/fx_accumulator_instrument_service.hpp"
#include "ores.trading.core/service/fx_asian_forward_instrument_service.hpp"
#include "ores.trading.core/service/fx_asian_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_barrier_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_basket_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_basket_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/fx_best_entry_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_digital_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_forward_instrument_service.hpp"
#include "ores.trading.core/service/fx_forward_volatility_agreement_instrument_service.hpp"
#include "ores.trading.core/service/fx_pairwise_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/fx_strike_resettable_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_vanilla_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_variance_swap_instrument_service.hpp"
#include "ores.trading.core/service/fx_window_barrier_option_instrument_service.hpp"
#include "ores.trading.core/service/fx_worst_of_basket_swap_instrument_service.hpp"
#include "ores.trading.core/service/index_credit_default_swap_instrument_service.hpp"
#include "ores.trading.core/service/index_credit_default_swap_option_instrument_service.hpp"
#include "ores.trading.core/service/inflation_swap_instrument_service.hpp"
#include "ores.trading.core/service/knock_out_swap_instrument_service.hpp"
#include "ores.trading.core/service/performance_option_instrument_service.hpp"
#include "ores.trading.core/service/rate_digital_option_instrument_service.hpp"
#include "ores.trading.core/service/rate_instrument_service.hpp"
#include "ores.trading.core/service/risk_participation_agreement_instrument_service.hpp"
#include "ores.trading.core/service/scripted_instrument_service.hpp"
#include "ores.trading.core/service/swaption_instrument_service.hpp"
#include "ores.trading.core/service/synthetic_cdo_instrument_service.hpp"
#include "ores.trading.core/service/trade_envelope_reader.hpp"
#include "ores.trading.core/service/vanilla_swap_instrument_service.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "shared_helpers.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <iterator>
#include <unordered_map>
#include <unordered_set>

namespace ores::trading::service {

using namespace ores::logging;
using messaging::trade_export_item;

namespace {

/**
 * Adds a name beside the ids of a trade's envelope, unless the trade's source
 * already recorded a field of that name.
 */
void add_context(trade_export_item& item, const std::string& name, const std::string& value) {
    if (value.empty())
        return;
    if (!item.envelope)
        item.envelope.emplace();
    auto& fields = item.envelope->additional_fields;
    if (!fields)
        fields.emplace();
    if (std::ranges::any_of(*fields, [&](const auto& f) { return f.name == name; }))
        return;
    fields->push_back({.name = name, .value = value});
}

/**
 * Resolves a page of trades to their instruments and envelopes: bucket the
 * trade ids by the table the trade-type catalogue routes each type to, read
 * each table in one batch, and append what it returns to the page's batch.
 * Every element carries the trade id its instrument does, so nothing here
 * pairs a row with the item it belongs to.
 */
template <typename Ctx>
void populate_instruments_for_trades(const Ctx& ctx,
                                     std::vector<trade_export_item>& items,
                                     domain::instrument_batch& batch) {
    using ores::trading::domain::instrument_table;
    using ores::trading::domain::instrument_table_for;

    // Phase 1: bucket instrument IDs by the table that holds them
    std::vector<std::string> bond_ids, credit_ids, commodity_ids, scripted_ids, composite_ids,
        rate_ids, fxfwd_ids, fxopt_ids, fxbar_ids, fxdig_ids, fxasn_ids, fxacc_ids, fxvar_ids,
        eq_opt_ids, eq_fwd_ids, eq_swp_ids, eq_var_ids, eq_bar_ids, eq_asn_ids, eq_dig_ids,
        eq_acc_ids, eq_pos_ids, eq_cash_ids, eq_pvs_ids, fxaso_ids, fxpvs_ids, eq_bo_ids, fxbo_ids,
        eq_bvs_ids, eq_fva_ids, fxbvs_ids, fxfva_ids, eq_beo_ids, eq_sro_ids, fxbeo_ids, fxsro_ids,
        eq_wbo_ids, eq_gbo_ids, fxwbo_ids, fxwob_ids, ma_aci_ids, ma_ddo_ids, ma_eob_ids,
        ma_poi_ids;
    std::vector<std::string> all_ids;

    for (const auto& item : items) {
        const auto& t = item.anchor;
        // The trade-type catalogue decides which table holds each type;
        // a type it routes nowhere has no instrument to read.
        const auto table = instrument_table_for(t.trade_type);
        if (!table)
            continue;
        // The instrument is keyed by the trade it belongs to, so the
        // trade's own id is the key the product tables are read by.
        const auto id = boost::uuids::to_string(t.id);
        // A bond's reader reads its own children, so the bond is left out of
        // the shared reads that would carry them a second time.
        if (*table != instrument_table::bond_instrument)
            all_ids.push_back(id);
        switch (*table) {
            case instrument_table::bond_instrument:
                bond_ids.push_back(id);
                break;
            case instrument_table::commodity_instrument:
                commodity_ids.push_back(id);
                break;
            case instrument_table::composite_instrument:
                composite_ids.push_back(id);
                break;
            case instrument_table::credit_instrument:
                credit_ids.push_back(id);
                break;
            case instrument_table::equity_accumulator_instrument:
                eq_acc_ids.push_back(id);
                break;
            case instrument_table::equity_asian_option_instrument:
                eq_asn_ids.push_back(id);
                break;
            case instrument_table::equity_barrier_option_instrument:
                eq_bar_ids.push_back(id);
                break;
            case instrument_table::equity_digital_option_instrument:
                eq_dig_ids.push_back(id);
                break;
            case instrument_table::equity_forward_instrument:
                eq_fwd_ids.push_back(id);
                break;
            case instrument_table::equity_option_instrument:
                eq_opt_ids.push_back(id);
                break;
            case instrument_table::equity_position_instrument:
                eq_pos_ids.push_back(id);
                break;
            case instrument_table::equity_swap_instrument:
                eq_swp_ids.push_back(id);
                break;
            case instrument_table::equity_variance_swap_instrument:
                eq_var_ids.push_back(id);
                break;
            case instrument_table::fx_accumulator_instrument:
                fxacc_ids.push_back(id);
                break;
            case instrument_table::fx_asian_forward_instrument:
                fxasn_ids.push_back(id);
                break;
            case instrument_table::fx_barrier_option_instrument:
                fxbar_ids.push_back(id);
                break;
            case instrument_table::fx_digital_option_instrument:
                fxdig_ids.push_back(id);
                break;
            case instrument_table::fx_forward_instrument:
                fxfwd_ids.push_back(id);
                break;
            case instrument_table::fx_vanilla_option_instrument:
                fxopt_ids.push_back(id);
                break;
            case instrument_table::fx_variance_swap_instrument:
                fxvar_ids.push_back(id);
                break;
            case instrument_table::cash_position_instrument:
                eq_cash_ids.push_back(id);
                break;
            case instrument_table::equity_pairwise_variance_swap_instrument:
                eq_pvs_ids.push_back(id);
                break;
            case instrument_table::fx_asian_option_instrument:
                fxaso_ids.push_back(id);
                break;
            case instrument_table::fx_pairwise_variance_swap_instrument:
                fxpvs_ids.push_back(id);
                break;
            case instrument_table::equity_basket_option_instrument:
                eq_bo_ids.push_back(id);
                break;
            case instrument_table::fx_basket_option_instrument:
                fxbo_ids.push_back(id);
                break;
            case instrument_table::equity_basket_variance_swap_instrument:
                eq_bvs_ids.push_back(id);
                break;
            case instrument_table::equity_forward_volatility_agreement_instrument:
                eq_fva_ids.push_back(id);
                break;
            case instrument_table::fx_basket_variance_swap_instrument:
                fxbvs_ids.push_back(id);
                break;
            case instrument_table::fx_forward_volatility_agreement_instrument:
                fxfva_ids.push_back(id);
                break;
            case instrument_table::equity_best_entry_option_instrument:
                eq_beo_ids.push_back(id);
                break;
            case instrument_table::equity_strike_resettable_option_instrument:
                eq_sro_ids.push_back(id);
                break;
            case instrument_table::fx_best_entry_option_instrument:
                fxbeo_ids.push_back(id);
                break;
            case instrument_table::fx_strike_resettable_option_instrument:
                fxsro_ids.push_back(id);
                break;
            case instrument_table::equity_window_barrier_option_instrument:
                eq_wbo_ids.push_back(id);
                break;
            case instrument_table::equity_generic_barrier_option_instrument:
                eq_gbo_ids.push_back(id);
                break;
            case instrument_table::fx_window_barrier_option_instrument:
                fxwbo_ids.push_back(id);
                break;
            case instrument_table::fx_worst_of_basket_swap_instrument:
                fxwob_ids.push_back(id);
                break;
            case instrument_table::autocallable_instrument:
                ma_aci_ids.push_back(id);
                break;
            case instrument_table::double_digital_option_instrument:
                ma_ddo_ids.push_back(id);
                break;
            case instrument_table::european_option_barrier_instrument:
                ma_eob_ids.push_back(id);
                break;
            case instrument_table::performance_option_instrument:
                ma_poi_ids.push_back(id);
                break;
            case instrument_table::rate_instrument:
                rate_ids.push_back(id);
                break;
            case instrument_table::scripted_instrument:
                scripted_ids.push_back(id);
                break;
        }
    }

    // Moves every row of a read into the batch array that holds its type.
    auto take = []<typename Rows>(Rows& rows, auto& members) {
        members.insert(members.end(),
                       std::make_move_iterator(rows.begin()),
                       std::make_move_iterator(rows.end()));
    };

    // Phase 2: the children, one read per table over the whole page. A child
    // carries the trade id its instrument does, so the reads need no pairing.
    //
    // The shared children (legs, schedules, the option block, strikes and
    // range bounds) are keyed by the trade whatever its family, and every
    // family may write them, so they are read once over the whole page. A read
    // per family drops the rows of any family the read forgets.
    if (!all_ids.empty()) {
        repository::swap_leg_repository leg_repo;
        auto legs = leg_repo.read_by_instruments_batch(ctx, all_ids);
        take(legs, batch.swap_legs);
        repository::swap_leg_amount_repository amount_repo;
        auto amounts = amount_repo.read_by_instruments_batch(ctx, all_ids);
        take(amounts, batch.swap_leg_amounts);
        repository::swap_leg_rate_repository rate_repo;
        auto rates = rate_repo.read_by_instruments_batch(ctx, all_ids);
        take(rates, batch.swap_leg_rates);
        repository::swap_leg_amortization_repository amortization_repo;
        auto amortizations = amortization_repo.read_by_instruments_batch(ctx, all_ids);
        take(amortizations, batch.swap_leg_amortizations);
        repository::swap_leg_indexing_repository indexing_repo;
        auto indexings = indexing_repo.read_by_instruments_batch(ctx, all_ids);
        take(indexings, batch.swap_leg_indexings);

        auto schedules = repository::read_schedules_by_trade_ids(ctx, all_ids);
        take(schedules, batch.instrument_schedules);
        auto schedule_dates = repository::read_schedule_dates_by_trade_ids(ctx, all_ids);
        take(schedule_dates, batch.instrument_schedule_dates);
        auto options = repository::read_options_by_trade_ids(ctx, all_ids);
        take(options, batch.instrument_options);
        auto premiums = repository::read_option_premiums_by_trade_ids(ctx, all_ids);
        take(premiums, batch.instrument_option_premiums);
        auto fees = repository::read_option_exercise_fees_by_trade_ids(ctx, all_ids);
        take(fees, batch.instrument_option_exercise_fees);
        auto payment_dates = repository::read_option_payment_dates_by_trade_ids(ctx, all_ids);
        take(payment_dates, batch.instrument_option_payment_dates);
        auto exercise_prices = repository::read_option_exercise_prices_by_trade_ids(ctx, all_ids);
        take(exercise_prices, batch.instrument_option_exercise_prices);
        auto strikes = repository::read_strikes_by_trade_ids(ctx, all_ids);
        take(strikes, batch.instrument_strikes);

        repository::range_bound_repository bound_repo;
        auto bounds = bound_repo.read_by_instruments_batch(ctx, all_ids);
        take(bounds, batch.range_bounds);

        repository::instrument_barrier_repository barrier_repo;
        auto barriers = barrier_repo.read_by_instruments_batch(ctx, all_ids);
        take(barriers, batch.instrument_barriers);
        repository::instrument_barrier_level_repository barrier_level_repo;
        auto levels = barrier_level_repo.read_by_instruments_batch(ctx, all_ids);
        take(levels, batch.instrument_barrier_levels);
        repository::instrument_value_repository value_repo;
        auto values = value_repo.read_by_instruments_batch(ctx, all_ids);
        take(values, batch.instrument_values);
        repository::cbo_structure_repository cbo_structure_repo;
        auto cbo_structures = cbo_structure_repo.read_by_instruments_batch(ctx, all_ids);
        take(cbo_structures, batch.cbo_structures);
        repository::cbo_tranche_repository cbo_tranche_repo;
        auto cbo_tranches = cbo_tranche_repo.read_by_instruments_batch(ctx, all_ids);
        take(cbo_tranches, batch.cbo_tranches);
        repository::cbo_basket_member_repository cbo_basket_member_repo;
        auto cbo_basket_members = cbo_basket_member_repo.read_by_instruments_batch(ctx, all_ids);
        take(cbo_basket_members, batch.cbo_basket_members);

        repository::instrument_underlying_repository underlying_repo;
        auto underlyings = underlying_repo.read_by_instruments_batch(ctx, all_ids);
        take(underlyings, batch.instrument_underlyings);
    }

    // A composite trade's components are joined to it by a structure, and the
    // writer nests them back by its members. A bond can be a component too, so
    // the members are read for every trade on the page.
    {
        std::vector<std::string> page_ids;
        page_ids.reserve(items.size());
        for (const auto& item : items)
            page_ids.push_back(boost::uuids::to_string(item.anchor.id));
        auto members = repository::structure_member_repository().read_latest(ctx, page_ids);
        take(members, batch.structure_members);
    }
    if (!scripted_ids.empty()) {
        repository::scripted_parameter_repository parameter_repo;
        auto parameters = parameter_repo.read_by_instruments_batch(ctx, scripted_ids);
        take(parameters, batch.scripted_parameters);
        repository::scripted_parameter_value_repository value_repo;
        auto values = value_repo.read_by_instruments_batch(ctx, scripted_ids);
        take(values, batch.scripted_parameter_values);
    }
    if (!rate_ids.empty()) {
        repository::callable_swap_call_date_repository call_date_repo;
        auto dates = call_date_repo.read_by_instruments_batch(ctx, rate_ids);
        take(dates, batch.callable_swap_call_dates);
        repository::flexi_swap_lower_notional_repository lower_notional_repo;
        auto lower_notionals = lower_notional_repo.read_by_instruments_batch(ctx, rate_ids);
        take(lower_notionals, batch.flexi_swap_lower_notionals);
        repository::balance_guaranteed_swap_tranche_repository tranche_repo;
        auto tranches = tranche_repo.read_by_instruments_batch(ctx, rate_ids);
        take(tranches, batch.balance_guaranteed_swap_tranches);
        repository::balance_guaranteed_swap_tranche_notional_repository tranche_notional_repo;
        auto tranche_notionals = tranche_notional_repo.read_by_instruments_batch(ctx, rate_ids);
        take(tranche_notionals, batch.balance_guaranteed_swap_tranche_notionals);
    }
    if (!credit_ids.empty()) {
        repository::credit_basket_constituent_repository constituent_repo;
        auto constituents = constituent_repo.read_by_instruments_batch(ctx, credit_ids);
        take(constituents, batch.credit_basket_constituents);
    }
    if (!commodity_ids.empty()) {
        repository::commodity_basket_constituent_repository constituent_repo;
        auto constituents = constituent_repo.read_by_instruments_batch(ctx, commodity_ids);
        take(constituents, batch.commodity_basket_constituents);
    }
    if (!eq_pos_ids.empty()) {
        repository::equity_position_option_underlying_repository underlying_repo;
        auto underlyings = underlying_repo.read_by_instruments_batch(ctx, eq_pos_ids);
        take(underlyings, batch.equity_position_option_underlyings);
    }
    if (!eq_swp_ids.empty()) {
        repository::equity_basket_constituent_repository constituent_repo;
        auto constituents = constituent_repo.read_by_instruments_batch(ctx, eq_swp_ids);
        take(constituents, batch.equity_basket_constituents);
    }
    /*
     * A worst-of basket swap states a level per period, and ORE requires the
     * list, so a reader that leaves the periods behind writes a trade the
     * engine refuses. Both families that state one are read here.
     */
    {
        auto basket_ids = eq_swp_ids;
        basket_ids.insert(basket_ids.end(), commodity_ids.begin(), commodity_ids.end());
        if (!basket_ids.empty()) {
            repository::basket_swap_period_repository period_repo;
            auto periods = period_repo.read_by_instruments_batch(ctx, basket_ids);
            take(periods, batch.basket_swap_periods);
        }
    }

    // Phase 3: the instruments themselves.
    std::unordered_map<std::string, std::string> security_codes;
    if (!bond_ids.empty()) {
        service::bond_instrument_reader reader(ctx);
        for (auto& [id, data] : reader.read_instruments(bond_ids)) {
            // The package names a security by its issue's id, which is unique
            // in the tenant, and keeps the issue's own code as context.
            security_codes.emplace(id, data.issue.security_id);
            data.issue.security_id = boost::uuids::to_string(data.issue.issue_id);
            batch.bond_instruments.push_back(std::move(data));
        }
    }
    if (!credit_ids.empty()) {
        service::credit_instrument_service svc(ctx);
        auto rows = svc.get_credit_instruments(credit_ids);
        take(rows, batch.credit_instruments);
    }
    if (!credit_ids.empty()) {
        service::credit_default_swap_instrument_service svc(ctx);
        auto rows = svc.get_cds_instruments(credit_ids);
        take(rows, batch.credit_default_swap_instruments);
    }
    if (!credit_ids.empty()) {
        service::index_credit_default_swap_instrument_service svc(ctx);
        auto rows = svc.get_index_cds_instruments(credit_ids);
        take(rows, batch.index_credit_default_swap_instruments);
    }
    if (!credit_ids.empty()) {
        service::index_credit_default_swap_option_instrument_service svc(ctx);
        auto rows = svc.get_index_cds_option_instruments(credit_ids);
        take(rows, batch.index_credit_default_swap_option_instruments);
    }
    if (!credit_ids.empty()) {
        service::synthetic_cdo_instrument_service svc(ctx);
        auto rows = svc.get_synthetic_cdo_instruments(credit_ids);
        take(rows, batch.synthetic_cdo_instruments);
    }
    if (!credit_ids.empty()) {
        service::credit_linked_swap_instrument_service svc(ctx);
        auto rows = svc.get_credit_linked_swap_instruments(credit_ids);
        take(rows, batch.credit_linked_swap_instruments);
    }
    if (!credit_ids.empty()) {
        service::risk_participation_agreement_instrument_service svc(ctx);
        auto rows = svc.get_risk_participation_agreement_instruments(credit_ids);
        take(rows, batch.risk_participation_agreement_instruments);
    }
    if (!credit_ids.empty()) {
        service::cbo_instrument_service svc(ctx);
        auto rows = svc.get_cbo_instruments(credit_ids);
        take(rows, batch.cbo_instruments);
    }
    if (!commodity_ids.empty()) {
        service::commodity_instrument_service svc(ctx);
        auto rows = svc.get_commodity_instruments(commodity_ids);
        take(rows, batch.commodity_instruments);
    }
    if (!scripted_ids.empty()) {
        service::scripted_instrument_service svc(ctx);
        auto rows = svc.get_scripted_instruments(scripted_ids);
        take(rows, batch.scripted_instruments);
    }
    if (!composite_ids.empty()) {
        service::composite_instrument_service svc(ctx);
        auto rows = svc.get_composite_instruments(composite_ids);
        take(rows, batch.composite_instruments);
    }

    // The rates family: the header is the routed instrument and the eight
    // product tables are its facts, read for the same trade ids.
    if (!rate_ids.empty()) {
        service::rate_instrument_service svc(ctx);
        auto rows = svc.get_rate_instruments(rate_ids);
        take(rows, batch.rate_instruments);
    }
    if (!rate_ids.empty()) {
        service::fra_instrument_service svc(ctx);
        auto rows = svc.get_fra_instruments(rate_ids);
        take(rows, batch.fra_instruments);
    }
    if (!rate_ids.empty()) {
        service::vanilla_swap_instrument_service svc(ctx);
        auto rows = svc.get_vanilla_swap_instruments(rate_ids);
        take(rows, batch.vanilla_swap_instruments);
    }
    if (!rate_ids.empty()) {
        service::cap_floor_instrument_service svc(ctx);
        auto rows = svc.get_cap_floor_instruments(rate_ids);
        take(rows, batch.cap_floor_instruments);
    }
    if (!rate_ids.empty()) {
        service::rate_digital_option_instrument_service svc(ctx);
        auto rows = svc.get_rate_digital_option_instruments(rate_ids);
        take(rows, batch.rate_digital_option_instruments);
    }
    if (!rate_ids.empty()) {
        service::swaption_instrument_service svc(ctx);
        auto rows = svc.get_swaption_instruments(rate_ids);
        take(rows, batch.swaption_instruments);
    }
    if (!rate_ids.empty()) {
        service::balance_guaranteed_swap_instrument_service svc(ctx);
        auto rows = svc.get_balance_guaranteed_swap_instruments(rate_ids);
        take(rows, batch.balance_guaranteed_swap_instruments);
    }
    if (!rate_ids.empty()) {
        service::flexi_swap_instrument_service svc(ctx);
        auto rows = svc.get_flexi_swap_instruments(rate_ids);
        take(rows, batch.flexi_swap_instruments);
    }
    if (!rate_ids.empty()) {
        service::callable_swap_instrument_service svc(ctx);
        auto rows = svc.get_callable_swap_instruments(rate_ids);
        take(rows, batch.callable_swap_instruments);
    }
    if (!rate_ids.empty()) {
        service::knock_out_swap_instrument_service svc(ctx);
        auto rows = svc.get_knock_out_swap_instruments(rate_ids);
        take(rows, batch.knock_out_swap_instruments);
    }
    if (!rate_ids.empty()) {
        service::inflation_swap_instrument_service svc(ctx);
        auto rows = svc.get_inflation_swap_instruments(rate_ids);
        take(rows, batch.inflation_swap_instruments);
    }

    // The FX family.
    if (!fxfwd_ids.empty()) {
        service::fx_forward_instrument_service svc(ctx);
        auto rows = svc.get_fx_forward_instruments(fxfwd_ids);
        take(rows, batch.fx_forward_instruments);
    }
    if (!fxopt_ids.empty()) {
        service::fx_vanilla_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_vanilla_option_instruments(fxopt_ids);
        take(rows, batch.fx_vanilla_option_instruments);
    }
    if (!fxbar_ids.empty()) {
        service::fx_barrier_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_barrier_option_instruments(fxbar_ids);
        take(rows, batch.fx_barrier_option_instruments);
    }
    if (!fxdig_ids.empty()) {
        service::fx_digital_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_digital_option_instruments(fxdig_ids);
        take(rows, batch.fx_digital_option_instruments);
    }
    if (!fxasn_ids.empty()) {
        service::fx_asian_forward_instrument_service svc(ctx);
        auto rows = svc.get_fx_asian_forward_instruments(fxasn_ids);
        take(rows, batch.fx_asian_forward_instruments);
    }
    if (!fxacc_ids.empty()) {
        service::fx_accumulator_instrument_service svc(ctx);
        auto rows = svc.get_fx_accumulator_instruments(fxacc_ids);
        take(rows, batch.fx_accumulator_instruments);
    }
    if (!fxvar_ids.empty()) {
        service::fx_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_fx_variance_swap_instruments(fxvar_ids);
        take(rows, batch.fx_variance_swap_instruments);
    }
    if (!eq_cash_ids.empty()) {
        service::cash_position_instrument_service svc(ctx);
        auto rows = svc.get_cash_position_instruments(eq_cash_ids);
        take(rows, batch.cash_position_instruments);
    }
    if (!eq_pvs_ids.empty()) {
        service::equity_pairwise_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_equity_pairwise_variance_swap_instruments(eq_pvs_ids);
        take(rows, batch.equity_pairwise_variance_swap_instruments);
    }
    if (!fxaso_ids.empty()) {
        service::fx_asian_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_asian_option_instruments(fxaso_ids);
        take(rows, batch.fx_asian_option_instruments);
    }
    if (!fxpvs_ids.empty()) {
        service::fx_pairwise_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_fx_pairwise_variance_swap_instruments(fxpvs_ids);
        take(rows, batch.fx_pairwise_variance_swap_instruments);
    }
    if (!eq_bo_ids.empty()) {
        service::equity_basket_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_basket_option_instruments(eq_bo_ids);
        take(rows, batch.equity_basket_option_instruments);
    }
    if (!fxbo_ids.empty()) {
        service::fx_basket_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_basket_option_instruments(fxbo_ids);
        take(rows, batch.fx_basket_option_instruments);
    }
    if (!eq_bvs_ids.empty()) {
        service::equity_basket_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_equity_basket_variance_swap_instruments(eq_bvs_ids);
        take(rows, batch.equity_basket_variance_swap_instruments);
    }
    if (!eq_fva_ids.empty()) {
        service::equity_forward_volatility_agreement_instrument_service svc(ctx);
        auto rows = svc.get_equity_forward_volatility_agreement_instruments(eq_fva_ids);
        take(rows, batch.equity_forward_volatility_agreement_instruments);
    }
    if (!fxbvs_ids.empty()) {
        service::fx_basket_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_fx_basket_variance_swap_instruments(fxbvs_ids);
        take(rows, batch.fx_basket_variance_swap_instruments);
    }
    if (!fxfva_ids.empty()) {
        service::fx_forward_volatility_agreement_instrument_service svc(ctx);
        auto rows = svc.get_fx_forward_volatility_agreement_instruments(fxfva_ids);
        take(rows, batch.fx_forward_volatility_agreement_instruments);
    }
    if (!eq_beo_ids.empty()) {
        service::equity_best_entry_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_best_entry_option_instruments(eq_beo_ids);
        take(rows, batch.equity_best_entry_option_instruments);
    }
    if (!eq_sro_ids.empty()) {
        service::equity_strike_resettable_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_strike_resettable_option_instruments(eq_sro_ids);
        take(rows, batch.equity_strike_resettable_option_instruments);
    }
    if (!fxbeo_ids.empty()) {
        service::fx_best_entry_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_best_entry_option_instruments(fxbeo_ids);
        take(rows, batch.fx_best_entry_option_instruments);
    }
    if (!fxsro_ids.empty()) {
        service::fx_strike_resettable_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_strike_resettable_option_instruments(fxsro_ids);
        take(rows, batch.fx_strike_resettable_option_instruments);
    }
    if (!eq_wbo_ids.empty()) {
        service::equity_window_barrier_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_window_barrier_option_instruments(eq_wbo_ids);
        take(rows, batch.equity_window_barrier_option_instruments);
    }
    if (!eq_gbo_ids.empty()) {
        service::equity_generic_barrier_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_generic_barrier_option_instruments(eq_gbo_ids);
        take(rows, batch.equity_generic_barrier_option_instruments);
    }
    if (!fxwbo_ids.empty()) {
        service::fx_window_barrier_option_instrument_service svc(ctx);
        auto rows = svc.get_fx_window_barrier_option_instruments(fxwbo_ids);
        take(rows, batch.fx_window_barrier_option_instruments);
    }
    if (!fxwob_ids.empty()) {
        service::fx_worst_of_basket_swap_instrument_service svc(ctx);
        auto rows = svc.get_fx_worst_of_basket_swap_instruments(fxwob_ids);
        take(rows, batch.fx_worst_of_basket_swap_instruments);
    }
    if (!ma_aci_ids.empty()) {
        service::autocallable_instrument_service svc(ctx);
        auto rows = svc.get_autocallable_instruments(ma_aci_ids);
        take(rows, batch.autocallable_instruments);
    }
    if (!ma_ddo_ids.empty()) {
        service::double_digital_option_instrument_service svc(ctx);
        auto rows = svc.get_double_digital_option_instruments(ma_ddo_ids);
        take(rows, batch.double_digital_option_instruments);
    }
    if (!ma_eob_ids.empty()) {
        service::european_option_barrier_instrument_service svc(ctx);
        auto rows = svc.get_european_option_barrier_instruments(ma_eob_ids);
        take(rows, batch.european_option_barrier_instruments);
    }
    if (!ma_poi_ids.empty()) {
        service::performance_option_instrument_service svc(ctx);
        auto rows = svc.get_performance_option_instruments(ma_poi_ids);
        take(rows, batch.performance_option_instruments);
    }

    // The equity family.
    if (!eq_opt_ids.empty()) {
        service::equity_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_option_instruments(eq_opt_ids);
        take(rows, batch.equity_option_instruments);
    }
    if (!eq_fwd_ids.empty()) {
        service::equity_forward_instrument_service svc(ctx);
        auto rows = svc.get_equity_forward_instruments(eq_fwd_ids);
        take(rows, batch.equity_forward_instruments);
    }
    if (!eq_swp_ids.empty()) {
        service::equity_swap_instrument_service svc(ctx);
        auto rows = svc.get_equity_swap_instruments(eq_swp_ids);
        take(rows, batch.equity_swap_instruments);
    }
    if (!eq_var_ids.empty()) {
        service::equity_variance_swap_instrument_service svc(ctx);
        auto rows = svc.get_equity_variance_swap_instruments(eq_var_ids);
        take(rows, batch.equity_variance_swap_instruments);
    }
    if (!eq_bar_ids.empty()) {
        service::equity_barrier_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_barrier_option_instruments(eq_bar_ids);
        take(rows, batch.equity_barrier_option_instruments);
    }
    if (!eq_asn_ids.empty()) {
        service::equity_asian_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_asian_option_instruments(eq_asn_ids);
        take(rows, batch.equity_asian_option_instruments);
    }
    if (!eq_dig_ids.empty()) {
        service::equity_digital_option_instrument_service svc(ctx);
        auto rows = svc.get_equity_digital_option_instruments(eq_dig_ids);
        take(rows, batch.equity_digital_option_instruments);
    }
    if (!eq_acc_ids.empty()) {
        service::equity_accumulator_instrument_service svc(ctx);
        auto rows = svc.get_equity_accumulator_instruments(eq_acc_ids);
        take(rows, batch.equity_accumulator_instruments);
    }
    if (!eq_pos_ids.empty()) {
        service::equity_position_instrument_service svc(ctx);
        auto rows = svc.get_equity_position_instruments(eq_pos_ids);
        take(rows, batch.equity_position_instruments);
    }

    // Phase 5: fill the trade-level envelope, which is keyed by the
    // trade rather than the instrument and so crosses product types.
    std::vector<std::string> trade_ids;
    trade_ids.reserve(items.size());
    for (const auto& item : items)
        trade_ids.push_back(boost::uuids::to_string(item.anchor.id));

    service::trade_envelope_reader envelope_reader(ctx);
    auto envelopes = envelope_reader.read_envelopes(trade_ids);
    for (auto& item : items) {
        const auto id = boost::uuids::to_string(item.anchor.id);
        if (auto it = envelopes.find(id); it != envelopes.end())
            item.envelope = std::move(it->second);
        if (auto it = security_codes.find(id); it != security_codes.end())
            add_context(item, "SecurityCode", it->second);
    }
}

}

trade_export_service::trade_export_service(const context& ctx)
    : ctx_(ctx) {}

std::vector<trade_export_item>
trade_export_service::export_node(const std::string& node_id,
                                  std::uint32_t offset,
                                  std::uint32_t limit,
                                  domain::instrument_batch& instruments) const {
    const auto trade_ids = ores::database::query_builder::execute_parameterized_string_query(
        ctx_,
        "SELECT b.trade_id::text FROM ores_trading_trade_bookings_tbl b "
        "WHERE b.tenant_id = $1::uuid "
        "AND b.valid_to = ores_utility_infinity_timestamp_fn() "
        "AND (NULLIF($2::text, '') IS NULL "
        "OR b.book_id IN (SELECT t.id FROM ores_trading_get_book_ids_for_node_fn($1::uuid, "
        "NULLIF($2::text, '')::uuid) AS t(id))) "
        "ORDER BY b.trade_id OFFSET $3::integer LIMIT $4::integer",
        {ctx_.tenant_id().to_string(), node_id, std::to_string(offset), std::to_string(limit)},
        lg(),
        "Reading the trades booked under a node.");
    return export_trades(trade_ids, instruments);
}

std::vector<trade_export_item>
trade_export_service::export_books(const std::vector<std::string>& book_ids,
                                   std::uint32_t offset,
                                   std::uint32_t limit,
                                   domain::instrument_batch& instruments,
                                   const std::vector<std::string>& trade_ids) const {
    if (book_ids.empty())
        return {};
    return export_trades(booking_trade_ids(book_ids, trade_ids, std::pair{offset, limit}),
                         instruments);
}

domain::instrument_batch
trade_export_service::instruments_of(const std::vector<std::string>& trade_ids) const {
    domain::instrument_batch instruments;
    export_trades(trade_ids, instruments);
    return instruments;
}

std::vector<messaging::book_trade_ids>
trade_export_service::book_trade_ids_of_books(const std::vector<std::string>& book_ids) const {
    if (book_ids.empty())
        return {};

    // One statement for the whole set, ordered by book, so a book's trades
    // arrive together and the fold below is one pass.
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT b.book_id::text, b.trade_id::text FROM ores_trading_trade_bookings_tbl b "
        "WHERE b.tenant_id = $1::uuid "
        "AND b.valid_to = ores_utility_infinity_timestamp_fn() "
        "AND b.book_id = ANY($2::uuid[]) "
        "ORDER BY b.book_id, b.trade_id",
        {ctx_.tenant_id().to_string(), to_uuid_array(book_ids)},
        lg(),
        "Reading the trades booked in a set of books.");

    std::vector<messaging::book_trade_ids> books;
    for (const auto& row : rows) {
        if (row.size() < 2 || !row[0] || !row[1])
            continue;
        if (books.empty() || books.back().book_id != *row[0])
            books.push_back(messaging::book_trade_ids{.book_id = *row[0]});
        books.back().trade_ids.push_back(*row[1]);
    }
    return books;
}

std::vector<std::string> trade_export_service::booking_trade_ids(
    const std::vector<std::string>& book_ids,
    const std::vector<std::string>& trade_ids,
    std::optional<std::pair<std::uint32_t, std::uint32_t>> page) const {
    // The caller either wants the books' trades or a set of them inside those books, so the
    // filter narrows the booking read rather than replacing it: a trade id outside the books
    // is not the caller's to export.
    const auto paging =
        page ? "ORDER BY b.trade_id OFFSET $3::integer LIMIT $4::integer" : "ORDER BY b.trade_id";
    // The filter's placeholder follows the ones the page takes, so an unpaged read that filters
    // binds its set to the third parameter and not to a fifth that no longer exists.
    const auto restrict =
        trade_ids.empty() ? std::string{} :
                            "AND b.trade_id = ANY($" + std::to_string(page ? 5 : 3) + "::uuid[]) ";

    std::vector<std::string> params{ctx_.tenant_id().to_string(), to_uuid_array(book_ids)};
    if (page) {
        params.push_back(std::to_string(page->first));
        params.push_back(std::to_string(page->second));
    }
    if (!trade_ids.empty())
        params.push_back(to_uuid_array(trade_ids));

    return ores::database::query_builder::execute_parameterized_string_query(
        ctx_,
        "SELECT b.trade_id::text FROM ores_trading_trade_bookings_tbl b "
        "WHERE b.tenant_id = $1::uuid "
        "AND b.valid_to = ores_utility_infinity_timestamp_fn() "
        "AND b.book_id = ANY($2::uuid[]) " +
            restrict + paging,
        params,
        lg(),
        "Reading the trades booked in a set of books.");
}

std::vector<trade_export_item>
trade_export_service::export_trades(const std::vector<std::string>& page_ids,
                                    domain::instrument_batch& instruments) const {
    if (page_ids.empty())
        return {};

    /*
     * A composite trade is written with its components inside it, and a total
     * return swap or a contract for difference with its underlyings, so a page
     * that holds such a parent reads the trades it states too, wherever they
     * are paged. One whose parent is on another page is written there, nested,
     * and the writer leaves it out of this one.
     */
    auto trade_ids = page_ids;
    for (auto& id : ores::database::query_builder::execute_parameterized_string_query(
             ctx_,
             "SELECT DISTINCT component.trade_id::text "
             "FROM ores_trading_structure_members_tbl composite "
             "JOIN ores_trading_structure_members_tbl component "
             "ON component.tenant_id = composite.tenant_id "
             "AND component.structure_id = composite.structure_id "
             "AND component.valid_to = ores_utility_infinity_timestamp_fn() "
             "WHERE composite.tenant_id = ores_iam_current_tenant_id_fn() "
             "AND composite.role IN ('composite', 'total_return_swap') "
             "AND composite.valid_to = ores_utility_infinity_timestamp_fn() "
             "AND composite.trade_id = ANY($1::uuid[]) "
             "AND component.role NOT IN ('composite', 'total_return_swap')",
             {to_uuid_array(page_ids)},
             lg(),
             "Reading the components of the page's composite trades."))
        if (std::ranges::find(trade_ids, id) == trade_ids.end())
            trade_ids.push_back(std::move(id));

    std::unordered_map<std::string, std::string> ore_ids;
    for (const auto& row : ores::database::query_builder::execute_parameterized_multi_column_query(
             ctx_,
             "SELECT trade_id::text, id_value FROM ores_trading_trade_identifiers_tbl "
             "WHERE tenant_id = ores_iam_current_tenant_id_fn() AND id_type = 'ORE' "
             "AND valid_to = ores_utility_infinity_timestamp_fn() "
             "AND trade_id = ANY($1::uuid[])",
             {to_uuid_array(trade_ids)},
             lg(),
             "Reading the ORE identifiers of the exported trades."))
        ore_ids.emplace(*row[0], row[1].value_or(""));

    auto anchors = repository::trade_repository().read_latest(ctx_, trade_ids);
    std::ranges::sort(anchors, {}, &domain::trade::id);

    std::vector<trade_export_item> items;
    items.reserve(anchors.size());
    for (auto& anchor : anchors) {
        const auto id = boost::uuids::to_string(anchor.id);
        items.push_back({.anchor = std::move(anchor), .ore_id = id});
    }
    populate_instruments_for_trades(ctx_, items, instruments);
    for (auto& item : items)
        if (const auto alias = ore_ids.find(item.ore_id); alias != ore_ids.end())
            add_context(item, "OreTradeId", alias->second);
    ORES_LOG_SEV(lg(), debug) << "Exported " << items.size() << " trades.";
    return items;
}
}
