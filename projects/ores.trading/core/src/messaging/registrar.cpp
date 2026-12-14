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
#include "ores.history.core/messaging/registrar.hpp"
#include "ores.history.core/service/dispatch_registry.hpp"
#include "ores.ore.client/service/cache/ore_parameter_cache.hpp"
#include "ores.ore.client/service/cache/ore_parameter_cache_registrar.hpp"
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include "ores.trading.api/messaging/blotter_protocol.hpp"
#include "ores.trading.api/messaging/publish_operation_protocol.hpp"
#include "ores.trading.api/messaging/schedule_generation_protocol.hpp"
#include "ores.trading.core/messaging/activity_category_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/activity_category_registrar.hpp"
#include "ores.trading.core/messaging/activity_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/activity_type_registrar.hpp"
#include "ores.trading.core/messaging/amortization_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/amortization_type_registrar.hpp"
#include "ores.trading.core/messaging/ascot_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/autocallable_instrument_registrar.hpp"
#include "ores.trading.core/messaging/average_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/average_type_registrar.hpp"
#include "ores.trading.core/messaging/balance_guaranteed_swap_tranche_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/balance_guaranteed_swap_tranche_notional_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/barrier_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/barrier_type_registrar.hpp"
#include "ores.trading.core/messaging/basket_swap_period_registrar.hpp"
#include "ores.trading.core/messaging/blotter_handler.hpp"
#include "ores.trading.core/messaging/bond_forward_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_future_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_call_date_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_conversion_target_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_amortization_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_amount_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_rate_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_schedule_date_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_issue_leg_schedule_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_leg_amortization_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_leg_amount_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_leg_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_leg_rate_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_option_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_repo_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/bond_trs_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/booking_nature_type_registrar.hpp"
#include "ores.trading.core/messaging/calendar_change_handler.hpp"
#include "ores.trading.core/messaging/callable_swap_call_date_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/cbo_basket_member_registrar.hpp"
#include "ores.trading.core/messaging/cbo_structure_registrar.hpp"
#include "ores.trading.core/messaging/cbo_tranche_registrar.hpp"
#include "ores.trading.core/messaging/commodity_basket_constituent_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/counterparty_scope_type_registrar.hpp"
#include "ores.trading.core/messaging/credit_basket_constituent_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/credit_default_swap_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/credit_linked_swap_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/double_digital_option_instrument_registrar.hpp"
#include "ores.trading.core/messaging/draft_reason_registrar.hpp"
#include "ores.trading.core/messaging/entry_channel_type_registrar.hpp"
#include "ores.trading.core/messaging/equity_basket_constituent_registrar.hpp"
#include "ores.trading.core/messaging/equity_cliquet_option_instrument_registrar.hpp"
#include "ores.trading.core/messaging/equity_instrument_registrar.hpp"
#include "ores.trading.core/messaging/equity_outperformance_option_instrument_registrar.hpp"
#include "ores.trading.core/messaging/equity_position_option_underlying_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/equity_tarf_instrument_registrar.hpp"
#include "ores.trading.core/messaging/european_option_barrier_instrument_registrar.hpp"
#include "ores.trading.core/messaging/exercise_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/exercise_type_registrar.hpp"
#include "ores.trading.core/messaging/flexi_swap_lower_notional_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/fpml_event_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/fpml_event_type_registrar.hpp"
#include "ores.trading.core/messaging/generated_schedule_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/index_credit_default_swap_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/index_credit_default_swap_option_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_barrier_level_registrar.hpp"
#include "ores.trading.core/messaging/instrument_barrier_registrar.hpp"
#include "ores.trading.core/messaging/instrument_option_exercise_fee_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_option_exercise_price_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_option_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_option_payment_date_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_option_premium_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_schedule_date_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_schedule_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_strike_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/instrument_value_registrar.hpp"
#include "ores.trading.core/messaging/lifecycle_event_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/lifecycle_event_registrar.hpp"
#include "ores.trading.core/messaging/long_short_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/long_short_type_registrar.hpp"
#include "ores.trading.core/messaging/moment_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/moment_type_registrar.hpp"
#include "ores.trading.core/messaging/option_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/option_type_registrar.hpp"
#include "ores.trading.core/messaging/origin_type_registrar.hpp"
#include "ores.trading.core/messaging/party_role_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/party_role_type_registrar.hpp"
#include "ores.trading.core/messaging/payoff_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/payoff_type_registrar.hpp"
#include "ores.trading.core/messaging/performance_option_instrument_registrar.hpp"
#include "ores.trading.core/messaging/price_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/price_type_registrar.hpp"
#include "ores.trading.core/messaging/product_schema_handler.hpp"
#include "ores.trading.core/messaging/product_type_asset_class_registrar.hpp"
#include "ores.trading.core/messaging/product_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/publish_from_dq_handler.hpp"
#include "ores.trading.core/messaging/range_bound_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/registrar.hpp"
#include "ores.trading.core/messaging/registrar_detail.hpp"
#include "ores.trading.core/messaging/return_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/return_type_registrar.hpp"
#include "ores.trading.core/messaging/risk_participation_agreement_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/schedule_generation_handler.hpp"
#include "ores.trading.core/messaging/script_calibration_registrar.hpp"
#include "ores.trading.core/messaging/script_calibration_strike_registrar.hpp"
#include "ores.trading.core/messaging/script_coarsening_registrar.hpp"
#include "ores.trading.core/messaging/script_input_code_registrar.hpp"
#include "ores.trading.core/messaging/script_input_registrar.hpp"
#include "ores.trading.core/messaging/script_registrar.hpp"
#include "ores.trading.core/messaging/script_result_registrar.hpp"
#include "ores.trading.core/messaging/script_twin_input_registrar.hpp"
#include "ores.trading.core/messaging/script_variant_registrar.hpp"
#include "ores.trading.core/messaging/scripted_parameter_registrar.hpp"
#include "ores.trading.core/messaging/scripted_parameter_value_registrar.hpp"
#include "ores.trading.core/messaging/settlement_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/settlement_type_registrar.hpp"
#include "ores.trading.core/messaging/structure_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_identifier_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_identifier_registrar.hpp"
#include "ores.trading.core/messaging/structure_kind_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_kind_registrar.hpp"
#include "ores.trading.core/messaging/structure_member_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_member_registrar.hpp"
#include "ores.trading.core/messaging/structure_registrar.hpp"
#include "ores.trading.core/messaging/structure_template_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_template_registrar.hpp"
#include "ores.trading.core/messaging/structure_template_role_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/structure_template_role_registrar.hpp"
#include "ores.trading.core/messaging/swap_leg_amortization_registrar.hpp"
#include "ores.trading.core/messaging/swap_leg_amount_registrar.hpp"
#include "ores.trading.core/messaging/swap_leg_indexing_registrar.hpp"
#include "ores.trading.core/messaging/swap_leg_rate_registrar.hpp"
#include "ores.trading.core/messaging/synthetic_cdo_instrument_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_activity_registrar.hpp"
#include "ores.trading.core/messaging/trade_additional_field_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_additional_field_registrar.hpp"
#include "ores.trading.core/messaging/trade_authorisation_request_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_authorisation_request_registrar.hpp"
#include "ores.trading.core/messaging/trade_booking_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_booking_registrar.hpp"
#include "ores.trading.core/messaging/trade_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_id_type_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_id_type_registrar.hpp"
#include "ores.trading.core/messaging/trade_identifier_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_identifier_registrar.hpp"
#include "ores.trading.core/messaging/trade_link_registrar.hpp"
#include "ores.trading.core/messaging/trade_link_type_registrar.hpp"
#include "ores.trading.core/messaging/trade_operations_handler.hpp"
#include "ores.trading.core/messaging/trade_party_role_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_party_role_registrar.hpp"
#include "ores.trading.core/messaging/trade_portfolio_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_portfolio_registrar.hpp"
#include "ores.trading.core/messaging/trade_product_registrar.hpp"
#include "ores.trading.core/messaging/trade_registrar.hpp"
#include "ores.trading.core/messaging/trade_state_history_provider_registrar.hpp"
#include "ores.trading.core/messaging/trade_state_registrar.hpp"
#include "ores.trading.core/messaging/trade_summary_registrar.hpp"
#include "ores.trading.core/service/bus_book_rules.hpp"
#include "ores.trading.core/service/bus_business_days.hpp"
#include "ores.trading.core/service/bus_index_conventions.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <atomic>
#include <memory>
#include <stdexcept>

namespace ores::trading::messaging {

namespace {

constexpr std::string_view queue_group = "ores.trading.service";

// The dispatch registry is process-static: the history handler's
// subscription outlives this function, so the registry it references
// must outlive the subscription too.
ores::history::service::dispatch_registry& history_registry() {
    static ores::history::service::dispatch_registry instance;
    return instance;
}

}

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier,
                             std::string http_base_url,
                             ores::nats::service::nats_client& svc_nats) {

    auto subs = detail::register_trade_handlers(nats, ctx, verifier);
    // Capacity for the ~250 subscriptions the masters below return.
    subs.reserve(256);

    const auto append = [&subs](auto vec) {
        subs.insert(
            subs.end(), std::make_move_iterator(vec.begin()), std::make_move_iterator(vec.end()));
    };

    append(detail::register_rates_handlers(nats, ctx, verifier));
    append(detail::register_fx_handlers(nats, ctx, verifier));
    append(detail::register_bond_handlers(nats, ctx, verifier));
    append(detail::register_credit_handlers(nats, ctx, verifier));
    append(detail::register_equity_handlers(nats, ctx, verifier));
    append(detail::register_commodity_handlers(nats, ctx, verifier));
    append(detail::register_composite_handlers(nats, ctx, verifier));
    append(detail::register_scripted_handlers(nats, ctx, verifier));
    append(register_activity_category_handlers(nats, ctx, verifier));
    append(register_activity_type_handlers(nats, ctx, verifier));
    append(register_amortization_type_handlers(nats, ctx, verifier));
    append(register_average_type_handlers(nats, ctx, verifier));
    append(register_barrier_type_handlers(nats, ctx, verifier));
    append(register_booking_nature_type_handlers(nats, ctx, verifier));
    append(register_counterparty_scope_type_handlers(nats, ctx, verifier));
    append(register_draft_reason_handlers(nats, ctx, verifier));
    append(register_entry_channel_type_handlers(nats, ctx, verifier));
    append(register_exercise_type_handlers(nats, ctx, verifier));
    append(register_fpml_event_type_handlers(nats, ctx, verifier));
    append(register_lifecycle_event_handlers(nats, ctx, verifier));
    append(register_long_short_type_handlers(nats, ctx, verifier));
    append(register_moment_type_handlers(nats, ctx, verifier));
    append(register_option_type_handlers(nats, ctx, verifier));
    append(register_script_handlers(nats, ctx, verifier));
    append(register_script_variant_handlers(nats, ctx, verifier));
    append(register_script_result_handlers(nats, ctx, verifier));
    append(register_script_calibration_handlers(nats, ctx, verifier));
    append(register_script_calibration_strike_handlers(nats, ctx, verifier));
    append(register_script_coarsening_handlers(nats, ctx, verifier));
    append(register_script_input_handlers(nats, ctx, verifier));
    append(register_script_input_code_handlers(nats, ctx, verifier));
    append(register_script_twin_input_handlers(nats, ctx, verifier));
    append(register_party_role_type_handlers(nats, ctx, verifier));
    append(register_payoff_type_handlers(nats, ctx, verifier));
    append(register_price_type_handlers(nats, ctx, verifier));
    append(register_return_type_handlers(nats, ctx, verifier));
    append(register_settlement_type_handlers(nats, ctx, verifier));
    append(register_trade_additional_field_handlers(nats, ctx, verifier));
    append(register_trade_portfolio_handlers(nats, ctx, verifier));
    append(register_trade_handlers(nats, ctx, verifier));
    append(register_trade_activity_handlers(nats, ctx, verifier));
    {
        // Schedule generation (hand-written handler, not codegen). The engine
        // asks refdata for the business days and the index conventions over
        // the bus this process already holds, as the caller. The ports have
        // static lifetime because the handler keeps a reference to each.
        static const service::bus_business_days calendars(nats);
        static const service::bus_index_conventions indexes(nats);
        auto sgh =
            std::make_shared<schedule_generation_handler>(nats, calendars, indexes, ctx, verifier);
        subs.push_back(nats.queue_subscribe(
            generate_schedules_request::nats_subject, queue_group, [sgh](ores::nats::message msg) {
                sgh->generate_schedules(std::move(msg));
            }));
    }
    // Refdata announces the calendar days it changed, and the generated
    // schedules that read them are marked stale here, by the service that
    // owns them. One member of the queue group takes each notice.
    subs.push_back(nats.queue_subscribe(
        ores::refdata::messaging::calendar_days_changed_event::nats_subject,
        queue_group,
        [ctx](ores::nats::message msg) { mark_stale_on_calendar_change(ctx, std::move(msg)); }));
    {
        // Trade operations (hand-written handler, not codegen).
        // The booking rules ask refdata for the book and the product types it
        // allows over the bus this process already holds, as the caller, so the
        // service itself stays a database service. The port has static lifetime
        // because the handler keeps a reference to it.
        static const service::bus_book_rules books(nats);
        auto toh =
            std::make_shared<trade_operations_handler>(nats, books, ctx, verifier, http_base_url);
        subs.push_back(nats.queue_subscribe(
            book_trade_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->book_trade(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            book_scripted_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->book_scripted(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            book_product_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->book_product(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            execute_trade_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->execute_trade(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            complete_structure_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->complete_structure(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            put_bond_issue_composite_request::nats_subject,
            queue_group,
            [toh](ores::nats::message msg) { toh->put_bond_issue_composite(std::move(msg)); }));
        subs.push_back(nats.queue_subscribe(
            export_portfolio_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->export_portfolio(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            export_trades_to_storage_request::nats_subject,
            queue_group,
            [toh](ores::nats::message msg) { toh->export_trades_to_storage(std::move(msg)); }));
        subs.push_back(nats.queue_subscribe(
            get_trade_instruments_request::nats_subject,
            queue_group,
            [toh](ores::nats::message msg) { toh->get_trade_instruments(std::move(msg)); }));
        subs.push_back(nats.queue_subscribe(
            list_book_trade_ids_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->list_book_trade_ids(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(resolve_market_data_requirements_request::nats_subject,
                                            queue_group,
                                            [toh](ores::nats::message msg) {
                                                toh->resolve_market_data_requirements(
                                                    std::move(msg));
                                            }));
        subs.push_back(nats.queue_subscribe(
            export_script_library_request::nats_subject,
            queue_group,
            [toh](ores::nats::message msg) { toh->export_script_library(std::move(msg)); }));
        subs.push_back(nats.queue_subscribe(
            publish_script_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->publish_script(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            validate_script_request::nats_subject, queue_group, [toh](ores::nats::message msg) {
                toh->validate_script(std::move(msg));
            }));
    }
    {
        // A product's description (hand-written handler, not codegen). The
        // instrument fields are ores.ore's, so the service mirrors them in a
        // cache fed by their events, read with the service's own token, rather
        // than reading ores.ore's table. The cache is loaded on first use, so
        // the service starts whether or not the ore service is up.
        auto ore_parameters =
            std::make_shared<ores::ore::service::cache::ore_parameter_cache>(nats);
        ore_parameters->set_token_provider(
            [&svc_nats](const std::string&, bool) { return svc_nats.bearer_token(); });
        for (auto& sub : ores::ore::service::cache::warm_and_subscribe_ore_parameter_cache(
                 nats, ore_parameters, {}))
            subs.push_back(std::move(sub));
        auto loaded = std::make_shared<std::atomic<bool>>(false);
        auto psh = std::make_shared<product_schema_handler>(
            nats, ctx, verifier, [ore_parameters, loaded]() {
                const auto system = utility::uuid::tenant_id::system().to_string();
                if (!*loaded) {
                    if (const auto error = ore_parameters->load(system); !error.empty())
                        throw std::runtime_error(
                            "The instrument fields could not be read from the ore service "
                            "into the trading service's cache: " +
                            error);
                    *loaded = true;
                }
                return ore_parameters->instrument_fields(system);
            });
        subs.push_back(nats.queue_subscribe(
            describe_product_request::nats_subject, queue_group, [psh](ores::nats::message msg) {
                psh->describe_product(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            list_products_request::nats_subject, queue_group, [psh](ores::nats::message msg) {
                psh->list_products(std::move(msg));
            }));
    }
    {
        // The blotter (hand-written handler, not codegen): one page of rows and
        // one rail of counts, so the screen never reads the whole book to draw
        // either.
        auto bh = std::make_shared<blotter_handler>(nats, ctx, verifier);
        subs.push_back(nats.queue_subscribe(
            get_blotter_rail_request::nats_subject, queue_group, [bh](ores::nats::message msg) {
                bh->get_blotter_rail(std::move(msg));
            }));
        subs.push_back(nats.queue_subscribe(
            get_blotter_page_request::nats_subject, queue_group, [bh](ores::nats::message msg) {
                bh->get_blotter_page(std::move(msg));
            }));
    }
    {
        // The publish-from-DQ workflow step (hand-written handler, not codegen).
        // The handler derives the SQL function from the delivered subject, so a
        // new staged document needs a subject here and a row in
        // ores_dq_artefact_types_tbl, and nothing else.
        auto pdq = std::make_shared<publish_from_dq_handler>(nats, ctx);
        ores::service::messaging::step_routes routes;
        routes.on(publish_script_library_from_dq_request::nats_subject,
                  [pdq](ores::nats::delivery delivery) { pdq->handle(std::move(delivery)); });
        subs.push_back(ores::service::messaging::serve_step_commands(nats, queue_group, routes));
    }
    append(register_trade_authorisation_request_handlers(nats, ctx, verifier));
    append(register_trade_booking_handlers(nats, ctx, verifier));
    append(register_trade_id_type_handlers(nats, ctx, verifier));
    append(register_product_type_asset_class_handlers(nats, ctx, verifier));
    append(register_equity_basket_constituent_handlers(nats, ctx, verifier));
    append(register_equity_cliquet_option_instrument_handlers(nats, ctx, verifier));
    append(register_equity_instrument_handlers(nats, ctx, verifier));
    append(register_equity_outperformance_option_instrument_handlers(nats, ctx, verifier));
    append(register_basket_swap_period_handlers(nats, ctx, verifier));
    append(register_equity_tarf_instrument_handlers(nats, ctx, verifier));
    append(register_instrument_barrier_handlers(nats, ctx, verifier));
    append(register_instrument_barrier_level_handlers(nats, ctx, verifier));
    append(register_instrument_value_handlers(nats, ctx, verifier));
    append(register_cbo_structure_handlers(nats, ctx, verifier));
    append(register_cbo_tranche_handlers(nats, ctx, verifier));
    append(register_cbo_basket_member_handlers(nats, ctx, verifier));
    append(register_autocallable_instrument_handlers(nats, ctx, verifier));
    append(register_double_digital_option_instrument_handlers(nats, ctx, verifier));
    append(register_european_option_barrier_instrument_handlers(nats, ctx, verifier));
    append(register_performance_option_instrument_handlers(nats, ctx, verifier));
    append(register_origin_type_handlers(nats, ctx, verifier));
    append(register_scripted_parameter_handlers(nats, ctx, verifier));
    append(register_scripted_parameter_value_handlers(nats, ctx, verifier));
    append(register_swap_leg_amortization_handlers(nats, ctx, verifier));
    append(register_swap_leg_amount_handlers(nats, ctx, verifier));
    append(register_swap_leg_indexing_handlers(nats, ctx, verifier));
    append(register_swap_leg_rate_handlers(nats, ctx, verifier));
    append(register_structure_handlers(nats, ctx, verifier));
    append(register_structure_kind_handlers(nats, ctx, verifier));
    append(register_structure_member_handlers(nats, ctx, verifier));
    append(register_structure_template_handlers(nats, ctx, verifier));
    append(register_structure_template_role_handlers(nats, ctx, verifier));
    append(register_structure_identifier_handlers(nats, ctx, verifier));
    append(register_trade_identifier_handlers(nats, ctx, verifier));
    append(register_trade_product_handlers(nats, ctx, verifier));
    append(register_trade_link_handlers(nats, ctx, verifier));
    append(register_trade_link_type_handlers(nats, ctx, verifier));
    append(register_trade_party_role_handlers(nats, ctx, verifier));
    append(register_trade_state_handlers(nats, ctx, verifier));
    append(register_trade_summary_handlers(nats, ctx, verifier));

    auto& hist_registry = history_registry();
    register_activity_category_history_provider(hist_registry);
    register_activity_type_history_provider(hist_registry);
    register_amortization_type_history_provider(hist_registry);
    register_ascot_history_provider(hist_registry);
    register_average_type_history_provider(hist_registry);
    register_balance_guaranteed_swap_tranche_history_provider(hist_registry);
    register_balance_guaranteed_swap_tranche_notional_history_provider(hist_registry);
    register_barrier_type_history_provider(hist_registry);
    register_bond_forward_history_provider(hist_registry);
    register_bond_future_history_provider(hist_registry);
    register_bond_issue_call_date_history_provider(hist_registry);
    register_bond_issue_conversion_target_history_provider(hist_registry);
    register_bond_issue_history_provider(hist_registry);
    register_bond_issue_leg_amortization_history_provider(hist_registry);
    register_bond_issue_leg_amount_history_provider(hist_registry);
    register_bond_issue_leg_history_provider(hist_registry);
    register_bond_issue_leg_rate_history_provider(hist_registry);
    register_bond_issue_leg_schedule_date_history_provider(hist_registry);
    register_bond_issue_leg_schedule_history_provider(hist_registry);
    register_bond_leg_amortization_history_provider(hist_registry);
    register_bond_leg_amount_history_provider(hist_registry);
    register_bond_leg_history_provider(hist_registry);
    register_bond_leg_rate_history_provider(hist_registry);
    register_bond_option_history_provider(hist_registry);
    register_bond_repo_history_provider(hist_registry);
    register_bond_trs_history_provider(hist_registry);
    register_callable_swap_call_date_history_provider(hist_registry);
    register_commodity_basket_constituent_history_provider(hist_registry);
    register_credit_basket_constituent_history_provider(hist_registry);
    register_credit_default_swap_instrument_history_provider(hist_registry);
    register_index_credit_default_swap_instrument_history_provider(hist_registry);
    register_index_credit_default_swap_option_instrument_history_provider(hist_registry);
    register_synthetic_cdo_instrument_history_provider(hist_registry);
    register_credit_linked_swap_instrument_history_provider(hist_registry);
    register_risk_participation_agreement_instrument_history_provider(hist_registry);
    register_equity_position_option_underlying_history_provider(hist_registry);
    register_exercise_type_history_provider(hist_registry);
    register_flexi_swap_lower_notional_history_provider(hist_registry);
    register_fpml_event_type_history_provider(hist_registry);
    register_instrument_option_exercise_fee_history_provider(hist_registry);
    register_instrument_option_exercise_price_history_provider(hist_registry);
    register_instrument_option_history_provider(hist_registry);
    register_instrument_option_payment_date_history_provider(hist_registry);
    register_instrument_option_premium_history_provider(hist_registry);
    register_generated_schedule_history_provider(hist_registry);
    register_instrument_schedule_date_history_provider(hist_registry);
    register_instrument_schedule_history_provider(hist_registry);
    register_instrument_strike_history_provider(hist_registry);
    register_range_bound_history_provider(hist_registry);
    register_lifecycle_event_history_provider(hist_registry);
    register_long_short_type_history_provider(hist_registry);
    register_moment_type_history_provider(hist_registry);
    register_option_type_history_provider(hist_registry);
    register_party_role_type_history_provider(hist_registry);
    register_payoff_type_history_provider(hist_registry);
    register_price_type_history_provider(hist_registry);
    register_return_type_history_provider(hist_registry);
    register_settlement_type_history_provider(hist_registry);
    register_trade_additional_field_history_provider(hist_registry);
    register_trade_history_provider(hist_registry);
    register_trade_portfolio_history_provider(hist_registry);
    register_trade_booking_history_provider(hist_registry);
    register_trade_id_type_history_provider(hist_registry);
    register_structure_history_provider(hist_registry);
    register_structure_kind_history_provider(hist_registry);
    register_structure_member_history_provider(hist_registry);
    register_structure_template_history_provider(hist_registry);
    register_structure_template_role_history_provider(hist_registry);
    register_structure_identifier_history_provider(hist_registry);
    register_trade_identifier_history_provider(hist_registry);
    register_trade_party_role_history_provider(hist_registry);
    register_trade_state_history_provider(hist_registry);
    register_trade_authorisation_request_history_provider(hist_registry);
    register_product_type_history_provider(hist_registry);
    subs.push_back(ores::history::messaging::register_history_handlers(
        nats, hist_registry, "trading", queue_group, ctx, verifier));

    return subs;
}

}
