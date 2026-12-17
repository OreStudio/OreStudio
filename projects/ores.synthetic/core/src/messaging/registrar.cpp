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
#include "ores.synthetic.core/messaging/registrar.hpp"
#include "ores.history.core/messaging/registrar.hpp"
#include "ores.history.core/service/dispatch_registry.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include "ores.synthetic.api/domain/step_subjects.hpp"
#include "ores.synthetic.api/messaging/fx_spot_generation_config_protocol.hpp"
#include "ores.synthetic.api/messaging/gmm_component_protocol.hpp"
#include "ores.synthetic.api/messaging/market_data_generation_config_protocol.hpp"
#include "ores.synthetic.core/messaging/calibration_fallback_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/calibration_fallback_registrar.hpp"
#include "ores.synthetic.core/messaging/calibration_policy_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/calibration_policy_registrar.hpp"
#include "ores.synthetic.core/messaging/calibration_provider_order_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/calibration_provider_order_registrar.hpp"
#include "ores.synthetic.core/messaging/cap_floor_vol_surface_feed_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/cap_floor_vol_surface_feed_registrar.hpp"
#include "ores.synthetic.core/messaging/cap_floor_vol_view_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/cap_floor_vol_view_registrar.hpp"
#include "ores.synthetic.core/messaging/folder_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/folder_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_spot_fixing_item_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_spot_fixing_item_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_spot_generation_config_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_spot_generation_config_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_surface_feed_expiry_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_surface_feed_expiry_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_surface_feed_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_surface_feed_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_view_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/fx_vol_view_registrar.hpp"
#include "ores.synthetic.core/messaging/gmm_component_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/gmm_component_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_generation_config_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_generation_config_process_parameter_value_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_generation_config_process_parameter_value_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_generation_config_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_index_family_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_index_family_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_template_entry_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/ir_curve_template_entry_registrar.hpp"
#include "ores.synthetic.core/messaging/market_data_generation_config_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/market_data_generation_config_registrar.hpp"
#include "ores.synthetic.core/messaging/market_data_provider_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/market_data_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/publish_from_dq_handler.hpp"
#include "ores.synthetic.core/messaging/stopped_feed_node_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/stopped_feed_node_registrar.hpp"
#include "ores.synthetic.core/messaging/swaption_vol_surface_feed_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/swaption_vol_surface_feed_registrar.hpp"
#include "ores.synthetic.core/messaging/swaption_vol_view_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/swaption_vol_view_registrar.hpp"
#include "ores.synthetic.core/messaging/trade_generation_book_registrar.hpp"
#include "ores.synthetic.core/messaging/trade_generation_config_registrar.hpp"
#include "ores.synthetic.core/messaging/trade_generation_counterparty_registrar.hpp"
#include "ores.synthetic.core/messaging/trade_generation_trade_type_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_input_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_input_point_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_input_point_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_input_registrar.hpp"
#include "ores.synthetic.core/messaging/variance_calibration_registrar.hpp"
#include "ores.synthetic.core/messaging/vol_contributor_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/vol_contributor_registrar.hpp"
#include "ores.synthetic.core/messaging/yield_curve_process_parameter_definition_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/yield_curve_process_parameter_definition_registrar.hpp"
#include "ores.synthetic.core/messaging/yield_curve_process_type_history_provider_registrar.hpp"
#include "ores.synthetic.core/messaging/yield_curve_process_type_registrar.hpp"
#include <array>
#include <memory>
#include <optional>

namespace ores::synthetic::messaging {

namespace {

// Function-local static: must outlive the history.v1.get subscription
// (see ores::history::messaging::register_history_handlers's doc), and
// register_handlers is only ever called once per service process.
ores::history::service::dispatch_registry& history_registry() {
    static ores::history::service::dispatch_registry instance;
    return instance;
}

} // namespace

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier) {
    std::vector<ores::nats::service::subscription> subs;

    // ----------------------------------------------------------------
    // Market data generation config, FX spot generation config and GMM
    // component (generated sub-registrars: the full subject set per
    // entity, including history).
    // ----------------------------------------------------------------
    {
        auto s = register_market_data_generation_config_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_fx_spot_generation_config_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_gmm_component_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_fx_spot_fixing_item_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_calibration_policy_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_calibration_provider_order_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_calibration_fallback_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_variance_calibration_input_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_variance_calibration_input_point_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_vol_contributor_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_stopped_feed_node_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_fx_vol_surface_feed_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_fx_vol_surface_feed_expiry_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_fx_vol_view_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_cap_floor_vol_surface_feed_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_cap_floor_vol_view_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_swaption_vol_surface_feed_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_swaption_vol_view_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_variance_calibration_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }

    // ----------------------------------------------------------------
    // Yield curve process type + parameter definitions + IR curve
    // generation config + template entries (generated sub-registrars,
    // unlike the hand-wired entities above).
    // ----------------------------------------------------------------
    {
        auto s = register_market_data_provider_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_yield_curve_process_type_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_ir_curve_index_family_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_yield_curve_process_parameter_definition_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_ir_curve_generation_config_process_parameter_value_handlers(
            nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_ir_curve_generation_config_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_ir_curve_template_entry_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_folder_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }

    // ----------------------------------------------------------------
    // Trade generation configs and their two scope lists. The generator
    // reads them through these subjects, so a service that omits them
    // serves the configuration to nobody.
    // ----------------------------------------------------------------
    {
        auto s = register_trade_generation_config_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_trade_generation_book_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_trade_generation_counterparty_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }
    {
        auto s = register_trade_generation_trade_type_handlers(nats, ctx, verifier);
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    }

    // ----------------------------------------------------------------
    // Publish-from-DQ workflow step handler
    // ----------------------------------------------------------------
    {
        // The engine dispatches each step as a JetStream message on the stream
        // the service ensures at start, so the subscription is durable on it
        // and acknowledges only once the dataset has been published. A step
        // dispatched while this service was restarting waits on the server
        // instead of being discarded, and a step whose publish failed is
        // redelivered rather than lost. The publish itself is an idempotent
        // upsert, so a repeat changes nothing.
        auto pdq = std::make_shared<publish_from_dq_handler>(nats, ctx);
        static constexpr std::array publish_subjects{
            ores::synthetic::domain::publish_feeds_from_dq_step_subject,
            ores::synthetic::domain::publish_market_data_providers_from_dq_step_subject};
        ores::service::messaging::step_routes routes;
        for (const auto subject : publish_subjects)
            routes.on(subject,
                      [pdq](ores::nats::delivery delivery) { pdq->handle(std::move(delivery)); });
        subs.push_back(
            ores::service::messaging::serve_step_commands(nats, "ores.synthetic.service", routes));
    }

    // ----------------------------------------------------------------
    // Generic history.v1.get subject. The registrar resolves each
    // request into a scoped context exactly like every other subject,
    // so a provider sees the same tenant/party/roles
    // visibility any other handler in this file would.
    // ----------------------------------------------------------------
    {
        constexpr auto queue_group = "ores.synthetic.service";
        auto& hist_registry = history_registry();
        // Per-entity history providers (generated by the
        // history-provider-registrar facet).
        register_calibration_fallback_history_provider(hist_registry);
        register_calibration_policy_history_provider(hist_registry);
        register_calibration_provider_order_history_provider(hist_registry);
        register_folder_history_provider(hist_registry);
        register_fx_spot_generation_config_history_provider(hist_registry);
        register_gmm_component_history_provider(hist_registry);
        register_fx_spot_fixing_item_history_provider(hist_registry);
        register_ir_curve_generation_config_history_provider(hist_registry);
        register_ir_curve_generation_config_process_parameter_value_history_provider(hist_registry);
        register_ir_curve_template_entry_history_provider(hist_registry);
        register_market_data_generation_config_history_provider(hist_registry);
        register_market_data_provider_history_provider(hist_registry);
        register_variance_calibration_history_provider(hist_registry);
        register_variance_calibration_input_history_provider(hist_registry);
        register_variance_calibration_input_point_history_provider(hist_registry);
        register_vol_contributor_history_provider(hist_registry);
        register_fx_vol_surface_feed_history_provider(hist_registry);
        register_fx_vol_surface_feed_expiry_history_provider(hist_registry);
        register_fx_vol_view_history_provider(hist_registry);
        register_cap_floor_vol_surface_feed_history_provider(hist_registry);
        register_cap_floor_vol_view_history_provider(hist_registry);
        register_swaption_vol_surface_feed_history_provider(hist_registry);
        register_swaption_vol_view_history_provider(hist_registry);
        register_stopped_feed_node_history_provider(hist_registry);
        register_yield_curve_process_parameter_definition_history_provider(hist_registry);
        register_yield_curve_process_type_history_provider(hist_registry);
        register_ir_curve_index_family_history_provider(hist_registry);
        subs.push_back(ores::history::messaging::register_history_handlers(
            nats, hist_registry, "synthetic", queue_group, ctx, verifier));
    }

    return subs;
}

} // namespace ores::synthetic::messaging
