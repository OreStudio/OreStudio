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
#include "ores.marketdata.core/messaging/registrar.hpp"
#include "ores.history.core/messaging/registrar.hpp"
#include "ores.history.core/service/dispatch_registry.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.api/messaging/publish_operation_protocol.hpp"
#include "ores.marketdata.core/messaging/adapter_registrar.hpp"
#include "ores.marketdata.core/messaging/build_message_registrar.hpp"
#include "ores.marketdata.core/messaging/composite_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/composite_input_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/composite_input_registrar.hpp"
#include "ores.marketdata.core/messaging/composite_registrar.hpp"
#include "ores.marketdata.core/messaging/curve_publish_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/curve_publish_registrar.hpp"
#include "ores.marketdata.core/messaging/curve_snapshot_handler.hpp"
#include "ores.marketdata.core/messaging/delivery_count_registrar.hpp"
#include "ores.marketdata.core/messaging/demand_interval_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/demand_interval_registrar.hpp"
#include "ores.marketdata.core/messaging/feed_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/feed_registrar.hpp"
#include "ores.marketdata.core/messaging/feed_scope_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/feed_scope_registrar.hpp"
#include "ores.marketdata.core/messaging/fixing_read_handler.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_point_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_point_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_spot_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_forward_publish_spot_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_vol_surface_calibration_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_vol_surface_calibration_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_vol_surface_publish_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/fx_vol_surface_publish_registrar.hpp"
#include "ores.marketdata.core/messaging/import_handler.hpp"
#include "ores.marketdata.core/messaging/ir_curve_candidate_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/ir_curve_candidate_registrar.hpp"
#include "ores.marketdata.core/messaging/ir_vol_surface_calibration_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/ir_vol_surface_calibration_registrar.hpp"
#include "ores.marketdata.core/messaging/ir_vol_surface_publish_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/ir_vol_surface_publish_registrar.hpp"
#include "ores.marketdata.core/messaging/manual_fixing_handler.hpp"
#include "ores.marketdata.core/messaging/manual_point_handler.hpp"
#include "ores.marketdata.core/messaging/market_calibration_value_registrar.hpp"
#include "ores.marketdata.core/messaging/market_data_mapping_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/market_data_mapping_registrar.hpp"
#include "ores.marketdata.core/messaging/market_data_vendor_instrument_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/market_data_vendor_instrument_registrar.hpp"
#include "ores.marketdata.core/messaging/market_fixing_registrar.hpp"
#include "ores.marketdata.core/messaging/market_input_value_registrar.hpp"
#include "ores.marketdata.core/messaging/market_observation_registrar.hpp"
#include "ores.marketdata.core/messaging/market_scenario_value_registrar.hpp"
#include "ores.marketdata.core/messaging/market_series_asset_class_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/market_series_asset_class_registrar.hpp"
#include "ores.marketdata.core/messaging/market_series_handler.hpp"
#include "ores.marketdata.core/messaging/market_series_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/market_series_registrar.hpp"
#include "ores.marketdata.core/messaging/market_state_handler.hpp"
#include "ores.marketdata.core/messaging/observation_lineage_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/observation_lineage_registrar.hpp"
#include "ores.marketdata.core/messaging/ore_export_handler.hpp"
#include "ores.marketdata.core/messaging/oresmd_schema_handler.hpp"
#include "ores.marketdata.core/messaging/oresmd_uri_handler.hpp"
#include "ores.marketdata.core/messaging/party_fixing_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/party_fixing_registrar.hpp"
#include "ores.marketdata.core/messaging/party_fixing_withdrawal_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/party_fixing_withdrawal_registrar.hpp"
#include "ores.marketdata.core/messaging/provider_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/provider_registrar.hpp"
#include "ores.marketdata.core/messaging/provider_terms_handler.hpp"
#include "ores.marketdata.core/messaging/publication_registrar.hpp"
#include "ores.marketdata.core/messaging/publish_from_dq_handler.hpp"
#include "ores.marketdata.core/messaging/published_set_read_handler.hpp"
#include "ores.marketdata.core/messaging/rate_card_component_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/rate_card_component_registrar.hpp"
#include "ores.marketdata.core/messaging/requirement_coverage_handler.hpp"
#include "ores.marketdata.core/messaging/route_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/route_registrar.hpp"
#include "ores.marketdata.core/messaging/series_classification_rule_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/series_classification_rule_registrar.hpp"
#include "ores.marketdata.core/messaging/series_evolution_handler.hpp"
#include "ores.marketdata.core/messaging/series_identity_handler.hpp"
#include "ores.marketdata.core/messaging/series_identity_shape_entry_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/series_identity_shape_entry_registrar.hpp"
#include "ores.marketdata.core/messaging/series_identity_shape_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/series_identity_shape_registrar.hpp"
#include "ores.marketdata.core/messaging/series_slice_handler.hpp"
#include "ores.marketdata.core/messaging/series_ticks_handler.hpp"
#include "ores.marketdata.core/messaging/session_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/session_registrar.hpp"
#include "ores.marketdata.core/messaging/subscription_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/subscription_interval_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/subscription_interval_registrar.hpp"
#include "ores.marketdata.core/messaging/subscription_registrar.hpp"
#include "ores.marketdata.core/messaging/supplier_registrar.hpp"
#include "ores.marketdata.core/messaging/surface_resolution_history_provider_registrar.hpp"
#include "ores.marketdata.core/messaging/surface_resolution_registrar.hpp"
#include "ores.marketdata.core/messaging/watchable_feeds_handler.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include <functional>
#include <memory>
#include <utility>

namespace ores::marketdata::messaging {

namespace {
// Function-local static: must outlive the history.v1.get subscription (see
// ores::history::messaging::register_history_handlers's doc), and
// register_handlers is only ever called once per service process.
ores::history::service::dispatch_registry& history_registry() {
    static ores::history::service::dispatch_registry instance;
    return instance;
}
}

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             ores::nats::service::nats_client& auth_nats,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier,
                             std::string http_base_url) {
    std::vector<ores::nats::service::subscription> subs;
    constexpr auto queue = "ores.marketdata.service";

    // Generated per-entity registrars (market series, fixings, observations,
    // feed bindings, observation lineages, classification rules and the
    // series asset-class junction). Each wires
    // the canonical CRUD set -- list/get/get-many/put/put-many/delete/
    // delete-many and the version reads -- to the generated handler.
    // subscription is move-only, so fold each returned vector in with move
    // iterators.
    const auto fold = [&subs](std::vector<ores::nats::service::subscription> s) {
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    };
    fold(register_market_series_handlers(nats, ctx, verifier));
    fold(register_market_fixing_handlers(nats, ctx, verifier));
    fold(register_market_observation_handlers(nats, ctx, verifier));
    fold(register_market_scenario_value_handlers(nats, ctx, verifier));
    fold(register_market_calibration_value_handlers(nats, ctx, verifier));
    fold(register_market_input_value_handlers(nats, ctx, verifier));
    fold(register_provider_handlers(nats, ctx, verifier));
    fold(register_adapter_handlers(nats, ctx, verifier));
    fold(register_supplier_handlers(nats, ctx, verifier));
    fold(register_feed_handlers(nats, ctx, verifier));
    fold(register_feed_scope_handlers(nats, ctx, verifier));
    fold(register_session_handlers(nats, ctx, verifier));
    fold(register_market_data_vendor_instrument_handlers(nats, ctx, verifier));
    fold(register_market_data_mapping_handlers(nats, ctx, verifier));
    fold(register_subscription_handlers(nats, ctx, verifier));
    fold(register_route_handlers(nats, ctx, verifier));
    fold(register_composite_input_handlers(nats, ctx, verifier));
    fold(register_composite_handlers(nats, ctx, verifier));
    fold(register_rate_card_component_handlers(nats, ctx, verifier));
    fold(register_delivery_count_handlers(nats, ctx, verifier));
    fold(register_demand_interval_handlers(nats, ctx, verifier));
    fold(register_subscription_interval_handlers(nats, ctx, verifier));
    fold(register_observation_lineage_handlers(nats, ctx, verifier));
    fold(register_series_classification_rule_handlers(nats, ctx, verifier));
    fold(register_series_identity_shape_handlers(nats, ctx, verifier));
    fold(register_series_identity_shape_entry_handlers(nats, ctx, verifier));
    fold(register_market_series_asset_class_handlers(nats, ctx, verifier));
    fold(register_publication_handlers(nats, ctx, verifier));
    fold(register_build_message_handlers(nats, ctx, verifier));
    fold(register_curve_publish_handlers(nats, ctx, verifier));
    fold(register_fx_forward_publish_handlers(nats, ctx, verifier));
    fold(register_fx_forward_publish_point_handlers(nats, ctx, verifier));
    fold(register_fx_forward_publish_spot_handlers(nats, ctx, verifier));
    fold(register_party_fixing_handlers(nats, ctx, verifier));
    fold(register_party_fixing_withdrawal_handlers(nats, ctx, verifier));
    fold(register_surface_resolution_handlers(nats, ctx, verifier));
    fold(register_fx_vol_surface_calibration_handlers(nats, ctx, verifier));
    fold(register_ir_curve_candidate_handlers(nats, ctx, verifier));
    fold(register_fx_vol_surface_publish_handlers(nats, ctx, verifier));
    fold(register_ir_vol_surface_calibration_handlers(nats, ctx, verifier));
    fold(register_ir_vol_surface_publish_handlers(nats, ctx, verifier));

    // The acceptance of a provider's terms, whose one writer is this handler.
    subs.push_back(nats.queue_subscribe(std::string(accept_provider_terms_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            provider_terms_handler h(nats, ctx, verifier);
                                            h.accept(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(std::string(withdraw_provider_terms_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            provider_terms_handler h(nats, ctx, verifier);
                                            h.withdraw(std::move(msg));
                                        }));
    subs.push_back(
        nats.queue_subscribe(std::string(accept_many_provider_terms_request::nats_subject),
                             queue,
                             [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                 provider_terms_handler h(nats, ctx, verifier);
                                 h.accept_many(std::move(msg));
                             }));

    // The durable fixings of an item: the latest on or before a date, and a window of days.
    subs.push_back(nats.queue_subscribe(std::string(get_fixing_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            fixing_read_handler h(nats, ctx, verifier);
                                            h.get_fixing(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(std::string(get_fixing_window_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            fixing_read_handler h(nats, ctx, verifier);
                                            h.get_fixing_window(std::move(msg));
                                        }));
    // The coverage of a set of series in one read: first and last date, and count.
    subs.push_back(nats.queue_subscribe(std::string(get_fixing_coverage_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            fixing_read_handler h(nats, ctx, verifier);
                                            h.get_fixing_coverage(std::move(msg));
                                        }));

    // The durable observations of a series over a window of days, every point each day.
    subs.push_back(nats.queue_subscribe(std::string(get_observation_window_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            fixing_read_handler h(nats, ctx, verifier);
                                            h.get_observation_window(std::move(msg));
                                        }));

    // The newest published set of a batch of series, for a view that joins them.
    subs.push_back(
        nats.queue_subscribe(std::string(get_latest_published_sets_request::nats_subject),
                             queue,
                             [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                 published_set_read_handler h(nats, ctx, verifier);
                                 h.latest(std::move(msg));
                             }));

    // Which of a run's addresses the market answers, asked before the run
    // submits anything so that an unvaluable trade is left out at the gate.
    subs.push_back(nats.queue_subscribe(std::string(get_requirement_coverage_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            requirement_coverage_handler h(nats, ctx, verifier);
                                            h.get_requirement_coverage(std::move(msg));
                                        }));

    // Market series export: the one market-series verb with no generated
    // protocol model, because it is a report-feed read rather than CRUD. It
    // lives in its own header and is registered here by hand.
    subs.push_back(nats.queue_subscribe(
        std::string(export_market_data_to_storage_request::nats_subject),
        queue,
        [&nats, ctx, verifier, http_base_url](ores::nats::message msg) mutable {
            market_series_handler h(nats, ctx, verifier);
            h.export_to_storage(std::move(msg), http_base_url);
        }));

    // The market state a run priced against: the caller names the run's output
    // archives and lends the token that reads them, because a cube is far too
    // large for a message.
    subs.push_back(nats.queue_subscribe(
        std::string(store_market_state_request::nats_subject),
        queue,
        [&nats, ctx, verifier, http_base_url](ores::nats::message msg) mutable {
            market_state_handler h(nats, ctx, verifier);
            h.store(std::move(msg), http_base_url);
        }));

    // The identity backfill: repairs the projection for series the write path
    // never saw, such as rows restored from a dump or written before the
    // projection existed.
    subs.push_back(nats.queue_subscribe(std::string(backfill_series_identity_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            market_series_handler h(nats, ctx, verifier);
                                            h.backfill_identity(std::move(msg));
                                        }));

    // The single-instant snapshot of a curve or grid, for curve/grid viewers.
    subs.push_back(nats.queue_subscribe(std::string(get_curve_snapshot_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            curve_snapshot_handler h(nats, ctx, verifier);
                                            h.get_snapshot(std::move(msg));
                                        }));

    // A whole composite object as instants by nodes, with the change each node
    // shows against the shape.
    subs.push_back(nats.queue_subscribe(std::string(get_series_evolution_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_evolution_handler h(nats, ctx, verifier);
                                            h.get_evolution(std::move(msg));
                                        }));

    // One component of a composite object as a term structure at each instant
    // in a range.
    subs.push_back(nats.queue_subscribe(std::string(get_series_slice_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_slice_handler h(nats, ctx, verifier);
                                            h.get_slice(std::move(msg));
                                        }));

    // Every tick of one series in a span of time, in one reply.
    subs.push_back(nats.queue_subscribe(std::string(get_series_ticks_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_ticks_handler h(nats, ctx, verifier);
                                            h.get_ticks(std::move(msg));
                                        }));

    // Every tick of one provider's series in a span of time, named as the stream is.
    subs.push_back(nats.queue_subscribe(std::string(get_provider_ticks_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_ticks_handler h(nats, ctx, verifier);
                                            h.get_provider_ticks(std::move(msg));
                                        }));

    // The feeds the session's party may watch live, asked before a watch starts.
    subs.push_back(nats.queue_subscribe(std::string(list_watchable_feeds_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            watchable_feeds_handler h(nats, ctx, verifier);
                                            h.list(std::move(msg));
                                        }));

    // Typed series identity: resolves a series from the identity fields a
    // caller states, so no caller builds an oresmd URI or matches on one.
    subs.push_back(nats.queue_subscribe(std::string(resolve_series_identity_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_identity_handler h(nats, ctx, verifier);
                                            h.resolve(std::move(msg));
                                        }));

    // The series a party can see, each as the typed identity the curve reads take.
    subs.push_back(nats.queue_subscribe(std::string(list_series_identities_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            series_identity_handler h(nats, ctx, verifier);
                                            h.list(std::move(msg));
                                        }));

    // A person's manual point on one node of a composite object: keyed so that it
    // owns the node, and cleared so that the feed value shows again.
    subs.push_back(nats.queue_subscribe(std::string(key_manual_point_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            manual_point_handler h(nats, ctx, verifier);
                                            h.key(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(std::string(clear_manual_point_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            manual_point_handler h(nats, ctx, verifier);
                                            h.clear(std::move(msg));
                                        }));

    // A party's own fixing: a day the platform did not state, stated with its reason,
    // and released again so the source's value shows.
    subs.push_back(nats.queue_subscribe(std::string(state_fixing_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            manual_fixing_handler h(nats, ctx, verifier);
                                            h.state(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(std::string(clear_stated_fixing_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            manual_fixing_handler h(nats, ctx, verifier);
                                            h.clear(std::move(msg));
                                        }));

    // The oresmd schema: what a URI may hold, for a client that edits one.
    subs.push_back(nats.queue_subscribe(std::string(describe_oresmd_schema_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            oresmd_schema_handler h(nats, ctx, verifier);
                                            h.describe(std::move(msg));
                                        }));

    // Read an oresmd URI into its parts, and write one from its parts, through
    // the codec.
    subs.push_back(nats.queue_subscribe(std::string(parse_oresmd_uri_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            oresmd_uri_handler h(nats, ctx, verifier);
                                            h.parse(std::move(msg));
                                        }));
    subs.push_back(nats.queue_subscribe(std::string(compose_oresmd_uri_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            oresmd_uri_handler h(nats, ctx, verifier);
                                            h.compose(std::move(msg));
                                        }));

    // Import
    subs.push_back(
        nats.queue_subscribe(std::string(import_market_data_request::nats_subject),
                             queue,
                             [&nats, ctx, verifier, &auth_nats](ores::nats::message msg) mutable {
                                 import_handler h(nats, ctx, verifier, auth_nats);
                                 h.import(std::move(msg));
                             }));

    // Export
    subs.push_back(nats.queue_subscribe(std::string(export_market_data_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            ore_export_handler h(nats, ctx, verifier);
                                            h.write_all(std::move(msg));
                                        }));

    // Publish-from-DQ workflow step handler
    {
        auto pdq = std::make_shared<publish_from_dq_handler>(nats, ctx);
        ores::service::messaging::step_routes routes;
        routes.on(publish_market_data_observations_from_dq_request::nats_subject,
                  [pdq](ores::nats::delivery delivery) { pdq->handle(std::move(delivery)); });
        routes.on(publish_adapters_from_dq_request::nats_subject,
                  [pdq](ores::nats::delivery delivery) { pdq->handle(std::move(delivery)); });
        routes.on(publish_suppliers_from_dq_request::nats_subject,
                  [pdq](ores::nats::delivery delivery) { pdq->handle(std::move(delivery)); });
        subs.push_back(ores::service::messaging::serve_step_commands(nats, queue, routes));
    }

    // ----------------------------------------------------------------
    // Generic history.v1.get subject. The registrar resolves each request
    // into a scoped context exactly like every other subject
    // (make_request_context), so a provider sees the same
    // tenant/party/roles/workspace visibility any other handler in this
    // file would. The two no_audit_columns entities have no provider: the
    // facet is withheld for them, because a version type has to carry an
    // actor as well as the timestamp and they carry neither.
    // ----------------------------------------------------------------
    {
        auto& hist_registry = history_registry();
        register_market_series_history_provider(hist_registry);
        register_market_series_asset_class_history_provider(hist_registry);
        register_curve_publish_history_provider(hist_registry);
        register_fx_forward_publish_history_provider(hist_registry);
        register_fx_forward_publish_point_history_provider(hist_registry);
        register_fx_forward_publish_spot_history_provider(hist_registry);
        register_party_fixing_history_provider(hist_registry);
        register_party_fixing_withdrawal_history_provider(hist_registry);
        register_surface_resolution_history_provider(hist_registry);
        register_fx_vol_surface_calibration_history_provider(hist_registry);
        register_ir_curve_candidate_history_provider(hist_registry);
        register_fx_vol_surface_publish_history_provider(hist_registry);
        register_ir_vol_surface_calibration_history_provider(hist_registry);
        register_ir_vol_surface_publish_history_provider(hist_registry);
        register_provider_history_provider(hist_registry);
        register_feed_history_provider(hist_registry);
        register_feed_scope_history_provider(hist_registry);
        register_session_history_provider(hist_registry);
        register_market_data_vendor_instrument_history_provider(hist_registry);
        register_market_data_mapping_history_provider(hist_registry);
        register_subscription_history_provider(hist_registry);
        register_route_history_provider(hist_registry);
        register_composite_input_history_provider(hist_registry);
        register_composite_history_provider(hist_registry);
        register_rate_card_component_history_provider(hist_registry);
        register_demand_interval_history_provider(hist_registry);
        register_subscription_interval_history_provider(hist_registry);
        register_observation_lineage_history_provider(hist_registry);
        register_series_classification_rule_history_provider(hist_registry);
        register_series_identity_shape_history_provider(hist_registry);
        register_series_identity_shape_entry_history_provider(hist_registry);

        subs.push_back(ores::history::messaging::register_history_handlers(
            nats, hist_registry, "marketdata", queue, ctx, verifier));
    }

    return subs;
}

}
