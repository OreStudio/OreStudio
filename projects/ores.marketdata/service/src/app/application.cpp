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
#include "ores.marketdata.service/app/application.hpp"
#include "ores.database/service/context_factory.hpp"
#include "ores.eventing.api/service/event_bus.hpp"
#include "ores.eventing.core/service/postgres_event_source.hpp"
#include "ores.iam.api/eventing/tenant_event.hpp"
#include "ores.iam.client/client/service_token_provider.hpp"
#include "ores.marketdata.api/domain/tick_subjects.hpp"
#include "ores.marketdata.api/eventing/feed_event.hpp"
#include "ores.marketdata.api/eventing/feed_scope_event.hpp"
#include "ores.marketdata.api/eventing/market_data_mapping_event.hpp"
#include "ores.marketdata.api/eventing/market_data_vendor_instrument_event.hpp"
#include "ores.marketdata.api/eventing/route_event.hpp"
#include "ores.marketdata.api/eventing/subscription_event.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/messaging/registrar.hpp"
#include "ores.marketdata.service/app/adapter_supervisor.hpp"
#include "ores.marketdata.service/app/crm_ingest_bridge.hpp"
#include "ores.marketdata.service/app/delivery_meter.hpp"
#include "ores.marketdata.service/app/feed_ingest_loop.hpp"
#include "ores.marketdata.service/app/staleness_policy.hpp"
#include "ores.marketdata.service/app/usage_recorder.hpp"
#include "ores.marketdata.service/messaging/adapter_event_registrar.hpp"
#include "ores.marketdata.service/messaging/adapter_status_handler.hpp"
#include "ores.marketdata.service/messaging/approval_gated_curve_publish_handler.hpp"
#include "ores.marketdata.service/messaging/bill_handler.hpp"
#include "ores.marketdata.service/messaging/composite_event_registrar.hpp"
#include "ores.marketdata.service/messaging/composite_input_event_registrar.hpp"
#include "ores.marketdata.service/messaging/crm_handler.hpp"
#include "ores.marketdata.service/messaging/curve_analytics_handler.hpp"
#include "ores.marketdata.service/messaging/curve_member_series_registrar.hpp"
#include "ores.marketdata.service/messaging/curve_publish_event_registrar.hpp"
#include "ores.marketdata.service/messaging/curve_republish_handler.hpp"
#include "ores.marketdata.service/messaging/delivery_count_event_registrar.hpp"
#include "ores.marketdata.service/messaging/demand_interval_event_registrar.hpp"
#include "ores.marketdata.service/messaging/feed_event_registrar.hpp"
#include "ores.marketdata.service/messaging/feed_scope_event_registrar.hpp"
#include "ores.marketdata.service/messaging/fixing_series_summary_handler.hpp"
#include "ores.marketdata.service/messaging/fx_forward_publish_event_registrar.hpp"
#include "ores.marketdata.service/messaging/fx_forward_publish_operations_handler.hpp"
#include "ores.marketdata.service/messaging/fx_forward_publish_point_event_registrar.hpp"
#include "ores.marketdata.service/messaging/fx_forward_publish_spot_event_registrar.hpp"
#include "ores.marketdata.service/messaging/fx_montage_handler.hpp"
#include "ores.marketdata.service/messaging/fx_vol_surface_operations_handler.hpp"
#include "ores.marketdata.service/messaging/instrument_catalogue_handler.hpp"
#include "ores.marketdata.service/messaging/ir_vol_surface_operations_handler.hpp"
#include "ores.marketdata.service/messaging/market_data_mapping_event_registrar.hpp"
#include "ores.marketdata.service/messaging/market_data_vendor_instrument_event_registrar.hpp"
#include "ores.marketdata.service/messaging/market_fixing_event_registrar.hpp"
#include "ores.marketdata.service/messaging/market_series_event_registrar.hpp"
#include "ores.marketdata.service/messaging/observation_lineage_event_registrar.hpp"
#include "ores.marketdata.service/messaging/pair_levels_handler.hpp"
#include "ores.marketdata.service/messaging/party_demand_handler.hpp"
#include "ores.marketdata.service/messaging/party_fixing_event_registrar.hpp"
#include "ores.marketdata.service/messaging/party_fixing_operations_handler.hpp"
#include "ores.marketdata.service/messaging/party_fixing_withdrawal_event_registrar.hpp"
#include "ores.marketdata.service/messaging/produced_object_operations_handler.hpp"
#include "ores.marketdata.service/messaging/provider_event_registrar.hpp"
#include "ores.marketdata.service/messaging/provisioning_step_registrar.hpp"
#include "ores.marketdata.service/messaging/publish_due_curves_handler.hpp"
#include "ores.marketdata.service/messaging/published_curves_handler.hpp"
#include "ores.marketdata.service/messaging/rate_card_component_event_registrar.hpp"
#include "ores.marketdata.service/messaging/rate_ladder_handler.hpp"
#include "ores.marketdata.service/messaging/route_event_registrar.hpp"
#include "ores.marketdata.service/messaging/series_classification_rule_event_registrar.hpp"
#include "ores.marketdata.service/messaging/series_identity_shape_entry_event_registrar.hpp"
#include "ores.marketdata.service/messaging/series_identity_shape_event_registrar.hpp"
#include "ores.marketdata.service/messaging/session_event_registrar.hpp"
#include "ores.marketdata.service/messaging/set_withdrawal_handler.hpp"
#include "ores.marketdata.service/messaging/subscription_event_registrar.hpp"
#include "ores.marketdata.service/messaging/subscription_interval_event_registrar.hpp"
#include "ores.marketdata.service/messaging/supplier_event_registrar.hpp"
#include "ores.marketdata.service/messaging/surface_resolution_event_registrar.hpp"
#include "ores.marketdata.service/messaging/surface_resolution_operations_handler.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.refdata.api/eventing/crm_driver_pair_event.hpp"
#include "ores.refdata.api/eventing/crm_enabled_derived_pair_event.hpp"
#include "ores.refdata.api/eventing/crm_topology_config_event.hpp"
#include "ores.service/service/domain_service_runner.hpp"
#include "ores.service/service/heartbeat_publisher.hpp"
#include "ores.utility/version/version.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <memory>
#include <utility>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

constexpr std::string_view service_name = "ores.marketdata.service";
constexpr std::string_view service_version = ORES_VERSION;

}

ores::database::context application::make_context(const ores::database::database_options& db_opts) {
    using ores::database::context_factory;

    context_factory::configuration cfg{.database_options = db_opts,
                                       .pool_min = static_cast<std::size_t>(db_opts.pool_min),
                                       .pool_max = static_cast<std::size_t>(db_opts.pool_max),
                                       .pool_idle_seconds =
                                           static_cast<std::size_t>(db_opts.pool_idle),
                                       .num_attempts = 10,
                                       .wait_time_in_seconds = 1,
                                       .service_account = db_opts.user};

    return context_factory::make_context(cfg);
}

application::application() = default;

boost::asio::awaitable<void> application::run(boost::asio::io_context& io_ctx,
                                              const config::options& cfg) const {

    ORES_LOG_SEV(lg(), info) << ores::utility::version::format_startup_message(
        "ores.marketdata.service", 0, 1);

    // One threshold per instrument kind, when the deployment states one. A read
    // asks for its kind, so a curve and a surface can age differently.
    if (cfg.stale_seconds_ir > 0)
        app::staleness_policy::configure("ir", cfg.stale_seconds_ir);
    if (cfg.stale_seconds_fx > 0)
        app::staleness_policy::configure("fx", cfg.stale_seconds_fx);

    ores::nats::service::client nats(cfg.nats);
    nats.connect();

    try {
        auto admin = nats.make_admin();
        // A tick is perishable and travels on core NATS. The two streams that stored
        // every tick for seven days had no consumer. A server that still holds them
        // from an earlier run loses them here. The delete is idempotent.
        admin.delete_stream(nats.make_stream_name("synthetic_ticks"));
        admin.delete_stream(nats.make_stream_name("marketdata_ticks"));
        ORES_LOG_SEV(lg(), info)
            << "JetStream tick streams retired: synthetic_ticks, marketdata_ticks";
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Failed to retire the JetStream tick streams: " << e.what();
        throw;
    }

    // Authenticated client for service-to-service calls: import_handler reads
    // ores.refdata's currency_pair reference data through it for FX quote
    // convention checking during import. The token provider authenticates with
    // the service's own database account credentials, and is kept beside the
    // client because a provisioning step enters a tenant with it.
    auto service_token = ores::iam::client::make_service_token_provider(
        nats, cfg.database.user, cfg.database.password);
    ores::nats::service::nats_client svc_nats(nats, service_token);

    auto crm_bridge = std::make_shared<crm_ingest_bridge>(make_context(cfg.database));
    std::shared_ptr<tick_writer> ticks;
    if (!cfg.tick_writer_user.empty()) {
        ticks =
            std::make_shared<tick_writer>(tick_writer_options{.user = cfg.tick_writer_user,
                                                              .password = cfg.tick_writer_password,
                                                              .host = cfg.database.host,
                                                              .database = cfg.database.database,
                                                              .port = cfg.database.port});
        ORES_LOG_SEV(lg(), info) << "Ticks are stored in the tick table as '"
                                 << cfg.tick_writer_user << "'";
    } else {
        ORES_LOG_SEV(lg(), warn) << "No tick writer role is set, so ticks are republished and "
                                    "not stored";
    }
    auto ingest =
        std::make_shared<feed_ingest_loop>(nats, make_context(cfg.database), crm_bridge, ticks);
    auto supervisor = std::make_shared<adapter_supervisor>(nats, make_context(cfg.database));
    // The supervisor knows the demand and the catalogue, and only the ingest knows what
    // arrived: a feed's silence is judged on both.
    supervisor->set_health_source([ingest] {
        std::map<std::string, adapter_supervisor::source_health> out;
        for (const auto& [adapter, health] : ingest->health())
            out.emplace(
                adapter,
                adapter_supervisor::source_health{.last_tick_age_ms = health.last_tick_age_ms,
                                                  .ticks_last_minute = health.ticks_last_minute,
                                                  .watching_for_ms = health.watching_for_ms});
        return out;
    });
    supervisor->set_tenant_source([ingest] { return ingest->tenant_consumers(); });
    auto meter = std::make_shared<delivery_meter>();
    auto usage = std::make_shared<usage_recorder>(make_context(cfg.database), meter);
    ingest->set_delivery_meter(meter);
    supervisor->set_catalogue_listener(
        [usage](const demand_catalogue& catalogue, std::chrono::system_clock::time_point now) {
            usage->post(catalogue, now);
        });

    namespace ev = ores::eventing;
    namespace mdm = ores::marketdata::messaging;
    namespace rdm = ores::refdata::messaging;
    namespace mdsm = ores::marketdata::service::messaging;
    ev::service::event_bus event_bus;
    ev::service::postgres_event_source event_source(make_context(cfg.database), event_bus);

    // The generated registrars own each entity's mapping and its NATS
    // publication: each reads the trigger's channel and publishes the
    // canonical event. Composing them by hand instead left five entities
    // with a mapping no one registered, so nothing they wrote reached NATS.
    auto adapter_sub = mdsm::register_adapter_event_mapping(event_source, event_bus, nats);
    auto supplier_sub = mdsm::register_supplier_event_mapping(event_source, event_bus, nats);
    auto provider_sub = mdsm::register_provider_event_mapping(event_source, event_bus, nats);
    auto feed_sub = mdsm::register_feed_event_mapping(event_source, event_bus, nats);
    auto feed_scope_sub = mdsm::register_feed_scope_event_mapping(event_source, event_bus, nats);
    auto session_sub = mdsm::register_session_event_mapping(event_source, event_bus, nats);
    auto market_data_vendor_instrument_sub =
        mdsm::register_market_data_vendor_instrument_event_mapping(event_source, event_bus, nats);
    auto market_data_mapping_sub =
        mdsm::register_market_data_mapping_event_mapping(event_source, event_bus, nats);
    auto subscription_sub =
        mdsm::register_subscription_event_mapping(event_source, event_bus, nats);
    auto route_sub = mdsm::register_route_event_mapping(event_source, event_bus, nats);
    auto composite_input_sub =
        mdsm::register_composite_input_event_mapping(event_source, event_bus, nats);
    auto composite_sub = mdsm::register_composite_event_mapping(event_source, event_bus, nats);
    auto rate_card_component_sub =
        mdsm::register_rate_card_component_event_mapping(event_source, event_bus, nats);
    auto delivery_count_sub =
        mdsm::register_delivery_count_event_mapping(event_source, event_bus, nats);
    auto demand_interval_sub =
        mdsm::register_demand_interval_event_mapping(event_source, event_bus, nats);
    auto subscription_interval_sub =
        mdsm::register_subscription_interval_event_mapping(event_source, event_bus, nats);
    auto market_series_sub =
        mdsm::register_market_series_event_mapping(event_source, event_bus, nats);
    auto market_fixing_sub =
        mdsm::register_market_fixing_event_mapping(event_source, event_bus, nats);
    auto observation_lineage_sub =
        mdsm::register_observation_lineage_event_mapping(event_source, event_bus, nats);
    auto series_classification_rule_sub =
        mdsm::register_series_classification_rule_event_mapping(event_source, event_bus, nats);
    auto series_identity_shape_sub =
        mdsm::register_series_identity_shape_event_mapping(event_source, event_bus, nats);
    auto series_identity_shape_entry_sub =
        mdsm::register_series_identity_shape_entry_event_mapping(event_source, event_bus, nats);
    auto curve_publish_sub =
        mdsm::register_curve_publish_event_mapping(event_source, event_bus, nats);
    auto fx_forward_publish_sub =
        mdsm::register_fx_forward_publish_event_mapping(event_source, event_bus, nats);
    auto fx_forward_publish_point_sub =
        mdsm::register_fx_forward_publish_point_event_mapping(event_source, event_bus, nats);
    auto fx_forward_publish_spot_sub =
        mdsm::register_fx_forward_publish_spot_event_mapping(event_source, event_bus, nats);
    auto party_fixing_sub =
        mdsm::register_party_fixing_event_mapping(event_source, event_bus, nats);
    auto party_fixing_withdrawal_sub =
        mdsm::register_party_fixing_withdrawal_event_mapping(event_source, event_bus, nats);
    auto surface_resolution_sub =
        mdsm::register_surface_resolution_event_mapping(event_source, event_bus, nats);

    // A route, a subscription, a source, a vendor instrument or a mapping changes what the loop
    // maps and to whom it stores, and what each adapter is asked to publish. Each of them
    // refreshes both.
    auto route_refresh_sub =
        event_bus.subscribe<mdm::route_event>([ingest, supervisor](const mdm::route_event&) {
            ORES_LOG_SEV(lg(), info) << "Route changed — refreshing ingest loop and demand.";
            ingest->refresh();
            supervisor->request_refresh();
        });
    auto subscription_refresh_sub =
        event_bus.subscribe<mdm::subscription_event>([supervisor](const mdm::subscription_event&) {
            ORES_LOG_SEV(lg(), info) << "Subscription changed — refreshing adapter demand.";
            supervisor->request_refresh();
        });
    auto source_refresh_sub =
        event_bus.subscribe<mdm::feed_event>([ingest, supervisor](const mdm::feed_event&) {
            ORES_LOG_SEV(lg(), info) << "Source changed — refreshing ingest loop and demand.";
            ingest->refresh();
            supervisor->request_refresh();
        });
    auto vendor_instrument_refresh_sub =
        event_bus.subscribe<mdm::market_data_vendor_instrument_event>(
            [ingest, supervisor](const mdm::market_data_vendor_instrument_event&) {
                ORES_LOG_SEV(lg(), info)
                    << "Vendor instrument changed — refreshing ingest loop and demand.";
                ingest->refresh();
                supervisor->request_refresh();
            });
    auto feed_scope_refresh_sub =
        event_bus.subscribe<mdm::feed_scope_event>([supervisor](const mdm::feed_scope_event&) {
            ORES_LOG_SEV(lg(), info) << "Feed scope changed — refreshing demand.";
            supervisor->request_refresh();
        });
    auto mapping_refresh_sub = event_bus.subscribe<mdm::market_data_mapping_event>(
        [ingest, supervisor](const mdm::market_data_mapping_event&) {
            ORES_LOG_SEV(lg(), info) << "Mapping changed — refreshing ingest loop and demand.";
            ingest->refresh();
            supervisor->request_refresh();
        });

    // A tenant's routes and subscriptions count only once the tenant is live, and a provision
    // writes them before it makes the tenant live, so the change of a tenant refreshes both
    // what the loop stores to and what each adapter is asked to publish.
    event_source.register_entity_event_mapping<ores::iam::messaging::tenant_event>(
        "ores_iam_tenants");
    auto tenant_refresh_sub = event_bus.subscribe<ores::iam::messaging::tenant_event>(
        [ingest, supervisor](const ores::iam::messaging::tenant_event&) {
            ORES_LOG_SEV(lg(), info) << "Tenant changed — refreshing ingest loop and demand.";
            ingest->refresh();
            supervisor->request_refresh();
        });

    // Refdata owns these tables and publishes their changes. This service
    // listens on the same channels to rebuild its engines, so each channel is
    // mapped to the canonical event and nothing here republishes it.
    event_source.register_entity_event_mapping<rdm::crm_topology_config_event>(
        "ores_refdata_crm_topology_configs");
    event_source.register_entity_event_mapping<rdm::crm_driver_pair_event>(
        "ores_refdata_crm_driver_pairs");
    event_source.register_entity_event_mapping<rdm::crm_enabled_derived_pair_event>(
        "ores_refdata_crm_enabled_derived_pairs");
    auto crm_topology_sub = event_bus.subscribe<rdm::crm_topology_config_event>(
        [crm_bridge](const rdm::crm_topology_config_event&) {
            ORES_LOG_SEV(lg(), info) << "CRM topology config changed — refreshing CRM engines.";
            crm_bridge->refresh();
        });
    auto crm_driver_pair_sub = event_bus.subscribe<rdm::crm_driver_pair_event>(
        [crm_bridge](const rdm::crm_driver_pair_event&) {
            ORES_LOG_SEV(lg(), info) << "CRM driver pair changed — refreshing CRM engines.";
            crm_bridge->refresh();
        });
    auto crm_enabled_derived_pair_sub = event_bus.subscribe<rdm::crm_enabled_derived_pair_event>(
        [crm_bridge](const rdm::crm_enabled_derived_pair_event&) {
            ORES_LOG_SEV(lg(), info)
                << "CRM enabled derived pair changed — refreshing CRM engines.";
            crm_bridge->refresh();
        });
    event_source.start();
    crm_bridge->refresh();

    // Bound before the await, so no lambda of the call lives in this frame; see run().
    auto service_run = ores::service::service::run(
        io_ctx,
        nats,
        make_context(cfg.database),
        "ores.marketdata.service",
        [&cfg, ingest, supervisor, &svc_nats, service_token, crm_bridge](auto& n, auto c, auto v) {
            auto subs = ores::marketdata::messaging::registrar::register_handlers(
                n, c, svc_nats, v, cfg.http_base_url);

            // The provisioning steps the service owns, on their own stream and
            // consumer: the engine sends them, and each one holds a session
            // inside the tenant its command names.
            auto provisioning = ores::marketdata::service::messaging::provisioning_step_registrar::
                register_handlers(
                    n, c, service_token, [supervisor] { return supervisor->refused_series(); });
            for (auto& sub : provisioning)
                subs.push_back(std::move(sub));
            for (auto& sub : ores::marketdata::service::messaging::curve_member_series_registrar::
                     register_handlers(n, c))
                subs.push_back(std::move(sub));

            namespace mm = ores::marketdata::messaging;
            constexpr auto queue = "ores.marketdata.service";
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_crm_rate_request::nats_subject),
                                  queue,
                                  [&n, c, v, crm_bridge](ores::nats::message msg) mutable {
                                      mm::crm_handler h(n, c, v, crm_bridge);
                                      h.rate(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_crm_rates_request::nats_subject),
                                  queue,
                                  [&n, c, v, crm_bridge](ores::nats::message msg) mutable {
                                      mm::crm_handler h(n, c, v, crm_bridge);
                                      h.rates(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(std::string(mm::get_pair_levels_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::pair_levels_handler h(n, c, v);
                                                 h.get_pair_levels(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_party_demand_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::party_demand_handler h(n, c, v);
                                      h.get_party_demand(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::list_fixing_series_summaries_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::fixing_series_summary_handler h(n, c, v);
                    h.list(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(std::string(mm::compute_bill_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::bill_handler h(n, c, v);
                                                 h.compute(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_adapter_status_request::nats_subject),
                                  queue,
                                  [&n, c, v, supervisor, ingest](ores::nats::message msg) mutable {
                                      mm::adapter_status_handler h(n, c, v, supervisor, ingest);
                                      h.list(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(std::string(mm::republish_curve_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::curve_republish_handler h(n, c, v);
                                                 h.republish(std::move(msg));
                                             }));
            subs.push_back(n.queue_subscribe(std::string(mm::compute_curve_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::curve_republish_handler h(n, c, v);
                                                 h.compute(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::publish_due_curves_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::publish_due_curves_handler h(n, c, v);
                                      h.publish_due(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::publish_fx_forward_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::fx_forward_publish_operations_handler h(n, c, v);
                                      h.publish(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_published_fx_forward_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::fx_forward_publish_operations_handler h(n, c, v);
                                      h.read(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::calibrate_fx_vol_surface_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::fx_vol_surface_operations_handler h(n, c, v);
                                      h.calibrate(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::calibrate_ir_vol_surface_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::ir_vol_surface_operations_handler h(n, c, v);
                                      h.calibrate(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::publish_ir_vol_surface_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::ir_vol_surface_operations_handler h(n, c, v);
                                      h.publish(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::get_ir_vol_surface_publish_subject_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::ir_vol_surface_operations_handler h(n, c, v);
                    h.read_publish(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::get_published_ir_vol_surface_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::ir_vol_surface_operations_handler h(n, c, v);
                    h.read_published(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::list_published_ir_vol_surfaces_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::ir_vol_surface_operations_handler h(n, c, v);
                    h.list_published(std::move(msg));
                }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::fit_fx_vol_quotes_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::fx_vol_surface_operations_handler h(n, c, v);
                                      h.fit(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::publish_fx_vol_surface_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::fx_vol_surface_operations_handler h(n, c, v);
                                      h.publish(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::get_fx_vol_surface_publish_subject_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::fx_vol_surface_operations_handler h(n, c, v);
                    h.read_publish(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::get_published_fx_vol_surface_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::fx_vol_surface_operations_handler h(n, c, v);
                    h.read_published(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::list_published_fx_vol_surfaces_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::fx_vol_surface_operations_handler h(n, c, v);
                    h.list_published(std::move(msg));
                }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_produced_objects_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::produced_object_operations_handler h(n, c, v);
                                      h.list(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_series_sources_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::produced_object_operations_handler h(n, c, v);
                                      h.sources(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(std::string(mm::withdraw_set_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::set_withdrawal_handler h(n, c, v);
                                                 h.withdraw(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::state_party_fixing_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::party_fixing_operations_handler h(n, c, v);
                                      h.state(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_party_fixing_states_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::party_fixing_operations_handler h(n, c, v);
                                      h.list(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_party_fixing_subjects_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::party_fixing_operations_handler h(n, c, v);
                                      h.subjects(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::withdraw_party_fixing_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::party_fixing_operations_handler h(n, c, v);
                                      h.withdraw(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::record_surface_resolution_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::surface_resolution_operations_handler h(n, c, v);
                                      h.record(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::withdraw_surface_resolution_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::surface_resolution_operations_handler h(n, c, v);
                    h.withdraw(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(std::string(mm::publish_curve_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::approval_gated_curve_publish_handler h(
                                                     n, c, v);
                                                 h.publish(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_published_curves_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::published_curves_handler h(n, c, v);
                                      h.list(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_published_curve_sets_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::published_curves_handler h(n, c, v);
                                      h.sets(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(mm::get_currency_curve_families_request::nats_subject),
                queue,
                [&n, c, v](ores::nats::message msg) mutable {
                    mm::published_curves_handler h(n, c, v);
                    h.families(std::move(msg));
                }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::build_curve_family_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::published_curves_handler h(n, c, v);
                                      h.build_family(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::check_curve_family_member_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::published_curves_handler h(n, c, v);
                                      h.check_member(std::move(msg));
                                  }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::add_curve_family_member_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::published_curves_handler h(n, c, v);
                                      h.add_member(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(std::string(mm::withdraw_curve_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::published_curves_handler h(n, c, v);
                                                 h.withdraw(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::list_instruments_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::instrument_catalogue_handler h(n, c, v);
                                      h.list(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(std::string(mm::get_rate_ladder_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::rate_ladder_handler h(n, c, v);
                                                 h.read(std::move(msg));
                                             }));
            subs.push_back(n.queue_subscribe(std::string(mm::get_fx_montage_request::nats_subject),
                                             queue,
                                             [&n, c, v](ores::nats::message msg) mutable {
                                                 mm::fx_montage_handler h(n, c, v);
                                                 h.read(std::move(msg));
                                             }));
            subs.push_back(
                n.queue_subscribe(std::string(mm::get_curve_analytics_request::nats_subject),
                                  queue,
                                  [&n, c, v](ores::nats::message msg) mutable {
                                      mm::curve_analytics_handler h(n, c, v);
                                      h.read(std::move(msg));
                                  }));
            return subs;
        },
        [&nats, ingest, supervisor, usage](boost::asio::io_context& ioc) {
            auto hb = std::make_shared<ores::service::service::heartbeat_publisher>(
                std::string(service_name), std::string(service_version), nats);
            boost::asio::co_spawn(ioc, [hb]() { return hb->run(); }, boost::asio::detached);
            ingest->start();
            supervisor->start();
            usage->start();
        });
    co_await std::move(service_run);

    event_source.stop();
    co_return;
}

}
