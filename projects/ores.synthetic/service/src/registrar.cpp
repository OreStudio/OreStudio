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
#include "registrar.hpp"
#include "fault_handler.hpp"
#include "feed_config_handler.hpp"
#include "feed_overview_handler.hpp"
#include "feed_selection_handler.hpp"
#include "folder_feed_control_handler.hpp"
#include "fx_mixture_conversion_handler.hpp"
#include "fx_simple_conversion_handler.hpp"
#include "ir_curve_preview_handler.hpp"
#include "ir_parameter_conversion_handler.hpp"
#include "latent_market_handler.hpp"
#include "market_regime_handler.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.synthetic.api/messaging/feed_config_protocol.hpp"
#include "ores.synthetic.api/messaging/feed_selection_protocol.hpp"
#include "ores.synthetic.api/messaging/ir_curve_operations_protocol.hpp"
#include "ores.synthetic.service/messaging/provisioning_step_registrar.hpp"
#include "simulate_handler.hpp"

namespace ores::synthetic::service {

namespace {
inline auto& registrar_lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.service.registrar");
    return instance;
}
} // namespace

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             ores::nats::service::nats_client& auth_nats,
                             ores::nats::service::nats_client::token_provider service_token,
                             generator_fleet& generators,
                             std::shared_ptr<ores::synthetic::feed::fault_state> faults,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier,
                             const feed_kind_registry& registry,
                             ores::analytics::quant::service::run_market& market) {
    std::vector<ores::nats::service::subscription> subs;
    auto& loop = market.loop();
    constexpr auto queue = "ores.synthetic.service";

    using namespace ores::marketdata::messaging;
    using namespace ores::synthetic::messaging;

    subs.push_back(nats.queue_subscribe(
        std::string(start_feed_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_config_handler h(nats, auth_nats, generators, ctx, verifier, registry, market);
            h.start(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(stop_feed_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_config_handler h(nats, auth_nats, generators, ctx, verifier, registry, market);
            h.stop(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(list_feeds_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_config_handler h(nats, auth_nats, generators, ctx, verifier, registry, market);
            h.list(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(calibrate_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_config_handler h(nats, auth_nats, generators, ctx, verifier, registry, market);
            h.calibrate(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(review_variance_calibration_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_config_handler h(nats, auth_nats, generators, ctx, verifier, registry, market);
            h.review_variance_calibration(std::move(msg));
        }));

    // The market-wide arrival factor: a read, a pin, its settings and its trace, all for the run.
    ORES_LOG_SEV(registrar_lg(), ores::logging::info)
        << "SUBSCRIBE: "
        << nats.make_subject(
               std::string(ores::synthetic::messaging::get_market_regime_request::nats_subject))
        << " and "
        << nats.make_subject(
               std::string(ores::synthetic::messaging::pin_market_regime_request::nats_subject))
        << " for the market regime.";
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::get_market_regime_request::nats_subject),
        queue,
        [&nats, &loop, ctx, verifier](ores::nats::message msg) {
            market_regime_handler h(nats, loop, ctx, verifier);
            h.get(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::pin_market_regime_request::nats_subject),
        queue,
        [&nats, &loop, ctx, verifier](ores::nats::message msg) {
            market_regime_handler h(nats, loop, ctx, verifier);
            h.pin(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::configure_market_request::nats_subject),
        queue,
        [&nats, &loop, ctx, verifier](ores::nats::message msg) {
            market_regime_handler h(nats, loop, ctx, verifier);
            h.configure(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::get_market_history_request::nats_subject),
        queue,
        [&nats, &loop, ctx, verifier](ores::nats::message msg) {
            market_regime_handler h(nats, loop, ctx, verifier);
            h.history(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::get_market_trace_request::nats_subject),
        queue,
        [&nats, &loop, ctx, verifier](ores::nats::message msg) {
            market_regime_handler h(nats, loop, ctx, verifier);
            h.trace(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(std::string(set_faults_request::nats_subject),
                                        queue,
                                        [&nats, faults, ctx, verifier](ores::nats::message msg) {
                                            fault_handler h(nats, faults, ctx, verifier);
                                            h.set_faults(std::move(msg));
                                        }));

    // One simulate subscription per registered kind: the subject and the
    // kind string both come from the registration, so a new kind needs no
    // edit here.
    for (const auto* k : registry.all()) {
        const std::string subject = k->simulate_subject;
        // A kind with no simulator states no subject. Subscribing to one would
        // build a subject whose last token is empty, which the client refuses
        // and which aborts registration before the service can announce ready.
        if (subject.empty())
            continue;
        const std::string kind = k->kind;
        subs.push_back(nats.queue_subscribe(
            subject, queue, [&nats, ctx, verifier, &registry, kind](ores::nats::message msg) {
                simulate_handler h(nats, ctx, verifier, registry);
                h.simulate(std::move(msg), kind);
            }));
    }

    subs.push_back(
        nats.queue_subscribe(std::string(start_feeds_under_folder_request::nats_subject),
                             queue,
                             [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
                                 ores::nats::message msg) {
                                 folder_feed_control_handler h(
                                     nats, generators, auth_nats, ctx, verifier, registry, market);
                                 h.start(std::move(msg));
                             }));

    subs.push_back(
        nats.queue_subscribe(std::string(stop_feeds_under_folder_request::nats_subject),
                             queue,
                             [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
                                 ores::nats::message msg) {
                                 folder_feed_control_handler h(
                                     nats, generators, auth_nats, ctx, verifier, registry, market);
                                 h.stop(std::move(msg));
                             }));

    // preview_shape is IR-only: there is no FX analogue, and the verb takes
    // its kind and its permission from that one registration.
    subs.push_back(nats.queue_subscribe(std::string(preview_ir_curve_shape_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier, &registry](ores::nats::message msg) {
                                            ir_curve_preview_handler h(
                                                nats, ctx, verifier, registry);
                                            h.preview_shape(std::move(msg), "ir_curve");
                                        }));

    // The mixture an engine change leaves: FX only, gated by the FX kind.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::convert_fx_mixture_request::nats_subject),
        queue,
        [&nats, ctx, verifier, &registry](ores::nats::message msg) {
            fx_mixture_conversion_handler h(nats, ctx, verifier, registry);
            h.convert(std::move(msg));
        }));

    // The children of a folder with the feeds under each and what runs, for the
    // feed overview and the feed tree. The read of any kind's feed configs opens it.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::list_feed_folders_request::nats_subject),
        queue,
        [&nats, &generators, ctx, verifier, &registry](ores::nats::message msg) {
            feed_overview_handler h(nats, generators, ctx, verifier, registry);
            h.list(std::move(msg));
        }));

    // Every latent object with its state, its values now and its checks. The read of any
    // kind's feed configs opens it, for the system tenant only.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::get_latent_market_request::nats_subject),
        queue,
        [&nats, &generators, ctx, verifier, &registry](ores::nats::message msg) {
            latent_market_handler h(nats, generators, ctx, verifier, registry);
            h.get(std::move(msg));
        }));

    // A page of the feeds in one folder, or of the feeds that match some words, for
    // the feed tree. The read of any kind's feed configs opens it.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::list_folder_feeds_request::nats_subject),
        queue,
        [&nats, &generators, ctx, verifier, &registry](ores::nats::message msg) {
            feed_overview_handler h(nats, generators, ctx, verifier, registry);
            h.list_feeds(std::move(msg));
        }));

    // Start and stop of the feeds a person picked in the feed table, or the feeds
    // its filter matches. The read of every kind's feed configs opens them, as it
    // opens the folder verbs.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::start_selected_feeds_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_selection_handler h(nats, generators, auth_nats, ctx, verifier, registry, market);
            h.start(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::stop_selected_feeds_request::nats_subject),
        queue,
        [&nats, &auth_nats, &generators, ctx, verifier, &registry, &market](
            ores::nats::message msg) {
            feed_selection_handler h(nats, generators, auth_nats, ctx, verifier, registry, market);
            h.stop(std::move(msg));
        }));

    // The simple and the advanced view of an FX feed's mixture: FX only,
    // gated by the FX kind.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::convert_fx_simple_request::nats_subject),
        queue,
        [&nats, ctx, verifier, &registry](ores::nats::message msg) {
            fx_simple_conversion_handler h(nats, ctx, verifier, registry);
            h.convert(std::move(msg));
        }));

    // The simple and the advanced view of an IR feed's parameters: IR only,
    // gated by the IR kind.
    subs.push_back(nats.queue_subscribe(
        std::string(ores::synthetic::messaging::convert_ir_parameters_request::nats_subject),
        queue,
        [&nats, ctx, verifier, &registry](ores::nats::message msg) {
            ir_parameter_conversion_handler h(nats, ctx, verifier, registry);
            h.convert(std::move(msg));
        }));

    // The provisioning steps the service owns, on their own stream and
    // consumer: the engine sends them, and each one holds a session inside the
    // tenant its command names.
    {
        auto step_subs = ores::synthetic::messaging::provisioning_step_registrar::register_handlers(
            nats, std::move(service_token));
        subs.insert(subs.end(),
                    std::make_move_iterator(step_subs.begin()),
                    std::make_move_iterator(step_subs.end()));
    }

    ORES_LOG_SEV(registrar_lg(), ores::logging::info)
        << "SUBSCRIBED " << subs.size() << " subject(s) in total.";

    return subs;
}

}
