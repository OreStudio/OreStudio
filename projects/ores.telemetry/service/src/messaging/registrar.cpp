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
#include "ores.telemetry.service/messaging/registrar.hpp"
#include "ores.telemetry.core/messaging/service_samples_protocol.hpp"
#include "telemetry_handler.hpp"

namespace ores::telemetry::service::messaging {

using namespace ores::telemetry::messaging;

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier) {
    std::vector<ores::nats::service::subscription> subs;
    constexpr auto queue = "ores.telemetry.service";

    subs.push_back(nats.queue_subscribe(std::string(get_telemetry_logs_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.logs_list(std::move(msg));
                                        }));

    subs.push_back(
        nats.queue_subscribe(std::string(get_telemetry_logs_histogram_request::nats_subject),
                             queue,
                             [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                 telemetry_handler h(nats, ctx, verifier);
                                 h.logs_histogram(std::move(msg));
                             }));

    subs.push_back(nats.queue_subscribe(std::string(get_nats_server_samples_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.nats_server_samples_list(std::move(msg));
                                        }));

    subs.push_back(nats.queue_subscribe(std::string(get_nats_stream_samples_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.nats_stream_samples_list(std::move(msg));
                                        }));

    // Heartbeat: fire-and-forget, no reply needed. We still use
    // queue_subscribe so that exactly one telemetry instance processes
    // each heartbeat even when multiple instances are running.
    subs.push_back(nats.queue_subscribe(std::string(service_heartbeat_message::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.service_heartbeat(std::move(msg));
                                        }));

    subs.push_back(nats.queue_subscribe(std::string(get_service_samples_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.service_samples_list(std::move(msg));
                                        }));

    subs.push_back(nats.queue_subscribe(std::string(get_service_roster_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.service_roster_list(std::move(msg));
                                        }));

    subs.push_back(nats.queue_subscribe(std::string(get_service_details_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.service_details(std::move(msg));
                                        }));

    subs.push_back(nats.queue_subscribe(std::string(get_service_catalogue_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.service_catalogue(std::move(msg));
                                        }));

    // Fire-and-forget log ingestion from wrapper nodes.
    subs.push_back(nats.queue_subscribe(std::string(publish_log_entries_request::nats_subject),
                                        queue,
                                        [&nats, ctx, verifier](ores::nats::message msg) mutable {
                                            telemetry_handler h(nats, ctx, verifier);
                                            h.logs_publish(std::move(msg));
                                        }));

    return subs;
}

} // namespace ores::telemetry::service::messaging
