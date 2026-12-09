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
#ifndef ORES_TELEMETRY_MESSAGING_TELEMETRY_HANDLER_HPP
#define ORES_TELEMETRY_MESSAGING_TELEMETRY_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/authorise.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.telemetry.core/domain/telemetry_batch.hpp"
#include "ores.telemetry.core/log/skip_telemetry_guard.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include "ores.telemetry.core/messaging/nats_samples_protocol.hpp"
#include "ores.telemetry.core/messaging/service_samples_protocol.hpp"
#include "ores.telemetry.database/repository/telemetry_repository.hpp"
#include <boost/uuid/random_generator.hpp>
#include <chrono>
#include <optional>
#include <stdexcept>

namespace ores::telemetry::messaging {

namespace {
inline auto& telemetry_handler_lg() {
    static auto instance = ores::logging::make_logger("ores.telemetry.messaging.telemetry_handler");
    return instance;
}
} // namespace

using ores::service::messaging::reply;
using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::authorise;
using namespace ores::logging;

/**
 * @brief The permission the service liveness reads require.
 *
 * The seed grants it to SuperAdmin and to service roles, so the roster stays
 * an installation view a tenant administrator cannot read.
 */
inline constexpr std::string_view samples_read_permission = "telemetry::samples:read";

class telemetry_handler {
public:
    telemetry_handler(ores::nats::service::client& nats,
                      const ores::database::context& ctx,
                      std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void logs_list(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        get_telemetry_logs_response resp;
        if (auto req = decode<get_telemetry_logs_request>(msg)) {
            try {
                database::repository::telemetry_repository repo;
                resp.entries = repo.query(ctx, req->query);
                resp.total_count = repo.count(ctx, req->query);
                resp.success = true;
                ORES_LOG_SEV(telemetry_handler_lg(), debug)
                    << "Returning " << resp.entries.size()
                    << " log entries (total=" << resp.total_count << ")";
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error) << "Failed to query logs: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            resp.success = false;
            resp.message = "Failed to decode request";
        }
        reply(nats_, msg, resp);
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Counts the entries a filter selects, per time bucket and level.
     *
     * The read aggregates in the database and answers columns, never rows, so
     * a 24 hour chart never pulls the table into the service. The permission
     * is the one the log list needs: the same entries, counted rather than
     * paged.
     */
    void logs_histogram(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        get_telemetry_logs_histogram_response resp;
        if (auto req = decode<get_telemetry_logs_histogram_request>(msg)) {
            try {
                database::repository::telemetry_repository repo;
                const auto histogram = repo.histogram(ctx, req->query, req->bucket_seconds);
                resp.start_time = histogram.start;
                resp.bucket_seconds = histogram.bucket_seconds;
                resp.bucket_count = histogram.bucket_count;
                resp.error_count = histogram.error_count;
                resp.warn_count = histogram.warn_count;
                resp.info_count = histogram.info_count;
                resp.debug_count = histogram.debug_count;
                resp.other_count = histogram.other_count;
                resp.success = true;
                ORES_LOG_SEV(telemetry_handler_lg(), debug)
                    << "Returning " << resp.bucket_count << " log bucket(s)";
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to count logs per bucket: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            resp.success = false;
            resp.message = "Failed to decode request";
        }
        reply(nats_, msg, resp);
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    void nats_server_samples_list(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        get_nats_server_samples_response resp;
        if (auto req = decode<get_nats_server_samples_request>(msg)) {
            try {
                database::repository::telemetry_repository repo;
                resp.samples = repo.query_server_samples(ctx, req->query);
                resp.success = true;
                ORES_LOG_SEV(telemetry_handler_lg(), debug)
                    << "Returning " << resp.samples.size() << " NATS server samples";
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to query NATS server samples: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            resp.success = false;
            resp.message = "Failed to decode request";
        }
        reply(nats_, msg, resp);
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Receives a fire-and-forget service heartbeat and stores it.
     *
     * The message is a plain publish (no reply-to). We decode the payload,
     * stamp sampled_at with the current time, and persist via the repository.
     */
    void service_heartbeat(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto hb = decode<service_heartbeat_message>(msg);
        if (!hb) {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        service_sample sample;
        sample.sampled_at = std::chrono::system_clock::now();
        sample.service_name = hb->service_name;
        sample.instance_id = hb->instance_id;
        sample.host_id = hb->host_id;
        sample.version = hb->version;

        try {
            database::repository::telemetry_repository repo;
            repo.insert_service_sample(ctx_, sample);
            ORES_LOG_SEV(telemetry_handler_lg(), debug)
                << "Stored heartbeat: " << sample.service_name
                << " instance=" << sample.instance_id;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(telemetry_handler_lg(), error)
                << "Failed to store heartbeat for " << sample.service_name
                << " instance=" << sample.instance_id << ": " << e.what();
        }
    }

    void service_samples_list(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        if (decode<get_service_samples_request>(msg)) {
            database::repository::telemetry_repository repo;
            get_service_samples_response resp;
            try {
                resp.samples = repo.list_service_samples(ctx);
                resp.success = true;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to list service samples: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
            reply(nats_, msg, resp);
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        }
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Replies with the services roster: every expected instance and its
     * state.
     */
    void service_roster_list(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        if (decode<get_service_roster_request>(msg)) {
            database::repository::telemetry_repository repo;
            get_service_roster_response resp;
            try {
                resp.slots = repo.list_service_roster(ctx, std::chrono::system_clock::now());
                resp.success = true;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to read the services roster: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
            reply(nats_, msg, resp);
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        }
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Replies with every catalogue entry, enabled or not.
     */
    void service_catalogue(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        if (decode<get_service_catalogue_request>(msg)) {
            database::repository::telemetry_repository repo;
            get_service_catalogue_response resp;
            try {
                resp.services = repo.service_catalogue(ctx);
                resp.success = true;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to read the service catalogue: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
            reply(nats_, msg, resp);
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        }
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Replies with one catalogue entry and the rows the registry states
     * for it.
     */
    void service_details(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        if (auto req = decode<get_service_details_request>(msg)) {
            database::repository::telemetry_repository repo;
            get_service_details_response resp;
            try {
                resp.service = repo.service_details(ctx, req->service_name);
                resp.success = true;
                if (!resp.service)
                    resp.message = "No catalogue entry named " + req->service_name;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to read the catalogue entry: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
            reply(nats_, msg, resp);
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        }
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

    /**
     * @brief Receives a fire-and-forget batch of log entries and persists them.
     *
     * Published by wrapper nodes to ingest ORE engine logs. No reply is sent.
     */
    void logs_publish(ores::nats::message msg) {
        // This handler writes the store, so nothing it logs on this thread may
        // be written back into it.
        const ores::telemetry::log::skip_telemetry_guard guard;
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        if (auto req = decode<publish_log_entries_request>(msg)) {
            try {
                database::repository::telemetry_repository repo;
                domain::telemetry_batch batch;
                batch.source = domain::telemetry_source::server;
                batch.source_name = req->source_name;
                const auto recorded_at = std::chrono::system_clock::now();
                boost::uuids::random_generator rng;
                for (const auto& item : req->entries) {
                    telemetry_log_entry entry;
                    entry.id = rng();
                    entry.timestamp = std::chrono::system_clock::time_point(
                        std::chrono::milliseconds(item.timestamp_ms));
                    entry.source = domain::telemetry_source::server;
                    entry.source_name = req->source_name;
                    entry.level = item.level;
                    entry.component = item.component;
                    entry.message = item.message;
                    entry.tag = req->tag;
                    entry.recorded_at = recorded_at;
                    batch.entries.push_back(std::move(entry));
                }
                repo.create_batch(ctx_, batch);
                ORES_LOG_SEV(telemetry_handler_lg(), debug)
                    << "Stored " << batch.size() << " log entries from " << req->source_name;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to persist log batch: " << e.what();
            }
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        }
    }

    void nats_stream_samples_list(ores::nats::message msg) {
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Handling " << msg.subject;
        const auto authorised = authorise(nats_, ctx_, msg, verifier_, samples_read_permission);
        if (!authorised)
            return;
        const auto& ctx = *authorised;
        get_nats_stream_samples_response resp;
        if (auto req = decode<get_nats_stream_samples_request>(msg)) {
            try {
                database::repository::telemetry_repository repo;
                resp.samples = repo.query_stream_samples(ctx, req->query);
                resp.success = true;
                ORES_LOG_SEV(telemetry_handler_lg(), debug)
                    << "Returning " << resp.samples.size() << " NATS stream samples";
            } catch (const std::exception& e) {
                ORES_LOG_SEV(telemetry_handler_lg(), error)
                    << "Failed to query NATS stream samples: " << e.what();
                resp.success = false;
                resp.message = e.what();
            }
        } else {
            ORES_LOG_SEV(telemetry_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            resp.success = false;
            resp.message = "Failed to decode request";
        }
        reply(nats_, msg, resp);
        ORES_LOG_SEV(telemetry_handler_lg(), debug) << "Completed " << msg.subject;
    }

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

} // namespace ores::telemetry::messaging

#endif
