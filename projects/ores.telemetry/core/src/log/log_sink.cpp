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
#include "ores.telemetry.core/log/log_sink.hpp"
#include "ores.logging/lifecycle_manager.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include <boost/log/core.hpp>
#include <memory>
#include <utility>

namespace ores::telemetry::log {

namespace {

/**
 * @brief The service that writes the store, and must never read from it.
 */
constexpr std::string_view telemetry_service_name = "ores.telemetry.service";

}

log_sink::log_sink(std::unique_ptr<log_exporter> exporter, boost::shared_ptr<telemetry_sink> sink)
    : exporter_(std::move(exporter))
    , sink_(std::move(sink)) {}

log_sink::log_sink(log_sink&&) noexcept = default;
log_sink& log_sink::operator=(log_sink&&) noexcept = default;

log_sink::~log_sink() {
    stop_and_flush();
}

void log_sink::stop_and_flush() {
    if (sink_) {
        boost::log::core::get()->remove_sink(sink_);
        sink_->flush();
        sink_->stop();
        sink_.reset();
    }

    if (exporter_)
        exporter_->stop_and_flush();
}

bool exports_logs(std::string_view service_name) {
    if (!ores::logging::telemetry_logs_enabled())
        return false;

    return service_name != telemetry_service_name;
}

std::optional<log_sink> install_log_sink(ores::nats::service::client& nats,
                                         std::string_view service_name) {
    if (!exports_logs(service_name))
        return std::nullopt;

    auto resource(std::make_shared<domain::resource>(
        domain::resource::from_environment(service_name, std::string_view{})));

    auto exporter(std::make_unique<log_exporter>(
        [&nats](std::span<const std::byte> payload) {
            nats.publish(messaging::publish_log_entries_request::nats_subject, payload);
        },
        std::string(service_name)));

    auto sink(make_telemetry_sink(
        resource,
        [handler = exporter.get()](domain::log_record rec) { handler->append(std::move(rec)); },
        ores::logging::configured_log_severity()));
    boost::log::core::get()->add_sink(sink);

    return log_sink(std::move(exporter), std::move(sink));
}

}
