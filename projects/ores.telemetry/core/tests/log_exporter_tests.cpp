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
#include "ores.logging/lifecycle_manager.hpp"
#include "ores.logging/logger.hpp"
#include "ores.logging/logging_options.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.telemetry.core/log/log_exporter.hpp"
#include "ores.telemetry.core/log/log_sink.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include <boost/log/core.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstddef>
#include <filesystem>
#include <future>
#include <mutex>
#include <span>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using namespace ores::telemetry;
using namespace std::chrono_literals;

/**
 * @brief The batches an exporter handed to the transport, in the order it did.
 */
class transport final {
public:
    log::log_exporter::publish_fn publish_fn() {
        return [this](std::span<const std::byte> payload) {
            {
                std::lock_guard const lk(mu_);
                payloads_.emplace_back(payload.begin(), payload.end());
            }
            try {
                arrived_.set_value();
            } catch (const std::future_error&) {
                // Only the first batch is awaited; later ones are counted.
            }
        };
    }

    std::size_t batches() const {
        std::lock_guard const lk(mu_);
        return payloads_.size();
    }

    messaging::publish_log_entries_request batch(std::size_t index) const {
        std::vector<std::byte> payload;
        {
            std::lock_guard const lk(mu_);
            payload = payloads_.at(index);
        }
        const auto decoded =
            ores::nats::default_wire_codec().decode<messaging::publish_log_entries_request>(
                payload);
        REQUIRE(decoded.has_value());
        return *decoded;
    }

    bool await_first_batch() {
        return arrived_.get_future().wait_for(5s) == std::future_status::ready;
    }

private:
    mutable std::mutex mu_;
    std::vector<std::vector<std::byte>> payloads_;
    std::promise<void> arrived_;
};

domain::log_record record(std::string body,
                          const domain::severity_level severity = domain::severity_level::info,
                          std::string logger = "ores.iam.service") {
    domain::log_record rec;
    rec.timestamp = std::chrono::system_clock::time_point(1'700'000'000'123ms);
    rec.severity = severity;
    rec.body = std::move(body);
    rec.logger_name = std::move(logger);
    return rec;
}

log::log_export_options options(const std::size_t capacity,
                                const std::size_t batch,
                                const std::chrono::milliseconds interval) {
    log::log_export_options opts;
    opts.queue_capacity = capacity;
    opts.batch_size = batch;
    opts.flush_interval = interval;
    return opts;
}

/**
 * @brief Restores the log core's switch when the guard leaves its scope.
 */
class logging_switch_guard final {
public:
    logging_switch_guard(boost::log::core& core, const bool enabled)
        : core_(core)
        , previous_(core.get_logging_enabled()) {
        core_.set_logging_enabled(enabled);
    }

    ~logging_switch_guard() {
        core_.set_logging_enabled(previous_);
    }

    logging_switch_guard(const logging_switch_guard&) = delete;
    logging_switch_guard& operator=(const logging_switch_guard&) = delete;

private:
    boost::log::core& core_;
    bool previous_;
};

}

TEST_CASE("log_exporter_holds_a_partial_batch_until_the_stop", "[log_exporter]") {
    transport transport;
    log::log_exporter exporter(transport.publish_fn(), "ores.iam.service", options(100, 100, 60s));

    exporter.append(record("first"));
    exporter.append(record("second"));
    exporter.append(record("third"));

    REQUIRE(transport.batches() == 0);

    exporter.stop_and_flush();

    REQUIRE(transport.batches() == 1);

    const auto batch = transport.batch(0);
    REQUIRE(batch.source_name == "ores.iam.service");
    REQUIRE(batch.entries.size() == 3);
    REQUIRE(batch.entries[0].message == "first");
    REQUIRE(batch.entries[1].message == "second");
    REQUIRE(batch.entries[2].message == "third");
    REQUIRE(batch.entries[0].component == "ores.iam.service");
    REQUIRE(batch.entries[0].level == "info");
    REQUIRE(batch.entries[0].timestamp_ms == 1'700'000'000'123);
}

TEST_CASE("log_exporter_publishes_a_full_batch_without_waiting", "[log_exporter]") {
    transport transport;
    log::log_exporter exporter(transport.publish_fn(), "ores.iam.service", options(100, 2, 60s));

    exporter.append(record("first"));
    exporter.append(record("second"));

    REQUIRE(transport.await_first_batch());

    exporter.stop_and_flush();

    REQUIRE(transport.batches() == 1);
    REQUIRE(transport.batch(0).entries.size() == 2);
}

TEST_CASE("log_exporter_files_a_fatal_as_an_error", "[log_exporter]") {
    transport transport;
    log::log_exporter exporter(transport.publish_fn(), "ores.iam.service", options(100, 100, 60s));

    exporter.append(record("a", domain::severity_level::fatal));
    exporter.append(record("b", domain::severity_level::warn));
    exporter.append(record("c", domain::severity_level::trace));
    exporter.stop_and_flush();

    const auto batch = transport.batch(0);
    REQUIRE(batch.entries[0].level == "error");
    REQUIRE(batch.entries[1].level == "warn");
    REQUIRE(batch.entries[2].level == "trace");
}

TEST_CASE("log_exporter_drops_what_the_queue_cannot_hold", "[log_exporter]") {
    transport transport;
    log::log_exporter exporter(transport.publish_fn(), "ores.iam.service", options(2, 100, 1h));

    for (int i = 0; i < 5; ++i)
        exporter.append(record("record " + std::to_string(i)));

    exporter.stop_and_flush();

    REQUIRE(transport.batches() == 1);
    REQUIRE(transport.batch(0).entries.size() == 2);
    REQUIRE(exporter.records_dropped() == 3);
}

TEST_CASE("log_exporter_survives_a_transport_that_throws", "[log_exporter]") {
    log::log_exporter exporter(
        [](std::span<const std::byte>) { throw std::runtime_error("the store is down"); },
        "ores.iam.service",
        options(100, 1, 60s));

    exporter.append(record("first"));
    exporter.stop_and_flush();

    // A store that cannot be reached costs the records, never the process.
    REQUIRE(exporter.records_dropped() == 0);
}

TEST_CASE("log_exporter_stops_once_however_often_it_is_asked", "[log_exporter]") {
    transport transport;
    log::log_exporter exporter(transport.publish_fn(), "ores.iam.service", options(100, 100, 60s));

    exporter.append(record("first"));
    exporter.stop_and_flush();
    exporter.stop_and_flush();

    REQUIRE(transport.batches() == 1);
}

TEST_CASE("a_process_that_did_not_ask_for_telemetry_logs_exports_nothing", "[log_sink]") {
    REQUIRE_FALSE(log::exports_logs("ores.iam.service"));
    REQUIRE_FALSE(log::exports_logs("ores.telemetry.service"));
}

TEST_CASE("the_telemetry_service_never_exports_while_the_others_do", "[log_sink]") {
    ores::logging::logging_options opts;
    opts.severity = "info";
    opts.output_to_console = false;
    opts.output_directory = std::filesystem::temp_directory_path();
    opts.filename = "ores.telemetry.core.switch.log";
    opts.telemetry = true;

    const ores::logging::lifecycle_manager manager(opts);

    REQUIRE(log::exports_logs("ores.iam.service"));
    REQUIRE(log::exports_logs("ores.inbox.service"));
    REQUIRE_FALSE(log::exports_logs("ores.telemetry.service"));
}

TEST_CASE("the_switch_goes_back_to_off_when_the_configuration_ends", "[log_sink]") {
    {
        ores::logging::logging_options opts;
        opts.severity = "info";
        opts.output_directory = std::filesystem::temp_directory_path();
        opts.filename = "ores.telemetry.core.switch.log";
        opts.telemetry = true;

        const ores::logging::lifecycle_manager manager(opts);
        REQUIRE(log::exports_logs("ores.iam.service"));
    }

    REQUIRE_FALSE(log::exports_logs("ores.iam.service"));
}

TEST_CASE("a_sink_with_a_threshold_drops_the_levels_below_it", "[log_sink]") {
    std::vector<std::string> delivered;
    std::mutex mu;

    // The listener disables logging for the run when ORES_TEST_LOG_ENABLED is
    // unset, and a case that installs its own lifecycle manager leaves the core
    // enabled. This case has to see records whatever order it runs in, so it
    // states the switch and puts it back when its scope ends.
    auto& core(*boost::log::core::get());
    logging_switch_guard const logging_switch(core, true);

    auto resource(
        std::make_shared<domain::resource>(domain::resource::from_environment("ores.test", "")));
    auto sink = log::make_telemetry_sink(
        resource,
        [&delivered, &mu](domain::log_record rec) {
            std::lock_guard const lk(mu);
            delivered.push_back(rec.body);
        },
        "info");

    boost::log::core::get()->add_sink(sink);

    auto lg = ores::logging::make_logger("ores.telemetry.core.threshold");
    ORES_LOG_SEV(lg, debug) << "a debug line";
    ORES_LOG_SEV(lg, info) << "an info line";

    core.remove_sink(sink);
    sink->flush();
    sink->stop();

    // The level filter belongs to the sink, so a sink that states none keeps the
    // trace and debug lines the file was told to drop.
    REQUIRE(delivered == std::vector<std::string>{"an info line"});
}
