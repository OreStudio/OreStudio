/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.logging/logging_options_validator.hpp"
#include "ores.platform/process/pid.hpp"
#include <boost/core/null_deleter.hpp>
#include <boost/date_time/posix_time/posix_time.hpp>
#include <boost/log/attributes.hpp>
#include <boost/log/common.hpp>
#include <boost/log/core.hpp>
#include <boost/log/expressions.hpp>
#include <boost/log/sinks.hpp>
#include <boost/log/sources/logger.hpp>
#include <boost/log/support/date_time.hpp>
#include <boost/make_shared.hpp>
#include <atomic>
#include <optional>
#include <string_view>
#include <utility>

namespace ores::logging {

using namespace boost::log;

namespace {

auto& lg() {
    static auto instance = ores::logging::make_logger("ores.logging.lifecycle_manager");
    return instance;
}

/**
 * @brief The switch the running configuration set, as the sink installer reads it.
 */
std::atomic<bool> telemetry_logs{false};

/**
 * @brief The level the running configuration set, as the sink installer reads it.
 */
std::string configured_severity;

/**
 * @brief Builds the log filename, optionally including replica index and PID.
 *
 * Inserts replica_index (if set) and then PID (if include_pid) before the
 * file extension.  For example: "app.log" with replica_index=0 and
 * include_pid=true becomes "app.0.<pid>.log".
 */
std::string
build_filename(const std::string& filename, std::optional<int> replica_index, bool include_pid) {

    const auto dot_pos = filename.rfind('.');
    const auto base = (dot_pos != std::string::npos) ? filename.substr(0, dot_pos) : filename;
    const auto ext = (dot_pos != std::string::npos) ? filename.substr(dot_pos) : "";

    std::string result = base;
    if (replica_index)
        result += "." + std::to_string(*replica_index);
    if (include_pid)
        result += "." + std::to_string(ores::platform::process::current_pid());
    result += ext;
    return result;
}

}

boost::shared_ptr<lifecycle_manager::file_sink_type> lifecycle_manager::make_file_sink(
    std::filesystem::path path, const backend::boost_severity severity, std::string tag) {

    const std::string extension(".log");
    if (path.extension() != extension)
        path += extension;

    auto backend(boost::make_shared<sinks::text_file_backend>(
        keywords::file_name = path.string(),
        keywords::rotation_size = 300 * 1024 * 1024,
        keywords::time_based_rotation = sinks::file::rotation_at_time_point(12, 0, 0)));
    backend->auto_flush(true);

    auto sink = boost::make_shared<file_sink_type>(backend);
    const std::string severity_attr("Severity");

    if (!tag.empty()) {
        const std::string tag_attr("Tag");
        sink->set_filter(expressions::attr<backend::boost_severity>(severity_attr) >= severity &&
                         expressions::has_attr(tag_attr) &&
                         expressions::attr<std::string>(tag_attr) == tag);
    } else {
        sink->set_filter(expressions::attr<backend::boost_severity>(severity_attr) >= severity);
    }

    const std::string channel_attr("Channel");
    const std::string time_stamp_attr("TimeStamp");
    const std::string record_format("%1% [%2%] [%3%] %4%");
    const std::string time_stamp_format("%Y-%m-%d %H:%M:%S.%f");
    sink->set_formatter(expressions::format(record_format) %
                        expressions::format_date_time<boost::posix_time::ptime>(time_stamp_attr,
                                                                                time_stamp_format) %
                        expressions::attr<backend::boost_severity>(severity_attr) %
                        expressions::attr<std::string_view>(channel_attr) % expressions::smessage);
    return sink;
}

boost::shared_ptr<lifecycle_manager::console_sink_type>
lifecycle_manager::make_console_sink(const backend::boost_severity severity, std::string tag) {
    boost::shared_ptr<std::ostream> os(&std::cout, boost::null_deleter());
    auto backend(boost::make_shared<sinks::text_ostream_backend>());
    backend->add_stream(os);
    // Without this, records sit in std::cout's buffer until it fills or the
    // process exits/flushes explicitly -- under `podman logs` (or any
    // non-interactive capture) this makes console logging look like it has
    // stalled for a long time before a burst of output finally appears.
    backend->auto_flush(true);

    using sink_type = sinks::synchronous_sink<sinks::text_ostream_backend>;
    auto sink(boost::make_shared<sink_type>(backend));
    const std::string severity_attr("Severity");

    if (!tag.empty()) {
        const std::string tag_attr("Tag");
        sink->set_filter(expressions::attr<backend::boost_severity>(severity_attr) >= severity &&
                         expressions::has_attr(tag_attr) &&
                         expressions::attr<std::string>(tag_attr) == tag);
    } else {
        sink->set_filter(expressions::attr<backend::boost_severity>(severity_attr) >= severity);
    }

    const std::string channel_attr("Channel");
    const std::string time_stamp_attr("TimeStamp");
    const std::string time_stamp_format("%Y-%m-%d %H:%M:%S.%f");
    const std::string record_format("%1% [%2%] [%3%] %4%");
    sink->set_formatter(expressions::format(record_format) %
                        expressions::format_date_time<boost::posix_time::ptime>(time_stamp_attr,
                                                                                time_stamp_format) %
                        expressions::attr<backend::boost_severity>(severity_attr) %
                        expressions::attr<std::string_view>(channel_attr) % expressions::smessage);

    std::cout << "Initialised logging." << std::endl;
    return sink;
}

lifecycle_manager::lifecycle_manager(std::optional<logging_options> ocfg) {
    auto& core(*boost::log::core::get());
    if (!ocfg) {
        core.set_logging_enabled(false);
        // A configuration that disables logging still answers for the switch.
        telemetry_logs_previous_ = telemetry_logs.exchange(false);
        configured_severity_previous_ = std::exchange(configured_severity, std::string{});
        return;
    }

    const auto& cfg(*ocfg);
    logging_options_validator::validate(cfg);

    // The clock goes in before any sink and before any record: every formatter
    // names %TimeStamp%, and a record written before the attribute exists is
    // formatted without one.
    const std::string time_stamp_attr("TimeStamp");
    core.add_global_attribute(time_stamp_attr, boost::log::attributes::local_clock());

    core.set_logging_enabled(true);

    const auto sl(to_boost_severity(cfg.severity));
    if (cfg.output_to_console) {
        console_sink_ = make_console_sink(sl, cfg.tag);
        boost::log::core::get()->add_sink(console_sink_);
    }

    if (!cfg.filename.empty()) {
        const auto filename = build_filename(cfg.filename, cfg.replica_index, cfg.include_pid);
        const auto path(cfg.output_directory / filename);
        file_sink_ = make_file_sink(path, sl, cfg.tag);
        boost::log::core::get()->add_sink(file_sink_);
    }

    if (cfg.replica_index)
        ORES_LOG_SEV(lg(), ores::logging::info) << "Replica index: " << *cfg.replica_index;

    // Published last: a configuration this constructor refuses must leave the
    // process answering as it did, and a constructor that throws runs no
    // destructor to put it back.
    telemetry_logs_previous_ = telemetry_logs.exchange(cfg.telemetry);
    configured_severity_previous_ = std::exchange(configured_severity, cfg.severity);
}

lifecycle_manager::~lifecycle_manager() {
    auto core(boost::log::core::get());

    if (file_sink_)
        core->remove_sink(file_sink_);

    if (console_sink_)
        core->remove_sink(console_sink_);

    telemetry_logs.store(telemetry_logs_previous_);
    configured_severity = std::exchange(configured_severity_previous_, std::string{});
}

bool telemetry_logs_enabled() noexcept {
    return telemetry_logs.load(std::memory_order_relaxed);
}

std::string configured_log_severity() {
    return configured_severity;
}

}
