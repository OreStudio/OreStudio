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
#include "ores.logging/logging_configuration.hpp"
#include "ores.logging/logging_exception.hpp"
#include <boost/throw_exception.hpp>
#include <format>

namespace ores::logging {

namespace {

const std::string logging_log_enabled_arg("log-enabled");
const std::string logging_log_level_arg("log-level");
const std::string logging_log_dir_arg("log-directory");
const std::string logging_log_filename_arg("log-filename");
const std::string logging_log_include_pid_arg("log-include-pid");
const std::string logging_log_replica_index_arg("log-replica-index");
const std::string logging_log_telemetry_arg("log-telemetry");

}

boost::program_options::options_description
logging_configuration::make_options_description(const std::string& log_file) {
    using boost::program_options::value;
    using boost::program_options::options_description;

    /* File logging is opt-in. logging_options.hpp already documents an empty
     * filename as disabling it, but the option carried a non-empty default,
     * so the documented opt-out could not be reached. The caller's suggested
     * name stays in the signature until the callers are migrated; it is no
     * longer a default, so a unit that asks for nothing gets the console. */
    (void)log_file;

    options_description r("Logging");
    r.add_options()("log-enabled,e", "Generate a log file.")(
        "log-level,l",
        value<std::string>()->default_value("info"),
        "What level to use for logging. Valid values: trace, debug, info, "
        "warn, error.")("log-to-console",
                        "Accepted for compatibility: logging always goes to the console.")(
        "log-directory",
        value<std::string>()->default_value(""),
        "Where to place the log files. Only used with --log-filename.")(
        "log-filename",
        value<std::string>()->default_value(""),
        "Name of the log file. Empty, the default, disables file logging.")(
        "log-include-pid", "Include process ID in log filename (e.g., app.12345.log).")(
        "log-replica-index",
        value<int>(),
        "Replica index to embed in log filename (e.g., 0 → app.0.log).")(
        "log-telemetry",
        "Also publish every log record to the telemetry log store.");

    return r;
}

std::optional<logging_options>
logging_configuration::read_options(const boost::program_options::variables_map& vm) {

    const bool enabled(vm.count(logging_log_enabled_arg) != 0);
    if (!enabled)
        return {};

    logging_options r;
    r.filename = vm[logging_log_filename_arg].as<std::string>();
    /* The console is where logging goes, and it is not optional: systemd
     * captures a service's stdout into the journal, which is how the fleet is
     * read. A file is added only when a filename is given, so a caller that
     * asks for logging and nothing else gets the console rather than a
     * validator error. --log-to-console is still accepted and is now implied. */
    r.output_to_console = true;
    r.output_directory = vm[logging_log_dir_arg].as<std::string>();
    r.include_pid = vm.count(logging_log_include_pid_arg) != 0;
    r.telemetry = vm.count(logging_log_telemetry_arg) != 0;
    if (vm.count(logging_log_replica_index_arg))
        r.replica_index = vm[logging_log_replica_index_arg].as<int>();
    const auto s(vm[logging_log_level_arg].as<std::string>());
    try {
        to_boost_severity(s);
        r.severity = s;
    } catch (const std::exception&) {
        BOOST_THROW_EXCEPTION(logging_exception(std::format("Log level is invalid: {}!", s)));
    }

    return r;
}

}
