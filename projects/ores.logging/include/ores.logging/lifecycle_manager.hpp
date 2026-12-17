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
#ifndef ORES_LOGGING_LIFECYCLE_MANAGER_HPP
#define ORES_LOGGING_LIFECYCLE_MANAGER_HPP

#include "ores.logging/boost_severity.hpp"
#include "ores.logging/export.hpp"
#include "ores.logging/logging_options.hpp"
#include <boost/log/sinks.hpp>
#include <boost/shared_ptr.hpp>
#include <filesystem>
#include <optional>

namespace ores::logging {

/**
 * @brief Whether this process asked for its log records in the telemetry store.
 *
 * The answer travels with the logging configuration: the manager is built from
 * the options and so knows the switch. The one piece of code that installs the
 * telemetry sink asks this rather than being handed a flag at every call site,
 * which is what makes exporting a property of running a service instead of a
 * line each service has to remember.
 *
 * A process with no manager alive answers false.
 */
[[nodiscard]] ORES_LOGGING_EXPORT bool telemetry_logs_enabled() noexcept;

/**
 * @brief The level this process asked to log at, as the options name it.
 *
 * The level filter is set on each sink rather than on the log core, so a sink
 * added later carries no threshold of its own. It asks for this one instead:
 * the store holds what the operator asked the service to log, not the trace
 * lines the file sink was told to drop. Empty when no manager is alive.
 */
[[nodiscard]] ORES_LOGGING_EXPORT std::string configured_log_severity();

/**
 * @brief Manages the starting and stopping of logging for an application.
 *
 * This class handles the lifecycle of console and file logging sinks.
 * For telemetry sink support (OTLP log correlation), use the extended
 * lifecycle_manager in ores.telemetry.
 *
 * @note This class uses boost::shared_ptr because Boost.Log does not
 * accept std::shared_ptr.
 */
class ORES_LOGGING_EXPORT lifecycle_manager {
protected:
    using file_sink_type =
        boost::log::sinks::synchronous_sink<boost::log::sinks::text_file_backend>;
    using console_sink_type =
        boost::log::sinks::synchronous_sink<boost::log::sinks::text_ostream_backend>;

public:
    lifecycle_manager(lifecycle_manager&&) = delete;
    lifecycle_manager& operator=(const lifecycle_manager&) = delete;

protected:
    /**
     * @brief Creates a boost log file sink.
     */
    static boost::shared_ptr<file_sink_type>
    make_file_sink(std::filesystem::path path, backend::boost_severity severity, std::string tag);

    /**
     * @brief Creates a boost log console sink.
     */
    static boost::shared_ptr<console_sink_type> make_console_sink(backend::boost_severity severity,
                                                                  std::string tag);

public:
    /**
     * @brief Initialise logging for the entire application.
     *
     * If no configuration is supplied, logging is disabled.
     *
     * @note Must be done in a thread-safe context.
     */
    explicit lifecycle_manager(std::optional<logging_options> ocfg);

    /**
     * @brief Shutdown logging for the entire application.
     *
     * Should be done in a thread-safe context.
     */
    virtual ~lifecycle_manager();

protected:
    boost::shared_ptr<file_sink_type> file_sink_;
    boost::shared_ptr<console_sink_type> console_sink_;

private:
    /**
     * @brief The answer that was in force before this manager was built.
     *
     * Restored on destruction, so a test suite that builds one manager after
     * another leaves the process as it found it.
     */
    bool telemetry_logs_previous_ = false;

    /**
     * @brief The level that was in force before this manager was built.
     */
    std::string configured_severity_previous_;
};

}

#endif
