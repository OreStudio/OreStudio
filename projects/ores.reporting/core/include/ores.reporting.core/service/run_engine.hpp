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
#ifndef ORES_REPORTING_SERVICE_RUN_ENGINE_HPP
#define ORES_REPORTING_SERVICE_RUN_ENGINE_HPP

#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <expected>
#include <string>

namespace ores::reporting::domain {
struct report_definition;
}

namespace ores::reporting::service {

/**
 * @brief The app version a run executes, as the compute service resolved it.
 *
 * A run resolves this once, when it is admitted, and records it: the instance
 * names the version, the cut states its engine and wrapper, and the compute step
 * submits it.
 */
struct run_engine final {
    boost::uuids::uuid app_version_id;
    std::string engine_version;
    std::string wrapper_version;
    /** @brief What chose it: run_pin, definition_pin, tenant_default or platform_default. */
    std::string source;
    /** @brief What the run prices on: cpu, gpu_double or gpu_single. */
    std::string device;
};

/**
 * @brief Asks the compute service which app version a run executes.
 *
 * @param session the reporting service's session entered into the run's tenant,
 *        so the tenant's own defaults are read whoever triggered the run.
 * @param run_pin the version the trigger pins, empty for none.
 * @param run_device the device the trigger states, empty for none. The report's own
 *        device comes next, and then the setting of the report's party.
 * @param def the report, which may pin a version and may name the app whose
 *        default a run that pins nothing takes.
 * @return the version, or the sentence that says why none was chosen.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT std::expected<run_engine, std::string>
resolve_run_engine(ores::nats::service::nats_client session,
                   const std::string& run_pin,
                   const std::string& run_device,
                   const ores::reporting::domain::report_definition& def);

}

#endif
