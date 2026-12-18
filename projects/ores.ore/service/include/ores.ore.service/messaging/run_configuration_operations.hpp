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
#ifndef ORES_ORE_SERVICE_MESSAGING_RUN_CONFIGURATION_OPERATIONS_HPP
#define ORES_ORE_SERVICE_MESSAGING_RUN_CONFIGURATION_OPERATIONS_HPP

#include "ores.marketdata.api/projection/ore_projection.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.ore.api/messaging/run_configuration_protocol.hpp"
#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include <functional>
#include <map>
#include <string>
#include <vector>

/**
 * @file run_configuration_operations.hpp
 * @brief A run's configuration, imported and exported through its owners.
 *
 * The ORE service maps ORE XML to the owners' documents and back, and reaches
 * the documents only through the owners' operations: reporting for the run
 * document and its bindings, refdata for the curve configuration and the
 * conventions, analytics for pricing engines and today's market. It never
 * touches their tables.
 */
namespace ores::ore::service::messaging {

/**
 * @brief The files of an ORE input directory, by the name the run document
 * gives each. The run document itself is ore.xml.
 */
using input_files = std::map<std::string, std::string>;

/**
 * @brief Stores a run's configuration against a report definition.
 *
 * Every file is parsed and mapped before the first write. A failure after it
 * deletes what the import had stored, then throws.
 */
ores::ore::messaging::run_configuration_import_execute_result
import_run(ores::nats::service::nats_client& owners,
           const std::string& report_definition_id,
           const std::string& name,
           const input_files& files);

/**
 * @brief Deletes what an import stored: each document through its owner, then
 * the run document, its bindings and their configuration rows through
 * reporting. Throws when an owner refuses.
 */
void undo_import(ores::nats::service::nats_client& owners,
                 const std::string& report_definition_id,
                 bool run_document_saved,
                 const std::vector<ores::ore::messaging::saved_document>& saved);

/**
 * @brief The calendar name map, as refdata holds it now.
 *
 * Read once per import or export, so a change to a calendar's ORE name, or to
 * the names ORE accepts, reaches the next document with no rebuild.
 *
 * @throws std::runtime_error when the store names no calendar for ORE, or holds
 * no calendar names, naming which.
 */
ores::ore::domain::calendar_names calendar_names_of(ores::nats::service::nats_client& owners);

/**
 * @brief Every file type the reporting service states.
 *
 * @throws std::runtime_error when the reporting service states none, because
 * then no parameter names a file and a package would be checked for nothing.
 */
std::vector<ores::reporting::domain::file_type>
file_types_of(ores::nats::service::nats_client& owners);

/**
 * @brief What a run does with each file its parameters name, as the reporting
 * file types state it.
 *
 * @throws std::runtime_error when the reporting service states no file types.
 */
ores::ore::xml::file_roles file_roles_of(ores::nats::service::nats_client& owners);

/**
 * @brief What a run needs to have its sensitivity documents written.
 *
 * No configuration supplies the sensitivity and simulation documents: they are
 * written per run from its today's market, its portfolio and the factors its
 * definition shifts.
 */
struct sensitivity_request {
    /// The names the run document gives the SensitivityAnalysis document.
    std::vector<std::string> sensitivity_files;
    /// The names the run document gives the Simulation document.
    std::vector<std::string> simulation_files;
    /// The name of the run's today's market document.
    std::string todays_market_file;
    /// The factors the definition shifts, as it states them.
    std::string targets;
    /// The currency the run reports in.
    std::string base_currency;
    /// The today's market configuration the analytic prices on.
    std::string market_configuration;
};

/**
 * @brief A report definition's ORE input, and what its sensitivity documents need.
 */
struct exported_run {
    input_files files;
    sensitivity_request sensitivity;
};

/**
 * @brief Rebuilds a report definition's ORE input from its owners.
 */
exported_run export_run(ores::nats::service::nats_client& owners,
                        const std::string& report_definition_id);

/**
 * @brief The ORE name of every curve the run's own market configuration
 * forwards an index to, keyed by the oresmd URI of the series that curve is.
 *
 * A bond names the curve it is discounted on as the market series' own URI,
 * which is ours; ORE resolves that name through the market configuration's
 * IndexForwardingCurves, and the two spell the same curve differently. The
 * mapping is read from the same two documents the run prices under -- its
 * curve configuration and its today's market -- so the export names exactly
 * the curves the run has. A curve the mapping does not hold is written as the
 * trade states it, so a run whose market forwards nothing writes what its
 * trades state.
 */
marketdata::projection::ore_projection ore_projection_of(ores::nats::service::nats_client& owners,
                                                         const std::string& report_definition_id);

}

#endif
