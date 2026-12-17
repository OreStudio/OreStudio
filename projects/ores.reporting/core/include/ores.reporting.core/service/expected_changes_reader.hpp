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
#ifndef ORES_REPORTING_CORE_SERVICE_EXPECTED_CHANGES_READER_HPP
#define ORES_REPORTING_CORE_SERVICE_EXPECTED_CHANGES_READER_HPP

#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <string>

namespace ores::reporting::service {

/**
 * @brief The changes an app version is expected to make to a run's figures, as
 * the JSON array the classification function takes.
 *
 * The expected changes are compute's rows, so they are read through compute's
 * operation and never from its tables. The session reads them as its holder:
 * the reporting service's own session reads the platform's rows of the system
 * tenant.
 *
 * @throws std::runtime_error when compute refuses or answers a reply this
 * service cannot read, so a comparison is never sorted against a list that was
 * only partly read.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT std::string
read_expected_changes_json(ores::nats::service::nats_client session,
                           const boost::uuids::uuid& app_version_id);

}

#endif
