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
#ifndef ORES_MARKETDATA_SERVICE_APP_SERIES_SOURCE_READER_HPP
#define ORES_MARKETDATA_SERVICE_APP_SERIES_SOURCE_READER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"

namespace ores::marketdata::service::app {

/**
 * @brief The series the last set of points of one derived series was made from.
 *
 * The sources are the ones the stored lineage of the points names, each once,
 * with the count of the points that read it. The set is the last one the
 * lineage holds, so the answer states what made the quote a person reads now.
 * The series is named by its address, and the parties the caller can see
 * decide whose lineage answers.
 * A series that arrives has no lineage and answers no source.
 *
 * @throws std::invalid_argument when the request names no series.
 */
ores::marketdata::messaging::list_series_sources_response
list_series_sources(const ores::database::context& ctx,
                    const ores::marketdata::messaging::list_series_sources_request& request);

}

#endif
