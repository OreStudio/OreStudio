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
#ifndef ORES_REPORTING_CORE_SERVICE_RUN_COMPARISON_SERVICE_HPP
#define ORES_REPORTING_CORE_SERVICE_RUN_COMPARISON_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.reporting.api/messaging/run_comparison_protocol.hpp"
#include "ores.reporting.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief Compares two report runs in the database.
 *
 * Both reads call the comparison functions, which run as the caller, so the
 * context's tenant and parties scope the answer as they scope a read of one run.
 */
class ORES_REPORTING_CORE_EXPORT run_comparison_service final {
public:
    explicit run_comparison_service(const ores::database::context& ctx);

    /**
     * @brief The inputs in which the two runs differ; empty when they read one
     * data body.
     */
    [[nodiscard]] std::vector<messaging::run_input_difference>
    differences(const std::string& baseline_id, const std::string& candidate_id) const;

    /**
     * @brief The comparison of the two runs at one level.
     *
     * @throws std::invalid_argument when the level is not trade, book,
     * counterparty or measure.
     */
    [[nodiscard]] std::vector<messaging::run_comparison_row> rows(const std::string& baseline_id,
                                                                  const std::string& candidate_id,
                                                                  const std::string& level,
                                                                  double tolerance,
                                                                  bool only_moved) const;

    /**
     * @brief Answers a request: resolves the pair, checks the inputs when asked,
     * and compares.
     *
     * @param completed The state id of a completed instance, which every run a
     * comparison reads must be in.
     */
    [[nodiscard]] messaging::compare_runs_response
    compare(const messaging::compare_runs_request& request,
            const boost::uuids::uuid& completed) const;

private:
    const ores::database::context& ctx_;
};

}

#endif
