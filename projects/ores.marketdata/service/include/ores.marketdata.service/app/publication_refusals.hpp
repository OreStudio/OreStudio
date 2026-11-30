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
#ifndef ORES_MARKETDATA_SERVICE_APP_PUBLICATION_REFUSALS_HPP
#define ORES_MARKETDATA_SERVICE_APP_PUBLICATION_REFUSALS_HPP

#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/export.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief The words a raise uses when it refuses a candidate.
 *
 * A refusal is read by the person who asked, so it says two things: which
 * candidate was refused, named by its kind's own word, its subject and its
 * as-of, and which check refused it. Every kind answers through these
 * functions, so one check reads the same whichever kind refused it, and the
 * page that states the checks quotes them.
 */
struct publication_refusals final {
    /**
     * @brief The candidate as a refusal names it: "<what> of <subject> as of
     * <as-of>".
     *
     * @param what The kind's word for its candidate, such as "calibration".
     * @param subject_name The name of the subject the candidate belongs to.
     * @param as_of The instant the candidate was computed at.
     */
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string
    candidate_named(std::string_view what,
                    const std::string& subject_name,
                    std::chrono::system_clock::time_point as_of);

    /// The same, for a subject the caller already holds.
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string
    candidate_named(std::string_view what, const publication_subject& subject);

    /// The candidate belongs to a party the asker does not act for.
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string
    another_party(const std::string& candidate);

    /// No candidate exists for the subject at the as-of.
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string
    no_candidate(const std::string& candidate);

    /// The candidate failed a blocking check, which no rule may publish.
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string
    blocking_check(const std::string& candidate, const std::string& why);

    /// Another request already asks for the same candidate and is still open.
    [[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT static std::string second_open_request(
        const std::string& candidate, const std::string& request_id, const std::string& state_code);
};

}

#endif
