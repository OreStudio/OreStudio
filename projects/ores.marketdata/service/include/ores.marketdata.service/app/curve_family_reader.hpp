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
#ifndef ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_READER_HPP
#define ORES_MARKETDATA_SERVICE_APP_CURVE_FAMILY_READER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/curve_publish.hpp"
#include "ores.marketdata.api/domain/ir_curve_candidate.hpp"
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid.hpp>
#include <map>
#include <optional>
#include <string>
#include <variant>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief The rows one currency's families are composed from.
 *
 * The blueprints are one party's in one currency. A member with no candidate or
 * no published set is absent from the maps rather than present and empty.
 */
struct ORES_MARKETDATA_SERVICE_EXPORT curve_family_rows final {
    std::vector<ores::refdata::domain::ir_curve_bootstrap_config> configs;
    std::map<boost::uuids::uuid, domain::ir_curve_candidate> newest_candidates;
    std::map<boost::uuids::uuid, domain::curve_publish> published_sets;
};

/**
 * @brief Reads the curve families one party holds in one currency.
 *
 * A family is the anchor and the projections that discount off it. The members
 * are ordered by the batch's own planner, over every edge a member declares, so
 * a projection whose anchor the currency does not hold is placed nowhere and
 * names that anchor as what keeps it out.
 */
class ORES_MARKETDATA_SERVICE_EXPORT curve_family_reader final {
public:
    /**
     * @brief The families, members and edges of @p rows; pure.
     */
    [[nodiscard]] static messaging::get_currency_curve_families_response
    compose(const std::string& currency_code,
            std::vector<std::string> currencies,
            const curve_family_rows& rows);

    /**
     * @brief The party whose families a read returns, or why none may be read; pure.
     *
     * The party is @p named when it is not empty, otherwise @p own. A caller that
     * sees parties reads only one of @p visible; a service sees none and names one.
     */
    [[nodiscard]] static std::variant<boost::uuids::uuid, std::string>
    party_to_read(const std::optional<boost::uuids::uuid>& own,
                  const std::vector<boost::uuids::uuid>& visible,
                  const std::string& named);

    /**
     * @brief Reads the rows of the request's party and currency, then composes them.
     */
    [[nodiscard]] static messaging::get_currency_curve_families_response
    read(const ores::database::context& ctx,
         const messaging::get_currency_curve_families_request& request);
};

}

#endif
