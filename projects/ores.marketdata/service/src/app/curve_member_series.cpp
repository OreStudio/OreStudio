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
#include "ores.marketdata.service/app/curve_member_series.hpp"
#include "ores.marketdata.api/datum/curve_series.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include <boost/uuid/string_generator.hpp>
#include <stdexcept>

namespace ores::marketdata::service::app {

domain::market_series
curve_member_series::make(const refdata::workflow::curve_family_member_add_request& request) {
    const auto uri = datum::curve_series_uri(
        request.currency_code, datum::instrument_type::discount, request.name);
    if (!uri)
        throw std::invalid_argument("The member " + request.name +
                                    " has no series address: " + uri.error());
    const boost::uuids::string_generator id_of;
    domain::market_series series;
    if (!request.output_series_id.empty())
        series.id = id_of(request.output_series_id);
    series.party_id = id_of(request.party_id);
    series.oresmd_uri = *uri;
    series.provider_code = "ore";
    series.series_subclass = "yield";
    series.probability_measure = "physical";
    series.modified_by = request.modified_by;
    series.change_reason_code = request.change_reason_code;
    series.change_commentary = "Output of the curve family member " + request.name;
    return series;
}

std::string
curve_member_series::clash(const ores::database::context& ctx,
                           const refdata::workflow::curve_family_member_add_request& request) {
    const auto wanted = make(request);
    repository::market_series_repository repo;
    for (const auto& held : repo.read_latest_by_uri(ctx, wanted.oresmd_uri))
        if (held.party_id == wanted.party_id && held.provider_code == wanted.provider_code &&
            held.id != wanted.id)
            return "A series of the party already sits at the address of " + request.name +
                   ", so no new member can take that name.";
    return {};
}

void curve_member_series::write(const ores::database::context& ctx,
                                const refdata::workflow::curve_family_member_add_request& request) {
    repository::market_series_repository repo;
    if (!repo.read_latest(ctx, request.output_series_id).empty())
        return;
    if (auto why = clash(ctx, request); !why.empty())
        throw std::runtime_error(why);
    repo.write(ctx, make(request));
}

}
