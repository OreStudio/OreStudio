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
#include "ores.marketdata.service/app/curve_family_builder.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.marketdata.service/app/curve_candidate_service.hpp"
#include "ores.marketdata.service/app/curve_family_reader.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <string>
#include <utility>
#include <variant>

namespace ores::marketdata::service::app {

namespace {

std::string state_of(prepared_state state) {
    switch (state) {
        case prepared_state::solved:
            return "solved";
        case prepared_state::deferred:
            return "deferred";
        case prepared_state::failed:
            return "failed";
    }
    return "failed";
}

messaging::build_curve_family_response family_build_refusal(std::string message) {
    messaging::build_curve_family_response out;
    out.success = false;
    out.message = std::move(message);
    return out;
}

}

messaging::build_curve_family_response curve_family_builder::answer(
    const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& configs,
    const curve_batch_result& batch) {
    if (batch.refusal) {
        std::string names;
        for (const auto& id : batch.refusal->node_ids) {
            const auto it = std::ranges::find_if(
                configs, [&](const auto& c) { return boost::uuids::to_string(c.id) == id; });
            names += (names.empty() ? "" : ", ") + (it == configs.end() ? id : it->name);
        }
        const auto what = batch.refusal->kind == curve_build_refusal_kind::cycle ?
                              "discount off each other in a cycle" :
                              "include a blueprint more than once";
        return family_build_refusal("The blueprints of this currency " + std::string(what) + ": " +
                                    names + ".");
    }
    messaging::build_curve_family_response out;
    out.outcomes.reserve(batch.outcomes.size());
    for (const auto& built : batch.outcomes) {
        messaging::curve_family_build_outcome outcome;
        outcome.config_id = boost::uuids::to_string(built.config.id);
        outcome.name = built.config.name;
        outcome.state = state_of(built.state);
        outcome.reason = built.reason;
        out.outcomes.push_back(std::move(outcome));
    }
    out.success = true;
    return out;
}

messaging::build_curve_family_response
curve_family_builder::build(const ores::database::context& ctx,
                            const messaging::build_curve_family_request& request,
                            std::chrono::system_clock::time_point as_of) {
    if (request.currency_code.empty())
        return family_build_refusal("Name the currency whose curve families to build.");
    const auto resolved = curve_family_reader::party_to_read(
        ctx.party_id(), ctx.visible_party_ids(), request.party_id);
    if (const auto* why = std::get_if<std::string>(&resolved))
        return family_build_refusal(*why);
    const auto party = std::get<boost::uuids::uuid>(resolved);

    ores::refdata::repository::ir_curve_bootstrap_config_repository config_repo;
    auto configs = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return config_repo.read_latest(ctx, offset, limit);
    });
    std::erase_if(configs, [&](const auto& config) {
        return config.party_id != party || config.currency_code != request.currency_code;
    });
    if (configs.empty())
        return family_build_refusal("The party holds no curve blueprint in " +
                                    request.currency_code + ".");

    const auto batch = curve_batch_service::build(ctx, configs, as_of);
    auto out = answer(configs, batch);
    if (!out.success)
        return out;

    ores::database::repository::unit_of_work uow(ctx);
    for (const auto& built : batch.outcomes)
        curve_candidate_service::store_in(uow.ctx(), built);
    uow.commit();
    return out;
}

}
