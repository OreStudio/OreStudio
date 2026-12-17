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
#include "ores.refdata.core/service/curve_family_member_writer.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_pillar_repository.hpp"
#include <boost/uuid/name_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <iterator>
#include <stdexcept>
#include <string>

namespace ores::refdata::service {

namespace {

const boost::uuids::uuid member_pillar_namespace =
    boost::uuids::string_generator{}("6b1f8a52-3c1e-4f0a-9a0d-2f6e7c4b9d31");

domain::ir_curve_bootstrap_config
read_config(const ores::database::context& ctx, const std::string& id, const std::string& what) {
    repository::ir_curve_bootstrap_config_repository repo;
    auto rows = repo.read_latest(ctx, id);
    if (rows.empty())
        throw std::invalid_argument("The " + what + " blueprint " + id + " does not exist.");
    return rows.front();
}

}

curve_family_member curve_family_member_writer::derive(
    const workflow::curve_family_member_add_request& request,
    const domain::ir_curve_bootstrap_config& anchor,
    const domain::ir_curve_bootstrap_config& source,
    const std::vector<domain::ir_curve_bootstrap_pillar>& source_pillars) {
    if (anchor.curve_family_role != "FUNDING")
        throw std::invalid_argument(
            "The anchor " + anchor.name +
            " is a projection; a member discounts off a funding blueprint.");
    if (source.curve_family_role != "PROJECTION")
        throw std::invalid_argument("The source " + source.name +
                                    " is an anchor; a member is copied from a projection.");
    if (source.party_id != anchor.party_id)
        throw std::invalid_argument("The source " + source.name + " and the anchor " + anchor.name +
                                    " belong to different parties.");
    if (source.currency_code != anchor.currency_code)
        throw std::invalid_argument("The source " + source.name + " is in " + source.currency_code +
                                    " and the anchor " + anchor.name + " in " +
                                    anchor.currency_code + ".");
    if (source_pillars.empty())
        throw std::invalid_argument("The source " + source.name + " holds no pillars.");

    const boost::uuids::string_generator id_of;
    curve_family_member out;
    out.config = source;
    out.config.version = 0;
    out.config.id = id_of(request.config_id);
    out.config.output_series_id = id_of(request.output_series_id);
    out.config.party_id = anchor.party_id;
    out.config.name = request.name;
    out.config.funding_basis_code = anchor.funding_basis_code;
    out.config.discount_curve_config_id = anchor.id;
    out.config.modified_by = request.modified_by;
    out.config.change_reason_code = request.change_reason_code;
    out.config.change_commentary = request.change_commentary;

    const boost::uuids::name_generator_sha1 pillar_id(member_pillar_namespace);
    out.pillars.reserve(source_pillars.size());
    for (const auto& p : source_pillars) {
        auto pillar = p;
        pillar.version = 0;
        pillar.id = pillar_id(request.config_id + ":" + std::to_string(p.sequence_index));
        pillar.bootstrap_config_id = out.config.id;
        pillar.party_id = anchor.party_id;
        pillar.modified_by = request.modified_by;
        pillar.change_reason_code = request.change_reason_code;
        pillar.change_commentary = request.change_commentary;
        out.pillars.push_back(std::move(pillar));
    }
    std::ranges::sort(out.pillars, {}, &domain::ir_curve_bootstrap_pillar::sequence_index);
    return out;
}

void curve_family_member_writer::write(const ores::database::context& ctx,
                                       const workflow::curve_family_member_add_request& request) {
    repository::ir_curve_bootstrap_config_repository config_repo;
    if (!config_repo.read_latest(ctx, request.config_id).empty())
        return;

    const auto anchor = read_config(ctx, request.anchor_config_id, "anchor");
    const auto source = read_config(ctx, request.source_config_id, "source");
    repository::ir_curve_bootstrap_pillar_repository pillar_repo;
    messaging::ir_curve_bootstrap_pillars_filter filter;
    filter.bootstrap_config_id = source.id;
    std::vector<domain::ir_curve_bootstrap_pillar> source_pillars;
    constexpr std::uint32_t page = 500;
    for (std::uint32_t offset = 0;; offset += page) {
        auto rows = pillar_repo.read_latest(ctx, offset, page, {}, filter);
        const auto count = rows.size();
        std::ranges::move(rows, std::back_inserter(source_pillars));
        if (count < page)
            break;
    }
    const auto member = derive(request, anchor, source, source_pillars);

    ores::database::repository::unit_of_work uow(ctx);
    config_repo.write(uow.ctx(), member.config);
    pillar_repo.write(uow.ctx(), member.pillars);
    uow.commit();
}

}
