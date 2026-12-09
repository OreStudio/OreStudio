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
#include "ores.marketdata.service/app/curve_family_reader.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/ir_curve_candidate_repository.hpp"
#include "ores.marketdata.core/service/curve_build_planner.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <set>
#include <stdexcept>
#include <utility>

namespace ores::marketdata::service::app {

namespace {

using ores::refdata::domain::ir_curve_bootstrap_config;

bool is_anchor(const ir_curve_bootstrap_config& config) {
    return !config.discount_curve_config_id;
}

std::string text_of(const boost::uuids::uuid& id) {
    return boost::uuids::to_string(id);
}

messaging::get_currency_curve_families_response refusal(std::string message) {
    messaging::get_currency_curve_families_response out;
    out.success = false;
    out.message = std::move(message);
    return out;
}

}

messaging::get_currency_curve_families_response
curve_family_reader::compose(const std::string& currency_code,
                             std::vector<std::string> currencies,
                             const curve_family_rows& rows) {
    messaging::get_currency_curve_families_response out;
    out.currency_code = currency_code;
    out.currencies = std::move(currencies);

    std::map<std::string, const ir_curve_bootstrap_config*> by_id;
    for (const auto& config : rows.configs)
        by_id.emplace(text_of(config.id), &config);

    // Every edge a member declares, its anchor included when the currency does
    // not hold it, so the plan names the missing anchor as the reason.
    std::vector<curve_build_node> nodes;
    nodes.reserve(rows.configs.size());
    for (const auto& config : rows.configs) {
        curve_build_node node;
        node.id = text_of(config.id);
        if (config.discount_curve_config_id) {
            node.inputs.push_back(text_of(*config.discount_curve_config_id));
            out.edges.push_back({.config_id = node.id, .input_config_id = node.inputs.front()});
        }
        nodes.push_back(std::move(node));
    }

    const auto planned = plan_curve_builds(nodes);
    if (!planned)
        return refusal(planned.error().kind == curve_build_refusal_kind::cycle ?
                           "The blueprints of " + currency_code +
                               " discount off each other in a cycle." :
                           "A blueprint of " + currency_code + " is named twice.");

    const auto name_of = [&](const std::string& id) {
        const auto found = by_id.find(id);
        return found == by_id.end() ? id : found->second->name;
    };
    const auto by_name = [&](const std::string& left, const std::string& right) {
        return name_of(left) < name_of(right);
    };

    const auto member_of = [&](const ir_curve_bootstrap_config& config) {
        messaging::curve_family_member member;
        member.config_id = text_of(config.id);
        member.name = config.name;
        member.curve_family_role = config.curve_family_role;
        member.funding_basis_code = config.funding_basis_code;
        member.index_tenor = config.index_tenor;
        if (config.discount_curve_config_id)
            member.discount_config_id = text_of(*config.discount_curve_config_id);
        member.output_series_id = text_of(config.output_series_id);
        if (const auto c = rows.newest_candidates.find(config.id);
            c != rows.newest_candidates.end()) {
            member.candidate_as_of = c->second.as_of;
            member.candidate_failure = c->second.failure_reason;
        }
        if (const auto p = rows.published_sets.find(config.id); p != rows.published_sets.end()) {
            member.published_as_of = p->second.as_of;
            member.published_at = p->second.published_at;
        }
        return member;
    };

    for (std::uint32_t level = 0; level < planned->levels.size(); ++level) {
        auto ids = planned->levels[level];
        std::ranges::sort(ids, by_name);
        for (const auto& id : ids) {
            auto member = member_of(*by_id.at(id));
            member.level = level;
            out.members.push_back(std::move(member));
        }
    }
    auto blocked = planned->unbuildable;
    std::ranges::sort(blocked, by_name, &curve_build_edge::node_id);
    for (const auto& edge : blocked) {
        auto member = member_of(*by_id.at(edge.node_id));
        member.blocked_by = name_of(edge.input_id);
        out.members.push_back(std::move(member));
    }

    for (const auto& config : rows.configs) {
        if (!is_anchor(config))
            continue;
        messaging::curve_family family;
        family.funding_basis_code = config.funding_basis_code;
        family.anchor_config_id = text_of(config.id);
        family.anchor_name = config.name;
        family.member_count = 1 + static_cast<std::uint32_t>(std::ranges::count_if(
                                      rows.configs, [&](const ir_curve_bootstrap_config& other) {
                                          return other.discount_curve_config_id == config.id;
                                      }));
        out.families.push_back(std::move(family));
    }
    std::ranges::sort(out.families, {}, &messaging::curve_family::funding_basis_code);

    out.success = true;
    return out;
}

std::variant<boost::uuids::uuid, std::string>
curve_family_reader::party_to_read(const std::optional<boost::uuids::uuid>& own,
                                   const std::vector<boost::uuids::uuid>& visible,
                                   const std::string& named) {
    std::optional<boost::uuids::uuid> party = own;
    if (!named.empty()) {
        try {
            party = boost::uuids::string_generator{}(named);
        } catch (const std::exception&) {
            return "'" + named + "' is not a party id.";
        }
    }
    if (!party || party->is_nil())
        return std::string("Name the party whose curve families to read.");
    if (!visible.empty() && std::ranges::find(visible, *party) == visible.end())
        return std::string("This session cannot read the curve families of that party.");
    return *party;
}

messaging::get_currency_curve_families_response
curve_family_reader::read(const ores::database::context& ctx,
                          const messaging::get_currency_curve_families_request& request) {
    const auto resolved = party_to_read(ctx.party_id(), ctx.visible_party_ids(), request.party_id);
    if (const auto* why = std::get_if<std::string>(&resolved))
        return refusal(*why);
    const auto party = std::get<boost::uuids::uuid>(resolved);

    ores::refdata::repository::ir_curve_bootstrap_config_repository config_repo;
    auto configs = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return config_repo.read_latest(ctx, offset, limit);
    });
    std::erase_if(configs, [&](const auto& config) { return config.party_id != party; });

    std::set<std::string> held;
    for (const auto& config : configs)
        held.insert(config.currency_code);
    std::vector<std::string> currencies(held.begin(), held.end());

    curve_family_rows rows;
    if (request.currency_code.empty())
        return compose(request.currency_code, std::move(currencies), rows);

    std::erase_if(
        configs, [&](const auto& config) { return config.currency_code != request.currency_code; });

    repository::ir_curve_candidate_repository candidate_repo;
    repository::curve_publish_repository publish_repo;
    const auto now = std::chrono::system_clock::now();
    for (const auto& config : configs) {
        messaging::ir_curve_candidates_filter filter;
        filter.bootstrap_config_id = config.id;
        const auto newest =
            candidate_repo.read_latest(ctx, 0, 1, {.field = "as_of", .descending = true}, filter);
        if (!newest.empty())
            rows.newest_candidates.emplace(config.id, newest.front());

        if (auto set = published_curve_set::select(
                publish_repo.read_applied_for_series(ctx, config.output_series_id), now))
            rows.published_sets.emplace(config.id, std::move(*set));
    }
    rows.configs = std::move(configs);
    return compose(request.currency_code, std::move(currencies), rows);
}

}
