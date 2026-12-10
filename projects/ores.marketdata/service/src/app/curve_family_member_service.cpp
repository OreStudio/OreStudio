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
#include "ores.marketdata.service/app/curve_family_member_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.marketdata.service/app/curve_family_reader.hpp"
#include "ores.marketdata.service/app/curve_member_series.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/service/curve_family_member_writer.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <exception>
#include <utility>

namespace ores::marketdata::service::app {

namespace {

using ores::refdata::domain::ir_curve_bootstrap_config;
using ores::refdata::domain::ir_curve_bootstrap_pillar;
using ores::refdata::workflow::curve_family_member_add_request;

const ir_curve_bootstrap_config* config_named(const std::vector<ir_curve_bootstrap_config>& configs,
                                              const std::string& id) {
    const auto it = std::ranges::find_if(
        configs, [&](const auto& c) { return boost::uuids::to_string(c.id) == id; });
    return it == configs.end() ? nullptr : &*it;
}

struct member_inputs {
    std::vector<ir_curve_bootstrap_config> configs;
    std::vector<ir_curve_bootstrap_config> party_configs;
    curve_family_member_add_request request;
};

std::variant<member_inputs, std::string> read_member_inputs(const ores::database::context& ctx,
                                                            const std::string& party_id,
                                                            const std::string& anchor_config_id,
                                                            const std::string& source_config_id) {
    const auto resolved =
        curve_family_reader::party_to_read(ctx.party_id(), ctx.visible_party_ids(), party_id);
    if (const auto* why = std::get_if<std::string>(&resolved))
        return *why;
    const auto party = std::get<boost::uuids::uuid>(resolved);
    ores::refdata::repository::ir_curve_bootstrap_config_repository repo;
    auto configs = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return repo.read_latest(ctx, offset, limit);
    });
    std::erase_if(configs, [&](const auto& c) { return c.party_id != party; });
    const auto* anchor = config_named(configs, anchor_config_id);
    if (!anchor)
        return std::string("The party holds no blueprint " + anchor_config_id + " to anchor on.");
    const auto currency = anchor->currency_code;
    member_inputs out;
    out.party_configs = configs;
    std::erase_if(configs, [&](const auto& c) { return c.currency_code != currency; });
    out.configs = std::move(configs);
    out.request.party_id = boost::uuids::to_string(party);
    out.request.currency_code = currency;
    out.request.anchor_config_id = anchor_config_id;
    out.request.source_config_id = source_config_id;
    return out;
}

messaging::check_curve_family_member_response check_refusal(std::string message) {
    messaging::check_curve_family_member_response out;
    out.message = std::move(message);
    return out;
}

}

std::variant<std::vector<ir_curve_bootstrap_config>, std::string>
curve_family_member_service::catalogue_with_member(
    const std::vector<ir_curve_bootstrap_config>& configs,
    const curve_family_member_add_request& request) {
    const auto* anchor = config_named(configs, request.anchor_config_id);
    if (!anchor)
        return std::string("The party holds no blueprint " + request.anchor_config_id +
                           " to anchor on.");
    const auto* source = config_named(configs, request.source_config_id);
    if (!source)
        return std::string("The party holds no " + anchor->currency_code + " blueprint " +
                           request.source_config_id + " to copy.");
    if (source->discount_curve_config_id == anchor->id)
        return std::string("The projection " + source->name + " already discounts off " +
                           anchor->name + ".");

    auto as_checked = request;
    as_checked.config_id = request.source_config_id;
    as_checked.output_series_id = boost::uuids::to_string(source->output_series_id);
    if (as_checked.name.empty())
        as_checked.name = source->name;
    ir_curve_bootstrap_pillar placeholder;
    ir_curve_bootstrap_config member;
    try {
        member = ores::refdata::service::curve_family_member_writer::derive(
                     as_checked, *anchor, *source, {placeholder})
                     .config;
    } catch (const std::exception& e) {
        return std::string(e.what());
    }
    auto out = configs;
    std::ranges::replace_if(out, [&](const auto& c) { return c.id == source->id; }, member);
    return out;
}

messaging::curve_family_build_outcome curve_family_member_service::outcome_of(
    const curve_batch_result& batch, const std::string& source_config_id, const std::string& name) {
    messaging::curve_family_build_outcome out;
    out.name = name;
    if (batch.refusal) {
        out.state = "failed";
        out.reason = "The member would close a cycle of blueprints that discount off each other.";
        return out;
    }
    const auto it = std::ranges::find_if(batch.outcomes, [&](const auto& o) {
        return boost::uuids::to_string(o.config.id) == source_config_id;
    });
    if (it == batch.outcomes.end()) {
        out.state = "failed";
        out.reason = "The build did not reach the member.";
        return out;
    }
    switch (it->state) {
        case prepared_state::solved:
            out.state = "solved";
            break;
        case prepared_state::deferred:
            out.state = "deferred";
            break;
        case prepared_state::failed:
            out.state = "failed";
            break;
    }
    out.reason = it->reason;
    return out;
}

std::string
curve_family_member_service::name_refusal(const std::vector<ir_curve_bootstrap_config>& configs,
                                          const std::string& name) {
    if (name.empty())
        return "Name the new blueprint.";
    const auto allowed = [](unsigned char c) {
        return (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-';
    };
    if (!std::ranges::all_of(name, allowed))
        return "A blueprint name holds capital letters, digits and hyphens, not " + name + ".";
    if (std::ranges::any_of(configs, [&](const auto& c) { return c.name == name; }))
        return "The party already holds a blueprint named " + name + ".";
    return {};
}

messaging::check_curve_family_member_response
curve_family_member_service::check(const ores::database::context& ctx,
                                   const messaging::check_curve_family_member_request& request,
                                   std::chrono::system_clock::time_point as_of) {
    const auto inputs = read_member_inputs(
        ctx, request.party_id, request.anchor_config_id, request.source_config_id);
    if (const auto* why = std::get_if<std::string>(&inputs))
        return check_refusal(*why);
    const auto& read = std::get<member_inputs>(inputs);
    const auto catalogue = catalogue_with_member(read.configs, read.request);
    if (const auto* why = std::get_if<std::string>(&catalogue))
        return check_refusal(*why);
    const auto& configs = std::get<std::vector<ir_curve_bootstrap_config>>(catalogue);
    const auto* member = config_named(configs, request.source_config_id);
    const auto batch = curve_batch_service::build(ctx, configs, as_of);

    messaging::check_curve_family_member_response out;
    out.outcome = outcome_of(batch, request.source_config_id, member->name);
    out.success = true;
    return out;
}

std::variant<curve_family_member_add_request, std::string>
curve_family_member_service::prepare_add(const ores::database::context& ctx,
                                         const messaging::add_curve_family_member_request& request,
                                         const std::string& modified_by,
                                         std::chrono::system_clock::time_point as_of) {
    const auto inputs = read_member_inputs(
        ctx, request.party_id, request.anchor_config_id, request.source_config_id);
    if (const auto* why = std::get_if<std::string>(&inputs))
        return *why;
    const auto& read = std::get<member_inputs>(inputs);
    if (auto why = name_refusal(read.party_configs, request.name); !why.empty())
        return why;
    auto named = read.request;
    named.name = request.name;
    if (auto why = curve_member_series::clash(ctx, named); !why.empty())
        return why;
    const auto catalogue = catalogue_with_member(read.configs, read.request);
    if (const auto* why = std::get_if<std::string>(&catalogue))
        return *why;
    const auto batch = curve_batch_service::build(
        ctx, std::get<std::vector<ir_curve_bootstrap_config>>(catalogue), as_of);
    const auto outcome = outcome_of(batch, request.source_config_id, request.name);
    if (outcome.state != "solved")
        return "The member " + request.name + " would not build: " + outcome.reason;

    auto out = read.request;
    boost::uuids::random_generator next_id;
    out.tenant_id = boost::uuids::to_string(ctx.tenant_id().to_uuid());
    out.config_id = boost::uuids::to_string(next_id());
    out.output_series_id = boost::uuids::to_string(next_id());
    out.name = request.name;
    out.modified_by = modified_by;
    out.change_reason_code = request.change_reason_code;
    out.change_commentary = request.change_commentary;
    return out;
}

}
