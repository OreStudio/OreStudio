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
#include "ores.ore.core/domain/conventions_package.hpp"
#include "conventions_family_pack.hpp"
#include "conventions_family_units.hpp"
#include "ores.logging/logger.hpp"
#include "ores.ore.core/xml/record.hpp"
#include "ores.refdata.api/domain/convention_family_registry.hpp"
#include "ores.utility/codec/json_document.hpp"
#include <algorithm>
#include <format>
#include <iterator>
#include <span>
#include <stdexcept>
#include <string_view>
#include <vector>

namespace ores::ore::domain {

namespace {

auto& conventions_package_lg() {
    static auto instance = ores::logging::make_logger("ores.ore.domain.conventions_package");
    return instance;
}

}

namespace conventions_family {

void refuse_convention(std::string_view family,
                       const xml::record_reader& row,
                       const calendar_refused& refusal) {
    ORES_LOG_SEV(conventions_package_lg(), ores::logging::warn)
        << "Left the " << family << " convention " << row.text("Id").value_or("(no id)")
        << " out of the conventions import: " << refusal.what();
}

void refuse_export(std::string_view family, std::string_view id, const calendar_refused& refusal) {
    ORES_LOG_SEV(conventions_package_lg(), ores::logging::warn)
        << "Left the " << family << " convention " << id
        << " out of the conventions export: " << refusal.what();
}

namespace {

/// The id a family's payload states. Every family that is a document element of
/// its own keys its rows by an id, so a refusal can name the convention before
/// the payload is decoded into its own type.
std::string payload_id(const std::string& payload) {
    const auto document = ores::utility::codec::json_document::parse(payload);
    if (!document)
        return "(no id)";
    const auto id = document->root().member("id").text();
    return id ? std::string(*id) : "(no id)";
}

}

/// Every family that is a document element of its own.
constexpr family_codec family_codecs[] = {
    {"average_ois", &pack_average_ois, &join_average_ois},
    {"bma_basis_swap", &pack_bma_basis_swap, &join_bma_basis_swap},
    {"bond_yield", &pack_bond_yield, &join_bond_yield},
    {"cds", &pack_cds, &join_cds},
    {"cms_spread_option", &pack_cms_spread_option, &join_cms_spread_option},
    {"commodity_forward", &pack_commodity_forward, &join_commodity_forward},
    {"deposit", &pack_deposit, &join_deposit},
    {"fra", &pack_fra, &join_fra},
    {"future", &pack_future, &join_future},
    {"fx_option", &pack_fx_option, &join_fx_option},
    {"inflation_swap", &pack_inflation_swap, &join_inflation_swap},
    {"intraday_power_load", &pack_intraday_power_load, &join_intraday_power_load},
    {"ois", &pack_ois, &join_ois},
    {"overnight_index", &pack_overnight_index, &join_overnight_index},
    {"swap_index", &pack_swap_index, &join_swap_index},
    {"tenor_basis_two_swap", &pack_tenor_basis_two_swap, &join_tenor_basis_two_swap},
    {"zero", &pack_zero, &join_zero},
    {"zero_inflation_index", &pack_zero_inflation_index, &join_zero_inflation_index},
};

constexpr bool in_registry(std::string_view key) {
    for (const auto& family : refdata::domain::convention_families)
        if (family.key == key)
            return true;
    return false;
}

constexpr bool joined_families_in_registry(std::span<const std::string_view> families) {
    for (const auto f : families)
        if (!in_registry(f))
            return false;
    return true;
}

// The joined kinds share the central convention family, so the registry is
// counted family by family rather than by adding up the kinds' lists.
constexpr bool codecs_cover_the_registry() {
    std::size_t own_element = 0;
    for (const auto& family : refdata::domain::convention_families) {
        if (is_joined_family(family.key))
            continue;
        ++own_element;
        std::size_t found = 0;
        for (const auto& codec : family_codecs)
            if (codec.family == family.key)
                ++found;
        if (found != 1)
            return false;
    }
    for (const auto& kind : joined_kinds)
        if (!joined_families_in_registry(kind.families))
            return false;
    return std::size(family_codecs) == own_element;
}

// A family added to the modelling tree has no way to be read from or written
// to a document until it has a unit and a row here, so the build stops on it.
static_assert(codecs_cover_the_registry(),
              "Every convention family needs a unit in conventions_family_units.hpp and a "
              "row in family_codecs, and every row there needs a family in the registry.");

}

conventions_package split_conventions(const conventions& v, const calendar_names& calendars) {
    conventions_package p;
    const auto root =
        xml::record_reader(*xml::generated::conventions::conventions_document().root, &v)
            .with_calendars(calendars);

    for (const auto& codec : conventions_family::family_codecs)
        codec.pack(root, p.bundle);
    for (const auto& kind : conventions_family::joined_kinds)
        kind.pack(root, p.bundle);
    p.fx = conventions_family::project_fx(root);
    return p;
}

conventions join_conventions(const conventions_package& p, const calendar_names& calendars) {
    using conventions_family::family_codec;

    conventions r;
    auto root = xml::record_writer(*xml::generated::conventions::conventions_document().root, &r)
                    .with_calendars(calendars);

    using conventions_family::joined_kinds;
    // The central convention family is shared by every joined kind, so its rows
    // go to each kind's join, and each join keeps the rows of its own kind.
    std::vector<std::vector<const conventions_family::package_row*>> joined(
        std::size(joined_kinds));
    for (const auto& row : p.bundle.rows) {
        bool is_joined = false;
        for (std::size_t i = 0; i < std::size(joined_kinds); ++i) {
            if (conventions_family::is_in(joined_kinds[i], row.family)) {
                joined[i].push_back(&row);
                is_joined = true;
            }
        }
        if (is_joined)
            continue;

        const auto codec =
            std::ranges::find(conventions_family::family_codecs, row.family, &family_codec::family);
        if (codec == std::end(conventions_family::family_codecs))
            throw std::runtime_error(std::format(
                "Conventions payload names family \"{}\", which no ORE document element carries.",
                row.family));
        // A row is written into a scratch document first, so a calendar ORE
        // reads no name for refuses this convention without leaving half of
        // it in the document.
        try {
            conventions trial;
            auto trial_root = xml::record_writer(
                                  *xml::generated::conventions::conventions_document().root, &trial)
                                  .with_calendars(calendars);
            codec->join(row, trial_root);
        } catch (const calendar_refused& e) {
            conventions_family::refuse_export(
                row.family, conventions_family::payload_id(row.payload), e);
            continue;
        }
        codec->join(row, root);
    }

    for (std::size_t i = 0; i < std::size(joined_kinds); ++i)
        joined_kinds[i].join(joined[i], root);
    conventions_family::join_fx(p.fx, root);
    return r;
}

}
