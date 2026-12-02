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
#include "ores.marketdata.core/vendor/provider_notation.hpp"
#include "fixing_publishers.hpp"
#include "ores.marketdata.core/vendor/bloomberg_notation.hpp"
#include "ores.marketdata.core/vendor/demo_notation.hpp"
#include "ores.marketdata.core/vendor/derived_notation.hpp"
#include "ores.marketdata.core/vendor/fixing_setting_notation.hpp"
#include "ores.marketdata.core/vendor/ice_notation.hpp"
#include "ores.marketdata.core/vendor/lseg_notation.hpp"
#include "ores.marketdata.core/vendor/tradeweb_notation.hpp"
#include "ores.marketdata.core/vendor/wmr_cut_notation.hpp"
#include <algorithm>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::marketdata::vendor {

const provider_notation* notation_of(std::string_view provider) {
    // The notations of the vendors and of the platform's own values are one class each.
    static const bloomberg_notation bloomberg;
    static const lseg_notation lseg;
    static const ice_notation ice;
    static const tradeweb_notation tradeweb;
    static const demo_notation demo;
    static const derived_notation derived;
    static const wmr_cut_notation wmr;

    // A fixing publisher is a row of the seed's list, and the header is generated from it, so no
    // publisher is named here. The setting notations hold their code, and the vector is reserved
    // before it is filled, so the addresses the table holds do not move.
    static const std::vector<fixing_setting_notation> settings = [] {
        std::vector<fixing_setting_notation> out;
        out.reserve(fixing_publishers.size());
        for (const auto& publisher : fixing_publishers)
            if (publisher.notation == "setting")
                out.emplace_back(std::string(publisher.code));
        return out;
    }();

    static const std::vector<std::pair<std::string_view, const provider_notation*>> notations = [] {
        std::vector<std::pair<std::string_view, const provider_notation*>> out{
            {bloomberg.provider(), &bloomberg},
            {lseg.provider(), &lseg},
            {ice.provider(), &ice},
            {tradeweb.provider(), &tradeweb},
            {demo.provider(), &demo},
            {derived.provider(), &derived},
            // The platform's own arithmetic publishes under the catalogue's code for
            // it, and it spells its values in one notation whatever the code says.
            {platform_provider, &derived}};
        for (const auto& publisher : fixing_publishers) {
            if (publisher.notation == "wmr_cut") {
                out.emplace_back(publisher.code, &wmr);
                continue;
            }
            const auto found = std::ranges::find_if(settings, [&publisher](const auto& notation) {
                return notation.provider() == publisher.code;
            });
            if (found != settings.end())
                out.emplace_back(publisher.code, &*found);
        }
        return out;
    }();

    for (const auto& [code, notation] : notations)
        if (code == provider)
            return notation;
    return nullptr;
}

}
