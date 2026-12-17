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
#ifndef ORES_TRADING_API_DOMAIN_INSTRUMENT_TERMS_JSON_HPP
#define ORES_TRADING_API_DOMAIN_INSTRUMENT_TERMS_JSON_HPP

#include "ores.trading.api/domain/instrument_batch.hpp"
#include "ores.trading.api/domain/trade_type_routing.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid.hpp>
#include <string>
#include <string_view>
#include <type_traits>
#include <vector>

namespace ores::trading::domain {

/**
 * @brief The terms of a trade and the parts of its instrument, as the members
 * of a JSON object.
 *
 * The terms are the trade's row in the table its type routes to, or null when
 * the batch holds none. Every other row of the batch is a part, grouped by the
 * batch member that holds it: a family's children, a bond's issue and legs, and
 * the instruments of a composite's components.
 */
[[nodiscard]] inline std::string instrument_terms_json(const instrument_batch& batch,
                                                       instrument_table table,
                                                       const boost::uuids::uuid& trade_id) {
    namespace json = ores::utility::codec::json;
    const auto routed = batch_member_of(table);
    std::string terms = "null";
    std::string parts;
    ores::utility::codec::for_each_field(batch, [&](std::string_view name, const auto& rows) {
        using row_type = typename std::remove_cvref_t<decltype(rows)>::value_type;
        std::vector<row_type> rest;
        for (const auto& row : rows) {
            if constexpr (keyed_by_trade<row_type>) {
                if (name == routed && terms == "null" && trade_id_of(row) == trade_id) {
                    terms = json::write(row);
                    continue;
                }
            }
            rest.push_back(row);
        }
        if (rest.empty())
            return;
        if (!parts.empty())
            parts += ',';
        parts += '"';
        parts += name;
        parts += "\":";
        parts += json::write(rest);
    });
    return R"("terms":)" + terms + R"(,"parts":{)" + parts + "}";
}

}

#endif
