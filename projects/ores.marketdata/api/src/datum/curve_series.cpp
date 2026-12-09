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
#include "ores.marketdata.api/datum/curve_series.hpp"
#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/datum/schema.hpp"
#include <format>
#include <vector>

namespace ores::marketdata::datum {

std::expected<std::string, std::string>
curve_series_uri(std::string_view currency,
                 instrument_type type,
                 std::string_view curve_id,
                 std::optional<std::string_view> day_counter) {
    if (type != instrument_type::discount && type != instrument_type::zero)
        return std::unexpected(std::string("a curve series is a discount or a zero curve"));
    if ((type == instrument_type::zero) != day_counter.has_value())
        return std::unexpected(
            std::string("a zero curve needs a day counter and a discount curve takes none"));

    std::vector<field_value> fields;
    for (const auto& spec : schema_of(type).fields) {
        if (spec.role != field_role::identity)
            continue;
        std::string_view text;
        switch (spec.name) {
            case field::ccy:
                text = currency;
                break;
            case field::curve_id:
                text = curve_id;
                break;
            case field::day_counter:
                if (!day_counter)
                    return std::unexpected(std::string("the curve's row needs a day counter"));
                text = *day_counter;
                break;
            default:
                return std::unexpected(std::format("a curve series has no input for its field {}",
                                                   name_of(spec.name)));
        }
        auto held = parse_value(spec.name, text);
        if (!held)
            return std::unexpected(std::format("{}: {}", name_of(spec.name), held.error()));
        fields.push_back({spec.name, std::move(*held)});
    }
    const auto series = market_datum::make_series(type, quote_type::rate, std::move(fields));
    if (!series)
        return std::unexpected(series.error());
    return oresmd_uri_codec::write(*series);
}

std::optional<std::string> curve_series_currency(std::string_view uri) {
    const auto datum = oresmd_uri_codec::read(uri);
    if (!datum || !datum->is_series() || datum->quote() != quote_type::rate ||
        (datum->type() != instrument_type::discount && datum->type() != instrument_type::zero))
        return std::nullopt;
    for (const auto& fv : datum->fields())
        if (fv.name == field::ccy)
            return text_of(fv.held);
    return std::nullopt;
}

}
