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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <algorithm>
#include <charconv>
#include <tuple>

namespace ores::synthetic::feed {

namespace {

namespace qm = ores::analytics::quant::math;

/// A tenor's length in years, from the label the quote names: =10Y= is ten, =3M= a quarter and
/// =1W= a week. Nothing for a label that is no tenor.
std::optional<double> tenor_years(std::string_view tenor) {
    if (tenor.size() < 2)
        return std::nullopt;
    double count = 0.0;
    const auto* first = tenor.data();
    const auto* last = tenor.data() + tenor.size() - 1;
    const auto read = std::from_chars(first, last, count);
    if (read.ec != std::errc{} || read.ptr != last || !(count > 0.0))
        return std::nullopt;
    switch (tenor.back()) {
        case 'D':
            return count / 365.0;
        case 'W':
            return count * 7.0 / 365.0;
        case 'M':
            return count / 12.0;
        case 'Y':
            return count;
        default:
            return std::nullopt;
    }
}

}

const qm::vol_derivation_kind& ir_vol_derivation() {
    return qm::ir_vol_derivation();
}

boost::uuids::uuid derived_ir_method_id() {
    return qm::method_id_of(ir_vol_derivation());
}

std::optional<double> derived_ir_strike_distance(std::string_view level) {
    // Only a level of the ladder is a strike this source quotes, so the ladder is read first and
    // the distance is the label's own sign and number.
    if (!std::ranges::contains(derived_ir_strike_levels, level))
        return std::nullopt;
    if (level == "ATM")
        return 0.0;
    if (level.empty())
        return std::nullopt;
    const bool negative = level.front() == '-';
    const auto digits = level.substr(negative || level.front() == '+' ? 1 : 0);
    double magnitude = 0.0;
    const auto read = std::from_chars(digits.data(), digits.data() + digits.size(), magnitude);
    if (digits.empty() || read.ec != std::errc{} || read.ptr != digits.data() + digits.size())
        return std::nullopt;
    return negative ? -magnitude : magnitude;
}

std::vector<std::string> derived_ir_expiry_ladder(std::span<const std::string> labels) {
    std::vector<std::pair<double, std::string>> ladder;
    ladder.reserve(labels.size());
    for (const auto& label : labels)
        if (const auto years = tenor_years(label))
            ladder.emplace_back(*years, label);
    // Two labels of one length, such as 12M and 1Y, are ordered by label, so the ladder does not
    // depend on the order of the labels it was read from.
    std::ranges::sort(ladder, [](const auto& a, const auto& b) {
        return std::tie(a.first, a.second) < std::tie(b.first, b.second);
    });
    std::vector<std::string> out;
    out.reserve(ladder.size());
    for (auto& [years, label] : ladder)
        out.push_back(std::move(label));
    return out;
}

std::string derived_ir_external_id(const derived_ir_quote_id& id) {
    return id.ccy + "/" + id.expiry + "/" + id.term + "/" + id.strike;
}

std::optional<derived_ir_quote_id> parse_derived_ir_external_id(std::string_view external_id) {
    std::array<std::string_view, 4> fields;
    std::size_t start = 0;
    for (std::size_t i = 0; i < fields.size(); ++i) {
        const auto end = external_id.find('/', start);
        const bool last = i == fields.size() - 1;
        if ((last && end != std::string_view::npos) || (!last && end == std::string_view::npos))
            return std::nullopt;
        fields[i] = external_id.substr(start, (last ? external_id.size() : end) - start);
        start = end + 1;
        if (fields[i].empty())
            return std::nullopt;
    }
    if (!tenor_years(fields[1]) || !tenor_years(fields[2]) ||
        !derived_ir_strike_distance(fields[3]))
        return std::nullopt;
    return derived_ir_quote_id{.ccy = std::string(fields[0]),
                               .expiry = std::string(fields[1]),
                               .term = std::string(fields[2]),
                               .strike = std::string(fields[3])};
}

std::string derived_ir_series_uri(std::string_view ccy, std::string_view term) {
    return "oresmd://ir/" + std::string(ccy) +
           "?type=series&instrument=swaption&quote=" + std::string(derived_ir_field) +
           "&term=" + std::string(term);
}

std::string derived_ir_quote_uri(const derived_ir_quote_id& id) {
    return "oresmd://ir/" + id.ccy +
           "?type=quote&instrument=swaption&quote=" + std::string(derived_ir_field) +
           "&expiry=" + id.expiry + "&term=" + id.term + "&strike_level=" + id.strike;
}

}
