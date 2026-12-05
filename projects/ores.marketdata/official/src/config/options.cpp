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
#include "ores.marketdata.official/config/options.hpp"
#include <algorithm>
#include <charconv>
#include <cstdint>
#include <optional>
#include <ostream>
#include <utility>
#include <vector>

namespace ores::marketdata::official::config {

std::ostream& operator<<(std::ostream& s, const options& v) {
    s << "{ frankfurter_url: " << v.frankfurter_url << ", nyfed_url: " << v.nyfed_url
      << ", ecb_url: " << v.ecb_url << ", boe_url: " << v.boe_url << ", boc_url: " << v.boc_url
      << ", boj_url: " << v.boj_url << ", norges_bank_url: " << v.norges_bank_url
      << ", riksbank_url: " << v.riksbank_url << ", rba_url: " << v.rba_url
      << ", bcb_url: " << v.bcb_url << ", banxico_url: " << v.banxico_url
      << ", bcch_url: " << v.bcch_url << ", cnb_url: " << v.cnb_url << ", mas_url: " << v.mas_url
      << ", treasury_url: " << v.treasury_url << ", sources: " << v.sources.size()
      << ", account: " << v.account << ", backfill_days: " << v.backfill_days
      << ", poll_minutes: " << v.poll_minutes << " }";
    return s;
}

std::optional<domain::hosted_source> parse_source(const std::string& text) {
    std::vector<std::string> parts;
    std::string::size_type start = 0;
    for (auto end = text.find(':'); end != std::string::npos; end = text.find(':', start)) {
        parts.push_back(text.substr(start, end - start));
        start = end + 1;
    }
    parts.push_back(text.substr(start));
    if ((parts.size() != 4 && parts.size() != 5) || std::ranges::any_of(parts, &std::string::empty))
        return std::nullopt;
    std::optional<std::uint32_t> backfill;
    if (parts.size() == 5) {
        std::uint32_t days = 0;
        const auto& text = parts[4];
        const auto [end, ec] = std::from_chars(text.data(), text.data() + text.size(), days);
        if (ec != std::errc{} || end != text.data() + text.size() || days < 1 ||
            days > maximum_source_backfill_days)
            return std::nullopt;
        backfill = days;
    }
    return domain::hosted_source{std::move(parts[0]),
                                 std::move(parts[1]),
                                 std::move(parts[2]),
                                 std::move(parts[3]),
                                 backfill};
}

}
