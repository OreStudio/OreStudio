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
#ifndef ORES_TRADING_CORE_SERVICE_INDEX_CONVENTION_PORT_HPP
#define ORES_TRADING_CORE_SERVICE_INDEX_CONVENTION_PORT_HPP

#include "ores.analytics.quant/domain/date_convention.hpp"
#include <expected>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/**
 * @brief What an index states about the days it fixes on.
 */
struct index_fixing_convention final {
    /// Once per period for a term index, daily for an overnight index.
    ores::analytics::quant::domain::fixing_observation observation{};
    /// The calendar expression the index fixes on, as the convention writes it.
    std::string fixing_calendar;
    /// The business days between a fixing and the start of its period.
    int fixing_days{};
};

/**
 * @brief Where the schedule generation reads the conventions of indexes.
 *
 * A floating leg names its index by an oresmd address. The conventions of
 * the index belong to the refdata service, and this port is how the trading
 * service asks for them: one answer per address, in the order given.
 */
class index_convention_port {
public:
    /// The convention of an index, or the reason it has none.
    using answer = std::expected<index_fixing_convention, std::string>;

    index_convention_port() = default;
    index_convention_port(const index_convention_port&) = delete;
    index_convention_port& operator=(const index_convention_port&) = delete;
    virtual ~index_convention_port() = default;

    [[nodiscard]] virtual std::vector<answer> of(std::span<const std::string> index_addresses,
                                                 std::string_view actor_token) const = 0;
};

} // namespace ores::trading::service

#endif
