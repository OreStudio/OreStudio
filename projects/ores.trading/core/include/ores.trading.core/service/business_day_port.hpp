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
#ifndef ORES_TRADING_CORE_SERVICE_BUSINESS_DAY_PORT_HPP
#define ORES_TRADING_CORE_SERVICE_BUSINESS_DAY_PORT_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include <expected>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/**
 * @brief The business days of calendars, as the service that owns them
 * knows them.
 *
 * What a business day is for a party is reference data: the refdata service
 * owns the materialised days, the days a tenant authors and the exceptions
 * of a party, and this component stores none of them. A service that
 * computes dates asks for the calendars it needs, once for a batch.
 *
 * The interface is a port because the caller decides how to ask: the service
 * process asks over the message bus, and a test hands in its own calendars.
 */
/// The business days of one expression, and the codes of the calendars they
/// were read from: those the expression names, and those a name of ORE in it
/// stands for. In order and each once.
struct read_calendar final {
    ores::analytics::quant::domain::business_day_mask days;
    std::vector<std::string> codes;
};

class business_day_port {
public:
    /// The calendar of one expression, or the reason there is none.
    using answer = std::expected<read_calendar, std::string>;

    virtual ~business_day_port() = default;

    /**
     * @brief The calendar of each of @p expressions, in their order, asked as
     * @p actor_token.
     *
     * An expression is a calendar code, or several joined by commas. An
     * expression with no calendar carries a reason that names what failed:
     * the calendar is not known, or the ask was refused, or the other service
     * did not answer. One expression without a calendar does not take the
     * calendars from the others.
     */
    [[nodiscard]] virtual std::vector<answer> of(std::span<const std::string> expressions,
                                                 std::string_view actor_token) const = 0;
};

} // namespace ores::trading::service

#endif
