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
#ifndef ORES_TRADING_CORE_SERVICE_BUS_BUSINESS_DAYS_HPP
#define ORES_TRADING_CORE_SERVICE_BUS_BUSINESS_DAYS_HPP

#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/messaging/business_day_protocol.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/business_day_port.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::trading::service {

/// The most expressions one request to refdata holds.
inline constexpr std::size_t max_business_day_expressions = 1000;

/**
 * @brief The business days of calendars, asked of the refdata service as the
 * caller.
 *
 * The request is forwarded with the caller's own token in
 * `X-Delegated-Authorization`, so refdata answers with the days the party of
 * the caller reads. The expressions travel in requests of at most
 * @c max_business_day_expressions each, which is the most refdata takes. A
 * request that fails gives each of its expressions a reason and no calendar.
 */
class ORES_TRADING_CORE_EXPORT bus_business_days final : public business_day_port {
public:
    explicit bus_business_days(
        ores::nats::service::client& nats,
        std::string subject =
            std::string(ores::refdata::messaging::get_business_days_request::nats_subject))
        : nats_(nats)
        , subject_(std::move(subject)) {}

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> expressions,
                                         std::string_view actor_token) const override;

private:
    ores::nats::service::client& nats_;
    std::string subject_;
};

/**
 * @brief The calendar a refdata answer states, or the reason it states none.
 *
 * An answer whose words do not fit its horizon carries no calendar.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT business_day_port::answer
calendar_of(const ores::refdata::messaging::business_day_calendar& answer);

} // namespace ores::trading::service

#endif
