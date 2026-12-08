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
#ifndef ORES_TRADING_CORE_MESSAGING_SCHEDULE_GENERATION_HANDLER_HPP
#define ORES_TRADING_CORE_MESSAGING_SCHEDULE_GENERATION_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/business_day_port.hpp"
#include "ores.trading.core/service/index_convention_port.hpp"
#include <cstddef>
#include <optional>

namespace ores::trading::messaging {

/// The most trades one request to generate schedules holds.
inline constexpr std::size_t max_schedule_generation_trades = 1000;

/**
 * @brief NATS message handler for the command that generates and stores the
 * schedules of a batch of trades.
 *
 * The calendars are asked of @p calendars and the index conventions of
 * @p indexes with the token of the caller, so the rows are stamped with the
 * actor whose reference data the engine read.
 */
class ORES_TRADING_CORE_EXPORT schedule_generation_handler {
public:
    /// @p calendars and @p indexes must outlive the handler.
    schedule_generation_handler(ores::nats::service::client& nats,
                                const service::business_day_port& calendars,
                                const service::index_convention_port& indexes,
                                const ores::database::context& ctx,
                                std::optional<ores::security::jwt::jwt_authenticator> verifier);

    void generate_schedules(ores::nats::message msg);

private:
    ores::nats::service::client& nats_;
    const service::business_day_port& calendars_;
    const service::index_convention_port& indexes_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

} // namespace ores::trading::messaging

#endif
