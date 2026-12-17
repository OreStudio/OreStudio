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
#include "ores.trading.core/service/bus_business_days.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include <algorithm>
#include <chrono>
#include <exception>
#include <stdexcept>
#include <unordered_map>

namespace {

auto& bus_business_days_lg() {
    static auto instance = ores::logging::make_logger("ores.trading.service.bus_business_days");
    return instance;
}

} // namespace

namespace ores::trading::service {

business_day_port::answer
calendar_of(const ores::refdata::messaging::business_day_calendar& answer) {
    using ores::analytics::quant::domain::business_day_mask;
    using ores::analytics::quant::domain::date_horizon;

    if (!answer.resolved)
        return std::unexpected{answer.reason};
    try {
        return read_calendar{.days = business_day_mask::from_words(
                                 date_horizon{std::chrono::sys_days{answer.horizon_first},
                                              std::chrono::sys_days{answer.horizon_last}},
                                 answer.words),
                             .codes = answer.calendar_codes};
    } catch (const std::invalid_argument& e) {
        return std::unexpected{"the calendar '" + answer.expression +
                               "' was answered in a form that cannot be read: " + e.what()};
    }
}

std::vector<business_day_port::answer>
bus_business_days::of(std::span<const std::string> expressions,
                      std::string_view actor_token) const {
    namespace logging = ores::logging;
    using ores::refdata::messaging::get_business_days_request;
    const auto& codec = ores::nats::default_wire_codec();

    std::unordered_map<std::string, std::string> headers;
    if (!actor_token.empty()) {
        headers.emplace(std::string(ores::nats::headers::delegated_authorization),
                        "Bearer " + std::string(actor_token));
    }

    std::vector<answer> answers;
    answers.reserve(expressions.size());
    const auto fail = [&answers](std::size_t count, const std::string& reason) {
        for (std::size_t i = 0; i < count; ++i)
            answers.emplace_back(std::unexpected{reason});
    };

    for (std::size_t begin = 0; begin < expressions.size(); begin += max_business_day_expressions) {
        const auto part = expressions.subspan(
            begin, std::min(max_business_day_expressions, expressions.size() - begin));

        get_business_days_request request;
        request.expressions.assign(part.begin(), part.end());
        const auto body = codec.encode(request);

        try {
            const auto reply = nats_.request_sync(
                subject_, std::span<const std::byte>(body.data(), body.size()), headers);
            if (reply.headers.find(std::string(ores::nats::headers::x_error)) !=
                reply.headers.end()) {
                ORES_LOG_SEV(bus_business_days_lg(), logging::warn)
                    << "Reading business days was refused.";
                fail(part.size(), "the read of the calendars was refused");
                continue;
            }

            const auto decoded = codec.decode<get_business_days_request::response_type>(reply.data);
            if (!decoded || !decoded->success || decoded->calendars.size() != part.size()) {
                ORES_LOG_SEV(bus_business_days_lg(), logging::warn)
                    << "Reading business days gave no answer"
                    << (decoded ? ": " + decoded->message : std::string{"."});
                fail(part.size(), "the calendars could not be read");
                continue;
            }
            for (const auto& calendar : decoded->calendars)
                answers.push_back(calendar_of(calendar));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(bus_business_days_lg(), logging::warn)
                << "Reading business days failed: " << e.what();
            fail(part.size(), "the calendars could not be read");
        }
    }
    return answers;
}

} // namespace ores::trading::service
