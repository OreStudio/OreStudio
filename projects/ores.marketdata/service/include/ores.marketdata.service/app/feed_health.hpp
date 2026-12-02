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
#ifndef ORES_MARKETDATA_SERVICE_APP_FEED_HEALTH_HPP
#define ORES_MARKETDATA_SERVICE_APP_FEED_HEALTH_HPP

#include "ores.marketdata.service/export.hpp"
#include <chrono>
#include <optional>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief Whether a source has gone quiet for longer than the service it offers allows.
 */
struct feed_silence final {
    /// Whether the service states a cadence the platform can hold the source to.
    bool judged = false;
    /// The longest the source may be quiet, which its service states.
    std::chrono::milliseconds allowed{};
    /// How long the source has been quiet, counted from @c watching_since when it never sent.
    std::chrono::milliseconds quiet_for{};
    /// Whether the source is therefore not working.
    bool silent = false;
};

/**
 * @brief The silence of a source, from the service it offers and the newest tick it sent.
 *
 * A source that is subscribed and routed must produce on the cadence of its service. An
 * end-of-day source sends one value each business day, so five days of silence is not a
 * holiday but a fault; a live source sends continuously, so five seconds is. A service that
 * states no cadence, such as an import, is not judged at all, because silence is its normal
 * state and a warning about it would be noise.
 *
 * A source that has never sent is judged from @p watching_since, which is when the platform first
 * expected it to produce, and not from the beginning of time, so a feed that has just been routed
 * is not reported silent before its window has passed.
 *
 * This is the question a person asks of a feed -- is it working -- and not the question of
 * whether a value is stale, which a reader asks of a datum. A source can publish nothing
 * because its publisher is down, because the publisher has nothing new, or because the
 * platform asks wrong, and all three read the same from a store: nothing arrived.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT feed_silence
silence_of(std::string_view service,
           std::optional<std::chrono::system_clock::time_point> newest,
           std::chrono::system_clock::time_point watching_since,
           std::chrono::system_clock::time_point now);

}

#endif
