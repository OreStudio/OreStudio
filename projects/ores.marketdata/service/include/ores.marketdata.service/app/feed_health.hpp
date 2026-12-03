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
#include <cstdint>
#include <optional>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief Why a feed is not delivering, as far as the platform can establish.
 *
 * One vocabulary, read by the log line, the feeds board and the notice a person is
 * sent, so the three cannot disagree about why a feed is quiet. A cause is stated
 * only when the platform can establish it: the publisher's own outage is not in
 * the list, because a read that failed cannot tell an outage from a broken request.
 */
enum class feed_cause {
    /// The feed delivers: nothing to announce.
    delivering,
    /// The provider's terms are not accepted, so the platform may not fetch its data.
    terms_not_accepted,
    /// The adapter refused ids the catalogue demanded of it, so the names disagree.
    ids_refused,
    /// The source published nothing inside the window its service states.
    quiet_source
};

/// The code of @p cause, as the log line, the board and the notice all spell it.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::string_view to_string(feed_cause cause);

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

/**
 * @brief The cause of a feed's state, from what the platform read of it.
 *
 * The terms come first: a provider whose terms are not accepted is not read at
 * all, so nothing else can be said of it and its silence says nothing. A refused
 * id comes next, because it says the catalogue and the adapter disagree about a
 * name. The silence is last, and is the answer only when neither of the others
 * holds.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT feed_cause cause_of(bool terms_not_accepted,
                                                                 std::uint32_t demanded,
                                                                 std::uint32_t accepted,
                                                                 const feed_silence& silence);

}

#endif
