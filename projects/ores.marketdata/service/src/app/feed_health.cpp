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
#include "ores.marketdata.service/app/feed_health.hpp"
#include "ores.marketdata.api/domain/adapter_limits.hpp"

namespace ores::marketdata::service::app {

feed_silence silence_of(std::string_view service,
                        std::optional<std::chrono::system_clock::time_point> newest,
                        std::chrono::system_clock::time_point watching_since,
                        std::chrono::system_clock::time_point now) {
    using namespace std::chrono;
    // A service that states no cadence -- an import writes its values once and is done -- is
    // not a feed that must keep producing, so its silence says nothing.
    if (service != "end_of_day" && service != "real_time")
        return feed_silence{};

    feed_silence out;
    out.judged = true;
    out.allowed = domain::adapter_limits::max_quote_age(service);
    const auto quiet_since = newest ? *newest : watching_since;
    const auto quiet_for = duration_cast<milliseconds>(now - quiet_since);
    out.quiet_for = quiet_for;
    out.silent = quiet_for > out.allowed;
    return out;
}

}
