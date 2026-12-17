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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_STOPPABLE_TRANSPORT_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_STOPPABLE_TRANSPORT_HPP

#include "ores.http.client/net/transport.hpp"
#include "ores.marketdata.official/export.hpp"
#include <atomic>
#include <expected>
#include <string>
#include <string_view>

namespace ores::marketdata::official::domain {

/**
 * @brief A transport that refuses every request once the process is stopping.
 *
 * A read of a publisher's window is many requests, one after another, and each may wait for
 * its whole time limit. A process that is asked to stop must not start the next of them, or a
 * shutdown lasts as long as a backfill. The request in flight ends by itself, within its own
 * limit, and every later one is refused, so the read fails and the source's loop sees the
 * stop.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT stoppable_transport final
    : public http::client::net::transport {
public:
    explicit stoppable_transport(http::client::net::transport& inner);

    /// Refuses every request from now on. Safe to call from any thread.
    void stop();

    [[nodiscard]] std::expected<http::client::net::response, http::client::net::failure>
    get(std::string_view url, const http::client::net::request_limits& limits = {}) override;

    [[nodiscard]] std::expected<http::client::net::response, http::client::net::failure>
    post(std::string_view url,
         std::string_view content_type,
         std::string body,
         const http::client::net::request_limits& limits = {}) override;

private:
    [[nodiscard]] http::client::net::failure refusal(std::string_view url) const;

    http::client::net::transport& inner_;
    std::atomic<bool> stopping_{false};
};

}

#endif
