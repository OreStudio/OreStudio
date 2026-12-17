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
#include "ores.marketdata.official/domain/stoppable_transport.hpp"
#include <utility>

namespace ores::marketdata::official::domain {

stoppable_transport::stoppable_transport(http::client::net::transport& inner)
    : inner_(inner) {}

void stoppable_transport::stop() {
    stopping_.store(true, std::memory_order_relaxed);
}

http::client::net::failure stoppable_transport::refusal(std::string_view url) const {
    return {http::client::net::failure_kind::network,
            http::client::net::redacted(url) + ": the process is stopping, so nothing is read"};
}

std::expected<http::client::net::response, http::client::net::failure>
stoppable_transport::get(std::string_view url, const http::client::net::request_limits& limits) {
    if (stopping_.load(std::memory_order_relaxed))
        return std::unexpected(refusal(url));
    return inner_.get(url, limits);
}

std::expected<http::client::net::response, http::client::net::failure>
stoppable_transport::post(std::string_view url,
                          std::string_view content_type,
                          std::string body,
                          const http::client::net::request_limits& limits) {
    if (stopping_.load(std::memory_order_relaxed))
        return std::unexpected(refusal(url));
    return inner_.post(url, content_type, std::move(body), limits);
}

}
