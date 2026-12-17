/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_HTTP_ROUTES_IAM_OAUTH_CLIENT_REGISTRY_HPP
#define ORES_HTTP_ROUTES_IAM_OAUTH_CLIENT_REGISTRY_HPP

#include "ores.http.api/oauth/client_document.hpp"
#include "ores.http.client/net/transport.hpp"
#include <chrono>
#include <cstddef>
#include <expected>
#include <functional>
#include <mutex>
#include <string>
#include <unordered_map>

namespace ores::http::routes::iam {

/**
 * @brief How the registry reads a client's document and how long it keeps it.
 */
struct oauth_client_registry_options final {
    /// How long a document is kept when its answer states no lifetime.
    std::chrono::seconds default_lifetime{std::chrono::minutes(10)};

    /// The longest a document is kept, whatever its answer states.
    std::chrono::seconds longest_lifetime{std::chrono::hours(24)};

    /**
     * @brief The most documents kept at once. A client chooses its own
     * identifier, so without a bound a caller that names many grows the
     * registry; past it, the document that expires soonest makes room.
     */
    std::size_t most_kept = 1024;

    /**
     * @brief The bounds of the read. The document is small and the address is
     * the client's choice, so the read is short, takes few bytes, and reaches
     * only a host on the public internet.
     */
    ores::http::client::net::request_limits limits{
        .timeout = std::chrono::seconds(5), .max_body_bytes = 5 * 1024, .public_hosts_only = true};

    /// The clock the lifetimes are measured on.
    std::function<std::chrono::steady_clock::time_point()> now = [] {
        return std::chrono::steady_clock::now();
    };
};

/**
 * @brief The clients the authorization server knows, each read from the
 * metadata document its identifier is the address of.
 *
 * Nothing is stored for a client: a document is read when a client is first
 * named and kept for as long as its answer allows. A read that fails, and a
 * document that is refused, are not kept, so a client that corrects its
 * document is read again at once.
 */
class oauth_client_registry final {
public:
    explicit oauth_client_registry(ores::http::client::net::transport& transport,
                                   oauth_client_registry_options options = {});

    /**
     * @brief The client @p id names, or why it is not known.
     */
    [[nodiscard]] std::expected<ores::http::oauth::client, std::string> find(const std::string& id);

private:
    struct kept final {
        ores::http::oauth::client client;
        std::chrono::steady_clock::time_point until;
    };

    /// Drops what has expired, then what expires soonest until one more fits.
    void make_room(std::chrono::steady_clock::time_point now);

    ores::http::client::net::transport& transport_;
    oauth_client_registry_options options_;
    std::mutex mutex_;
    std::unordered_map<std::string, kept> kept_;
};

/**
 * @brief How long an answer with the =Cache-Control= value @p stated may be
 * kept: nothing for =no-store= or =no-cache=, its =max-age= when it states
 * one, and @p otherwise when it states neither. Only whole directives count.
 */
[[nodiscard]] std::chrono::seconds oauth_client_lifetime(std::string_view stated,
                                                         std::chrono::seconds otherwise);

}

#endif
