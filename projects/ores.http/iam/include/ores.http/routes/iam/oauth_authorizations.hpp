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
#ifndef ORES_HTTP_ROUTES_IAM_OAUTH_AUTHORIZATIONS_HPP
#define ORES_HTTP_ROUTES_IAM_OAUTH_AUTHORIZATIONS_HPP

#include "ores.http.api/oauth/authorization_request.hpp"
#include "ores.http.api/oauth/client_document.hpp"
#include <chrono>
#include <cstddef>
#include <functional>
#include <mutex>
#include <optional>
#include <string>
#include <unordered_map>

namespace ores::http::routes::iam {

/**
 * @brief A request for a code that waits for a person to decide it.
 */
struct oauth_asked final {
    ores::http::oauth::authorization_request request;

    /// Who asks, as the client's own document states it.
    ores::http::oauth::client client;
};

/**
 * @brief A request a person approved, which its code is exchanged against.
 */
struct oauth_approved final {
    ores::http::oauth::authorization_request request;

    /// The first key of the agent grant the approval created.
    std::string key;
};

struct oauth_authorizations_options final {
    /// How long a person may take to decide.
    std::chrono::seconds decision_lifetime{std::chrono::minutes(10)};

    /// How long a client may take to exchange its code.
    std::chrono::seconds code_lifetime{std::chrono::seconds(60)};

    /// How many requests wait for a decision at once.
    std::size_t most_kept = 1024;

    /// The clock the lifetimes are measured on.
    std::function<std::chrono::steady_clock::time_point()> now = [] {
        return std::chrono::steady_clock::now();
    };

    /// Makes the identifiers and the codes, which nobody must be able to guess.
    std::function<std::string()> make_token;
};

/**
 * @brief The requests for a code in flight, from the ask to the exchange.
 *
 * A request waits under an identifier until a person decides it, once. An
 * approval then waits under a code until the client exchanges it, once. Both
 * expire, and both live in this process only: a gateway that restarts forgets
 * them, and the client asks again.
 */
class oauth_authorizations final {
public:
    explicit oauth_authorizations(oauth_authorizations_options options = {});

    /**
     * @brief Keeps a request, and answers the identifier a person decides it by.
     *
     * Nothing is kept, and nothing answered, when the store is full.
     */
    [[nodiscard]] std::optional<std::string> ask(oauth_asked asked);

    /**
     * @brief The request @p id names, as @p reader is shown it.
     *
     * The first person to read a request is the only one who reads or decides
     * it from then on: its identifier travels in an address, and an address
     * can reach somebody it was not meant for.
     */
    [[nodiscard]] std::optional<oauth_asked> find(const std::string& id, const std::string& reader);

    /**
     * @brief Takes the request @p id names for @p reader's decision.
     *
     * The first caller gets it. Every later caller gets nothing until that
     * decision is given back with @ref release. A request another person
     * read first is not given.
     */
    [[nodiscard]] std::optional<oauth_asked> claim(const std::string& id,
                                                   const std::string& reader);

    /**
     * @brief Gives back a claimed request whose decision could not be made.
     */
    void release(const std::string& id);

    /**
     * @brief Ends a claimed request: it was decided.
     */
    void close(const std::string& id);

    /**
     * @brief Keeps an approval, and answers the code the client exchanges.
     *
     * Only a person who is signed in approves, and each approval ends a kept
     * request, so the approvals need no bound of their own. Nothing is
     * answered when no code could be made.
     */
    [[nodiscard]] std::optional<std::string> approve(oauth_approved approved);

    /**
     * @brief The approval @p code names, which is spent by reading it.
     */
    [[nodiscard]] std::optional<oauth_approved> redeem(const std::string& code);

private:
    struct waiting final {
        oauth_asked asked;
        std::chrono::steady_clock::time_point expires_at;
        bool claimed = false;

        /// Who read it first. Empty until somebody does.
        std::string reader;
    };

    struct granted final {
        oauth_approved approved;
        std::chrono::steady_clock::time_point expires_at;
    };

    void drop_expired(std::chrono::steady_clock::time_point now);

    /// The live request @p id names, bound to @p reader, or nothing.
    waiting* bound_to(const std::string& id,
                      const std::string& reader,
                      std::chrono::steady_clock::time_point now);

    oauth_authorizations_options options_;
    mutable std::mutex mutex_;
    std::unordered_map<std::string, waiting> waiting_;
    std::unordered_map<std::string, granted> granted_;
};

}

#endif
