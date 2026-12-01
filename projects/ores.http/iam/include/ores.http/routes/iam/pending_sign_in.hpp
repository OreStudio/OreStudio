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
#ifndef ORES_HTTP_ROUTES_IAM_PENDING_SIGN_IN_HPP
#define ORES_HTTP_ROUTES_IAM_PENDING_SIGN_IN_HPP

#include <chrono>
#include <mutex>
#include <optional>
#include <string>
#include <unordered_map>

namespace ores::http::routes::iam {

/**
 * @brief What the browser is at a provider to do.
 *
 * A sign-in opens a session for whoever the provider names. A link attaches
 * that account to the person who is already signed in, and it is begun from a
 * session whose password was proven again: the two are told apart here so the
 * callback can never mistake one for the other.
 */
enum class pending_intent { sign_in, link };

/**
 * @brief One sign-in the browser has left for a provider, kept until it returns.
 *
 * The state the provider echoes back finds it; the nonce it must carry and the
 * PKCE verifier the token exchange must present travel with it. It is not a
 * session: nothing has signed in yet, and a flow the browser abandons leaves
 * only a row that expires.
 */
struct pending_sign_in final {
    /// Whether the provider's answer signs a person in or links an account.
    pending_intent intent = pending_intent::sign_in;

    /// The provider's code, so the callback reads the row the start used.
    std::string provider_code;

    /// The account a link is made for. Empty for a sign-in, whose account is
    /// whatever the provider names.
    std::string account_id;

    /// The value the ID token must carry.
    std::string nonce;

    /// The RFC 7636 secret the token exchange presents.
    std::string code_verifier;

    /// The address the provider was told to come back to.
    std::string redirect_uri;
};

/**
 * @brief The sign-ins in flight, by the state the provider returns.
 *
 * A flow is taken once: the first callback that names a state spends it, so a
 * replayed callback finds nothing. Entries expire, and a flow that expires is
 * as good as one that never began.
 */
class pending_sign_ins final {
public:
    /// How long a browser may take at a provider before its sign-in lapses.
    static constexpr auto lifetime = std::chrono::minutes(10);

    pending_sign_ins() = default;

    /**
     * @brief Keeps a flow, and drops the ones that have expired.
     */
    void put(const std::string& state, pending_sign_in flow);

    /**
     * @brief The flow @p state names, which is spent by reading it.
     */
    [[nodiscard]] std::optional<pending_sign_in> take(const std::string& state);

    /**
     * @brief How many flows wait, which a test reads.
     */
    [[nodiscard]] std::size_t size() const;

private:
    struct entry final {
        pending_sign_in flow;
        std::chrono::system_clock::time_point expires_at;
    };

    mutable std::mutex mutex_;
    std::unordered_map<std::string, entry> flows_;
};

}

#endif
