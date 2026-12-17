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
#ifndef ORES_HTTP_DOMAIN_SESSION_STORE_HPP
#define ORES_HTTP_DOMAIN_SESSION_STORE_HPP

#include "ores.http.api/export.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include <chrono>
#include <cstddef>
#include <functional>
#include <mutex>
#include <optional>
#include <string>
#include <unordered_map>

namespace ores::http::domain {

/**
 * @brief What the server holds on behalf of one signed-in caller.
 *
 * The token is here and nowhere else: the browser holds an identifier that means
 * nothing by itself.
 */
struct ORES_HTTP_API_EXPORT session_record final {
    /// The bearer token the gateway presents to the services on this caller's behalf.
    std::string token;

    /**
     * @brief What the caller may do, as the token stated it when they signed in.
     *
     * The account is =claims.subject=, the tenant =claims.tenant_id= and the party
     * =claims.party_id=, so a handler reads the same claims a bearer token would have
     * carried and does not learn where the proof came from.
     */
    ores::security::jwt::jwt_claims claims;

    /// When the session was opened.
    std::chrono::system_clock::time_point created;

    /// When it was last used, which is what the expiry slides from.
    std::chrono::system_clock::time_point last_used;
    /**
     * @brief What the session's own read answers, as the routes that opened it
     * stated it: a JSON object the browser reads. The store keeps it and never
     * reads it, so the gateway's session holds no product's vocabulary.
     */
    std::string view;

    /**
     * @brief The address of the picture the provider stated at sign-in, kept
     * while the session cannot yet write it to the account, and empty otherwise.
     */
    std::string provider_picture;
};

/**
 * @brief What renewing a session's token came to.
 *
 * A token that was renewed carries its claims, read by whoever renewed it. A
 * renewal IAM refuses ends the session; one that cannot be made now leaves the
 * current token, which is still valid, to be renewed by a later request.
 */
struct ORES_HTTP_API_EXPORT token_renewal final {
    enum class outcome { renewed, refused, unavailable };

    outcome result = outcome::unavailable;
    std::string token;
    std::optional<ores::security::jwt::jwt_claims> claims;
};

/**
 * @brief Renews a session's token. The gateway's session path knows no service,
 * so the application gives it this.
 */
using token_renewer = std::function<token_renewal(const std::string& token)>;

/**
 * @brief The sessions the gateway holds, in its own memory.
 *
 * A session is a fact about custody and not about the domain, so it is not in the
 * database: a restart signs everybody out, which is the right default for a
 * credential.
 *
 * The store keys on the SHA-256 of the identifier it hands out, so a dump of this
 * memory is not a set of usable credentials. Expiry slides on use: a session that
 * keeps working keeps living, and one that is left alone is evicted.
 *
 * Every method may be called from any thread.
 */
/**
 * @brief A fresh session identifier: 256 random bits, as hex.
 */
ORES_HTTP_API_EXPORT std::string mint_session_identifier();

class ORES_HTTP_API_EXPORT session_store final {
public:
    /// How a session's expiry is decided, and how the clock is read.
    using clock = std::function<std::chrono::system_clock::time_point()>;

    /**
     * @brief Opens a store whose sessions expire this long after their last use.
     *
     * @param ttl how long a quiet session lives
     * @param now the clock, so a test can decide what time it is
     */
    explicit session_store(
        std::chrono::seconds ttl, clock now = [] { return std::chrono::system_clock::now(); });

    /**
     * @brief Keeps a record and returns the identifier the caller may hold.
     *
     * A new identifier is minted every time, so a session that is replaced cannot
     * be taken over by whoever held the old one.
     */
    std::string open(session_record record);

    /**
     * @brief Finds a session and slides its expiry.
     *
     * @returns nothing when the identifier is unknown or the session has expired.
     */
    std::optional<session_record> touch(const std::string& identifier);

    /**
     * @brief Finds a session without sliding its expiry.
     */
    [[nodiscard]] std::optional<session_record> find(const std::string& identifier) const;

    /**
     * @brief Changes a session in place, and slides its expiry.
     *
     * A party chosen or switched replaces the token and its claims, and a read of
     * the session can change what it states, so the change is made under the
     * store's lock rather than as a read and a later write that could cross.
     *
     * @returns whether there was a live session to change.
     */
    bool update(const std::string& identifier, const std::function<void(session_record&)>& change);

    /**
     * @brief Claims a session's renewal, so one request renews it however many
     * arrive together. The others go on with the current token, which is still
     * valid, because a renewal starts before the token expires.
     *
     * @returns whether this caller holds the claim.
     */
    bool begin_renewal(const std::string& identifier);

    /**
     * @brief Gives up a claim begin_renewal() granted. A renewal that could not
     * be made holds the next attempt back for half a minute, so an outage costs
     * one attempt in that time rather than one for every request.
     */
    void end_renewal(const std::string& identifier, bool failed = false);

    /**
     * @brief Ends a session.
     *
     * @returns whether there was one to end.
     */
    bool close(const std::string& identifier);

    /**
     * @brief Removes the sessions whose expiry has passed.
     *
     * @returns how many were removed.
     */
    std::size_t evict_expired();

    /**
     * @brief Replaces a session's identifier, keeping what it holds.
     *
     * Signing in mints a new identifier and so does a change of privilege: what a
     * caller holds before the change never outlives it.
     *
     * @returns the new identifier, or nothing when the session is gone.
     */
    std::optional<std::string> rotate(const std::string& identifier);

    /// How many sessions the store holds, expired or not.
    [[nodiscard]] std::size_t size() const;

    /**
     * @brief The key the store keeps a session under.
     *
     * Exposed so a test can say what the store does not hold: the identifier the
     * caller presents never appears as a key.
     */
    [[nodiscard]] static std::string key_of(const std::string& identifier);

private:
    struct entry final {
        session_record record;
        std::chrono::system_clock::time_point expires;
        bool renewing = false;
        std::chrono::system_clock::time_point renew_after{};
    };

    [[nodiscard]] bool expired(const entry& kept) const;

    mutable std::mutex mutex_;
    std::chrono::seconds ttl_;
    clock now_;
    std::unordered_map<std::string, entry> entries_;
};

}

#endif
