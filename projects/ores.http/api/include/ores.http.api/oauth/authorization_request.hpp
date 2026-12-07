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
#ifndef ORES_HTTP_API_OAUTH_AUTHORIZATION_REQUEST_HPP
#define ORES_HTTP_API_OAUTH_AUTHORIZATION_REQUEST_HPP

#include "ores.http.api/export.hpp"
#include <expected>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::http::oauth {

/**
 * @brief What a client sent to the authorization endpoint, as it arrived.
 *
 * Nothing here has been checked: a member the request did not carry is empty.
 */
struct ORES_HTTP_API_EXPORT authorization_parameters final {
    std::string response_type;
    std::string client_id;
    std::string redirect_uri;
    std::string state;
    std::string code_challenge;
    std::string code_challenge_method;
    std::string resource;
};

/**
 * @brief A request for a code that passed every check.
 *
 * The code an approval answers with is bound to each member, and the token
 * endpoint gives a token only to the caller that presents them again.
 */
struct ORES_HTTP_API_EXPORT authorization_request final {
    /// The address of the client's document.
    std::string client_id;

    /// Where the code goes, which the client's document states.
    std::string redirect_uri;

    /// The client's own value, returned to it unread.
    std::string state;

    /// The RFC 7636 S256 challenge the token request must answer.
    std::string code_challenge;

    /// The RFC 8707 resource the token is for.
    std::string resource;

    bool operator==(const authorization_request&) const = default;
};

/**
 * @brief Why a request is refused, in the words RFC 6749 section 4.1.2.1 gives.
 */
struct ORES_HTTP_API_EXPORT authorization_fault final {
    std::string code;
    std::string description;
};

/**
 * @brief Checks what a client asked for, once its redirect address is trusted.
 *
 * The caller has already matched the client and the redirect address against
 * the client's document, because a fault found here is answered at that
 * address. The request must ask for a code, carry an S256 challenge, and name
 * @p resource, the one resource this server gives tokens for. RFC 8707 lets a
 * client leave the resource out. The MCP authorization specification requires
 * it, and this server follows that: a request that names none is refused.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<authorization_request, authorization_fault>
read_authorization_request(const authorization_parameters& asked, std::string_view resource);

/**
 * @brief The address that takes the browser back to a client with an answer.
 *
 * @p members are added to whatever query @p redirect_uri already carries, each
 * encoded. A member with no value is left out.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string
redirect_with(std::string_view redirect_uri,
              const std::vector<std::pair<std::string, std::string>>& members);

/**
 * @brief The host and port a redirect address names, as a person is shown them.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string redirect_authority(std::string_view redirect_uri);

/**
 * @brief The agent a grant is made for, named from the client.
 *
 * An agent's name holds letters, digits, dots, hyphens and underscores, and
 * no more than 64 of them. Every other run of characters in @p client_name
 * becomes one hyphen, and a name with nothing usable in it reads "client".
 *
 * A client chooses its own name, so the name alone would let one client take
 * the place of another's agent. The name therefore ends in eight characters
 * derived from @p client_id, which a client cannot choose freely: it is the
 * address the client's document is read from.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string agent_name_of(std::string_view client_name,
                                                             std::string_view client_id);

}

#endif
