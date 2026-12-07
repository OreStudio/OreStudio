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
#ifndef ORES_HTTP_API_OAUTH_CLIENT_DOCUMENT_HPP
#define ORES_HTTP_API_OAUTH_CLIENT_DOCUMENT_HPP

#include "ores.http.api/export.hpp"
#include <expected>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::http::oauth {

/**
 * @brief A client of the authorization server, as its own metadata document
 * states it.
 *
 * The client's identifier is the https address of that document (OAuth Client
 * ID Metadata Document). ORE keeps nothing about a client it has not read, and
 * what it reads is what a person is shown before they consent.
 */
struct ORES_HTTP_API_EXPORT client final {
    /// The address of the document, which is the client's identifier.
    std::string id;

    /// The name a person is shown.
    std::string name;

    /// The client's own page, when it states one.
    std::string uri;

    /// The addresses a code may be sent to.
    std::vector<std::string> redirect_uris;
};

/**
 * @brief Why @p id cannot be a client identifier, or nothing when it can.
 *
 * It is an https address with a host and a path that is more than =/=, and it
 * carries no user, no fragment and no dot segment.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::optional<std::string>
client_identifier_refusal(std::string_view id);

/**
 * @brief Reads the document found at @p id, or says why it is refused.
 *
 * The document states =client_id=, equal to @p id character for character, a
 * =client_name=, and at least one redirect address, each https or http on the
 * loopback interface. A page of its own, when it states one, is an https
 * address. It states no secret, and no way to authenticate at the
 * token endpoint other than =none=, because this server serves public clients.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<client, std::string>
parse_client_document(std::string_view id, std::string_view json);

/**
 * @brief Whether @p known may be sent a code at @p redirect_uri.
 *
 * The address is one the document states, character for character. An http
 * address on the loopback interface matches whatever its port, because a
 * native client listens on a port the system assigns (RFC 8252, section 7.3).
 */
[[nodiscard]] ORES_HTTP_API_EXPORT bool allows_redirect(const client& known,
                                                        std::string_view redirect_uri);

}

#endif
