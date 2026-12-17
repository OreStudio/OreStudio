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
#ifndef ORES_HTTP_API_OAUTH_TOKEN_REQUEST_HPP
#define ORES_HTTP_API_OAUTH_TOKEN_REQUEST_HPP

#include "ores.http.api/export.hpp"
#include "ores.http.api/oauth/authorization_request.hpp"
#include <cstdint>
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace ores::http::oauth {

/**
 * @brief What a client sent to the token endpoint, as it arrived.
 *
 * Nothing here has been checked: a member the form did not carry is empty.
 */
struct ORES_HTTP_API_EXPORT token_parameters final {
    std::string grant_type;
    std::string code;
    std::string redirect_uri;
    std::string client_id;
    std::string code_verifier;
    std::string resource;
    std::string refresh_token;
};

/**
 * @brief Why the token endpoint refuses, in the words RFC 6749 section 5.2 gives.
 */
struct ORES_HTTP_API_EXPORT token_fault final {
    std::string code;
    std::string description;
};

/**
 * @brief Reads the form a client posts to the token endpoint.
 *
 * A member stated twice is a fault, as RFC 6749 section 3.2 says, and so is a
 * body that is not a form.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<token_parameters, token_fault>
read_token_form(std::string_view body);

/**
 * @brief Why a code is not exchanged for @p asked, or nothing.
 *
 * @p approved is what the person approved and the code was bound to. The
 * client and the redirect address must be the ones the code was given for, the
 * verifier must answer the S256 challenge, and a resource the request states
 * must be the one approved.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::optional<token_fault>
code_exchange_fault(const token_parameters& asked, const authorization_request& approved);

/**
 * @brief The body of a token answer, as RFC 6749 section 5.1 states it.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string token_answer(std::string_view access_token,
                                                            std::int64_t expires_in,
                                                            std::string_view refresh_token);

/**
 * @brief The body of a refusal, as RFC 6749 section 5.2 states it.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string token_refusal(const token_fault& fault);

}

#endif
