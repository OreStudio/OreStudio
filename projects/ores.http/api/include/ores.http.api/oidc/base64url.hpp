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
#ifndef ORES_HTTP_API_OIDC_BASE64URL_HPP
#define ORES_HTTP_API_OIDC_BASE64URL_HPP

#include "ores.http.api/export.hpp"
#include <cstdint>
#include <span>
#include <string>
#include <string_view>

namespace ores::http::oidc {

/**
 * @brief Base64url, the alphabet OAuth and OpenID Connect carry every value in.
 *
 * The standard alphabet with =+ = / and =/= replaced away, as RFC 4648 §5 asks:
 * a plus becomes a minus, a slash an underscore, and no padding is written.
 * Decoding accepts the padded form too, because a provider is free to send one.
 */
class ORES_HTTP_API_EXPORT base64url final {
public:
    /**
     * @brief Encodes @p bytes without padding.
     */
    [[nodiscard]] static std::string encode(std::span<const std::uint8_t> bytes);

    /**
     * @brief Encodes @p text, a byte string, without padding.
     */
    [[nodiscard]] static std::string encode(std::string_view text);

    /**
     * @brief Decodes @p text, padded or not.
     *
     * Returns an empty string for text that is not base64url, including one
     * whose length cannot be a whole number of bytes.
     */
    [[nodiscard]] static std::string decode(std::string_view text);
};

}

#endif
