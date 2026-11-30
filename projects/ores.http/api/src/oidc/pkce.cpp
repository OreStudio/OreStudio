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
#include "ores.http.api/oidc/pkce.hpp"
#include "ores.http.api/oidc/base64url.hpp"
#include <array>
#include <cstdint>
#include <openssl/evp.h>
#include <openssl/rand.h>
#include <span>

namespace ores::http::oidc {

namespace {

constexpr std::size_t random_bytes = 32;
constexpr std::size_t digest_bytes = 32;

}

std::string challenge_of(std::string_view verifier) {
    std::array<unsigned char, digest_bytes> digest{};
    unsigned int length = 0;
    if (EVP_Digest(
            verifier.data(), verifier.size(), digest.data(), &length, EVP_sha256(), nullptr) != 1)
        return {};
    return base64url::encode(std::span<const std::uint8_t>(digest.data(), length));
}

pkce_pair make_pkce() {
    std::array<unsigned char, random_bytes> bytes{};
    if (RAND_bytes(bytes.data(), static_cast<int>(bytes.size())) != 1)
        return {};
    pkce_pair pair;
    pair.verifier = base64url::encode(std::span<const std::uint8_t>(bytes.data(), bytes.size()));
    pair.challenge = challenge_of(pair.verifier);
    return pair;
}

bool is_valid_verifier(std::string_view verifier) {
    if (verifier.size() < 43 || verifier.size() > 128)
        return false;
    for (const auto c : verifier) {
        const bool unreserved = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
                                (c >= '0' && c <= '9') || c == '-' || c == '.' || c == '_' ||
                                c == '~';
        if (!unreserved)
            return false;
    }
    return true;
}

}
