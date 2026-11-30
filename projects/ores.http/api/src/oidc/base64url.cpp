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
#include "ores.http.api/oidc/base64url.hpp"
#include "ores.utility/convert/base64_converter.hpp"
#include <algorithm>
#include <vector>

namespace ores::http::oidc {

namespace {

constexpr std::string_view url_alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";

}

std::string base64url::encode(std::span<const std::uint8_t> bytes) {
    const std::vector<std::uint8_t> raw(bytes.begin(), bytes.end());
    auto text = ores::utility::convert::base64_converter::convert(raw);
    for (auto& c : text) {
        if (c == '+')
            c = '-';
        else if (c == '/')
            c = '_';
    }
    while (!text.empty() && text.back() == '=')
        text.pop_back();
    return text;
}

std::string base64url::encode(std::string_view text) {
    const auto* bytes = reinterpret_cast<const std::uint8_t*>(text.data());
    return encode(std::span<const std::uint8_t>(bytes, text.size()));
}

std::string base64url::decode(std::string_view text) {
    if (text.empty())
        return {};
    if (text.size() % 4 == 1)
        return {};

    std::string padded(text);
    for (const auto c : padded) {
        if (url_alphabet.find(c) == std::string_view::npos && c != '=')
            return {};
    }
    for (auto& c : padded) {
        if (c == '-')
            c = '+';
        else if (c == '_')
            c = '/';
    }
    while (padded.size() % 4 != 0)
        padded.push_back('=');

    const auto bytes = ores::utility::convert::base64_converter::convert(padded);
    return std::string(reinterpret_cast<const char*>(bytes.data()), bytes.size());
}

}
