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
#include "ores.http.api/oauth/client_document.hpp"
#include <boost/json.hpp>
#include <boost/url/parse.hpp>
#include <boost/url/url_view.hpp>
#include <algorithm>

namespace ores::http::oauth {

namespace {

namespace json = boost::json;

bool is_loopback_host(std::string_view host) {
    return host == "127.0.0.1" || host == "[::1]" || host == "localhost";
}

/// The parts of a loopback http address that must agree: everything but the port.
struct loopback_address final {
    std::string host;
    std::string target;

    bool operator==(const loopback_address&) const = default;
};

std::optional<loopback_address> as_loopback(std::string_view address) {
    const auto parsed = boost::urls::parse_uri(address);
    if (!parsed || parsed->scheme() != "http" || parsed->has_userinfo() || parsed->has_fragment() ||
        !is_loopback_host(parsed->encoded_host()))
        return std::nullopt;
    return loopback_address{std::string(parsed->encoded_host()),
                            std::string(parsed->encoded_target())};
}

/// Whether @p address is an https address with a host and no user or fragment.
bool is_https_address(std::string_view address) {
    const auto parsed = boost::urls::parse_uri(address);
    return parsed && parsed->scheme() == "https" && !parsed->encoded_host().empty() &&
           !parsed->has_userinfo() && !parsed->has_fragment();
}

bool is_redirect_address(std::string_view address) {
    return as_loopback(address).has_value() || is_https_address(address);
}

std::string text_member(const json::object& object, std::string_view name) {
    const auto* found = object.if_contains(name);
    return found != nullptr && found->is_string() ? std::string(found->as_string()) : std::string{};
}

}

std::optional<std::string> client_identifier_refusal(std::string_view id) {
    const auto parsed = boost::urls::parse_uri(id);
    if (!parsed)
        return "The client identifier is not an address.";
    if (parsed->scheme() != "https")
        return "The client identifier is not an https address.";
    if (parsed->encoded_host().empty())
        return "The client identifier names no host.";
    if (parsed->has_userinfo())
        return "The client identifier carries a user.";
    if (parsed->has_fragment())
        return "The client identifier carries a fragment.";
    if (parsed->encoded_path().empty() || parsed->encoded_path() == "/")
        return "The client identifier names no document.";
    if (std::ranges::any_of(parsed->encoded_segments(),
                            [](const auto& segment) { return segment == "." || segment == ".."; }))
        return "The client identifier carries a dot segment.";
    return std::nullopt;
}

std::expected<client, std::string> parse_client_document(std::string_view id,
                                                         std::string_view text) {
    boost::system::error_code error;
    const auto parsed = json::parse(text, error);
    if (error || !parsed.is_object())
        return std::unexpected("The client's document is not a JSON object.");
    const auto& document = parsed.as_object();

    client read;
    read.id = text_member(document, "client_id");
    if (read.id != id)
        return std::unexpected("The client's document does not state the address it was read at.");
    read.name = text_member(document, "client_name");
    if (read.name.empty())
        return std::unexpected("The client's document states no name.");
    read.uri = text_member(document, "client_uri");
    if (document.contains("client_uri") && !is_https_address(read.uri))
        return std::unexpected("The client's own page is not an https address.");

    if (document.contains("client_secret") || document.contains("client_secret_expires_at"))
        return std::unexpected("The client's document states a secret.");
    if (const auto* method = document.if_contains("token_endpoint_auth_method");
        method != nullptr && !(method->is_string() && method->as_string() == "none"))
        return std::unexpected("The client authenticates at the token endpoint, and this server "
                               "serves public clients only.");

    const auto* addresses = document.if_contains("redirect_uris");
    if (addresses == nullptr || !addresses->is_array() || addresses->as_array().empty())
        return std::unexpected("The client's document states no redirect address.");
    for (const auto& address : addresses->as_array()) {
        if (!address.is_string() || !is_redirect_address(address.as_string()))
            return std::unexpected("A redirect address of the client is neither https nor http on "
                                   "the loopback interface.");
        read.redirect_uris.emplace_back(address.as_string());
    }
    return read;
}

bool allows_redirect(const client& known, std::string_view redirect_uri) {
    if (std::ranges::find(known.redirect_uris, redirect_uri) != known.redirect_uris.end())
        return true;
    const auto asked = as_loopback(redirect_uri);
    return asked && std::ranges::any_of(known.redirect_uris, [&](const std::string& stated) {
               return as_loopback(stated) == asked;
           });
}

}
