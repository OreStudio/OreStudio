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
#ifndef ORES_HTTP_CLIENT_NET_TRANSPORT_HPP
#define ORES_HTTP_CLIENT_NET_TRANSPORT_HPP

#include "ores.http.client/export.hpp"
#include <chrono>
#include <cstddef>
#include <expected>
#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>

namespace ores::http::client::net {

/**
 * @brief The bounds of one request: how long it may take, how large a body it may
 * return, and whether the host may be one inside the deployment.
 *
 * A caller that reads an address a person stated, rather than one an administrator
 * configured, sets public_hosts_only: the address may name a host only the server can
 * reach, and reading it would make the server that person's way in.
 */
struct request_limits final {
    std::chrono::milliseconds timeout{std::chrono::seconds(30)};
    std::size_t max_body_bytes = 32 * 1024 * 1024;
    bool public_hosts_only = false;
};

/**
 * @brief Whether @p address, an IPv4 or IPv6 address in its textual form, is one on the
 * public internet.
 *
 * Loopback, private, link-local, shared, unique local, multicast and unspecified
 * addresses are not, and neither is text that is no address. An IPv6 address that maps
 * an IPv4 one is judged as the IPv4 address it carries.
 */
[[nodiscard]] ORES_HTTP_CLIENT_EXPORT bool is_public_address(std::string_view address);

/**
 * @brief What a server answered.
 *
 * The headers are kept by name in lower case, one value per name, because a
 * protocol whose answer is a redirect states where it points in one: an OpenID
 * Connect provider answers the authorization request with no body at all and a
 * =Location= carrying the code. Where a server repeats a field, the last value
 * is the one kept, which is what a caller reading a single value would do
 * anyway.
 */
struct response final {
    unsigned status = 0;
    std::string content_type;
    std::string body;
    /*
     * Last, so a response a test states as three values still reads as the
     * three it names: a member inserted before them turns every
     * ={200, "application/json", json}= into a compile error at the far end of
     * the tree. A caller that wants the headers names the member.
     */
    std::unordered_map<std::string, std::string> headers;
};

/**
 * @brief @p url with what may hold a secret masked, so it can be logged or stored: the user
 * and password of the address, and the value of every query parameter whose name holds
 * "key", "token", "secret", "pass" or "user", in any case. A user name is masked as well, since
 * it is often a person's address. A key put in the path or the
 * fragment is not found: an adapter passes a key as a query parameter.
 */
[[nodiscard]] ORES_HTTP_CLIENT_EXPORT std::string redacted(std::string_view url);

/**
 * @brief Why a request got no answer.
 */
enum class failure_kind { bad_url, network, tls, timeout, too_large };

struct failure final {
    failure_kind kind = failure_kind::network;
    /// What went wrong, with any secret in the URL masked.
    std::string message;
};

/**
 * @brief The way a caller reads an outside HTTP API.
 *
 * A caller holds this interface, so a test hands back stored responses and needs no
 * network.
 */
class transport {
public:
    virtual ~transport() = default;

    /**
     * @brief Reads @p url, an http or https address, within @p limits.
     */
    [[nodiscard]] virtual std::expected<response, failure>
    get(std::string_view url, const request_limits& limits = {}) = 0;

    /**
     * @brief Sends @p body, of @p content_type, to @p url within @p limits.
     *
     * A transport that only reads refuses it, so a test transport for a reader overrides
     * get alone.
     */
    [[nodiscard]] virtual std::expected<response, failure> post(std::string_view url,
                                                                std::string_view content_type,
                                                                std::string body,
                                                                const request_limits& limits = {}) {
        (void)content_type;
        (void)body;
        (void)limits;
        return std::unexpected(
            failure{failure_kind::network, redacted(url) + ": this transport only reads"});
    }
};

/**
 * @brief A transport over the network, on Boost.Beast and Boost.Asio, with OpenSSL for TLS.
 *
 * Over https it checks the server's certificate against the trusted authorities and its
 * name against the host asked for, and refuses either that does not match. One deadline
 * bounds the whole request, the lookup of the host name included. It follows no redirect,
 * and an answer of any status is a response: a caller reads the status.
 *
 * Without trusted_authorities it trusts the authorities OpenSSL's default paths name, which
 * on Linux are the system's. Windows and macOS keep theirs elsewhere, so a deployment there
 * names a PEM file.
 */
class ORES_HTTP_CLIENT_EXPORT beast_transport final : public transport {
public:
    struct options final {
        /// It names the project and where to find it, without a version. Some publishers, such
        /// as the RBA, refuse an agent that gives no address.
        std::string user_agent = "OREStudio (+https://github.com/OreStudio/OreStudio)";
        /// The authorities to trust, as a PEM file. Without one, the system's are trusted.
        std::optional<std::filesystem::path> trusted_authorities;
    };

    beast_transport();
    explicit beast_transport(options o);

    [[nodiscard]] std::expected<response, failure> get(std::string_view url,
                                                       const request_limits& limits = {}) override;

    [[nodiscard]] std::expected<response, failure> post(std::string_view url,
                                                        std::string_view content_type,
                                                        std::string body,
                                                        const request_limits& limits = {}) override;

private:
    [[nodiscard]] std::expected<response, failure> send(bool posting,
                                                        std::string_view url,
                                                        std::string_view content_type,
                                                        std::string body,
                                                        const request_limits& limits);

    options options_;
};

}

#endif
