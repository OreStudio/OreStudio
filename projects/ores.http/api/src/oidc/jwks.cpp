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
#include "ores.http.api/oidc/jwks.hpp"
#include "ores.http.api/oidc/base64url.hpp"
#include <boost/json.hpp>
#include <memory>
#include <openssl/bio.h>
#include <openssl/core_names.h>
#include <openssl/evp.h>
#include <openssl/param_build.h>
#include <openssl/pem.h>
#include <string>

namespace ores::http::oidc {

namespace {

namespace json = boost::json;

struct pkey_deleter {
    void operator()(EVP_PKEY* key) const {
        EVP_PKEY_free(key);
    }
};

struct pkey_ctx_deleter {
    void operator()(EVP_PKEY_CTX* ctx) const {
        EVP_PKEY_CTX_free(ctx);
    }
};

struct bignum_deleter {
    void operator()(BIGNUM* number) const {
        BN_free(number);
    }
};

struct bio_deleter {
    void operator()(BIO* bio) const {
        BIO_free(bio);
    }
};

std::string read_member(const json::object& object, std::string_view name) {
    if (const auto* value = object.if_contains(name))
        if (value->is_string())
            return std::string(value->as_string());
    return {};
}

/// The PEM of an RSA public key from its modulus and exponent, as a key set gives them.
std::expected<std::string, std::string> pem_of_rsa(std::string_view modulus,
                                                   std::string_view exponent) {
    const auto n = base64url::decode(modulus);
    const auto e = base64url::decode(exponent);
    if (n.empty() || e.empty())
        return std::unexpected("The key set's RSA key is not base64url.");

    std::unique_ptr<BIGNUM, bignum_deleter> n_number(BN_bin2bn(
        reinterpret_cast<const unsigned char*>(n.data()), static_cast<int>(n.size()), nullptr));
    std::unique_ptr<BIGNUM, bignum_deleter> e_number(BN_bin2bn(
        reinterpret_cast<const unsigned char*>(e.data()), static_cast<int>(e.size()), nullptr));
    if (!n_number || !e_number)
        return std::unexpected("The key set's RSA key cannot be read.");

    std::unique_ptr<OSSL_PARAM_BLD, decltype(&OSSL_PARAM_BLD_free)> build(OSSL_PARAM_BLD_new(),
                                                                          OSSL_PARAM_BLD_free);
    if (!build || OSSL_PARAM_BLD_push_BN(build.get(), OSSL_PKEY_PARAM_RSA_N, n_number.get()) != 1 ||
        OSSL_PARAM_BLD_push_BN(build.get(), OSSL_PKEY_PARAM_RSA_E, e_number.get()) != 1)
        return std::unexpected("The key set's RSA key cannot be described.");

    std::unique_ptr<OSSL_PARAM, decltype(&OSSL_PARAM_free)> params(
        OSSL_PARAM_BLD_to_param(build.get()), OSSL_PARAM_free);
    std::unique_ptr<EVP_PKEY_CTX, pkey_ctx_deleter> ctx(
        EVP_PKEY_CTX_new_from_name(nullptr, "RSA", nullptr));
    if (!params || !ctx || EVP_PKEY_fromdata_init(ctx.get()) != 1)
        return std::unexpected("The key set's RSA key cannot be built.");

    EVP_PKEY* raw = nullptr;
    if (EVP_PKEY_fromdata(ctx.get(), &raw, EVP_PKEY_PUBLIC_KEY, params.get()) != 1 || !raw)
        return std::unexpected("The key set's RSA key cannot be built.");
    std::unique_ptr<EVP_PKEY, pkey_deleter> key(raw);

    std::unique_ptr<BIO, bio_deleter> bio(BIO_new(BIO_s_mem()));
    if (!bio || PEM_write_bio_PUBKEY(bio.get(), key.get()) != 1)
        return std::unexpected("The key set's RSA key cannot be written as PEM.");

    char* text = nullptr;
    const auto length = BIO_get_mem_data(bio.get(), &text);
    if (length <= 0 || !text)
        return std::unexpected("The key set's RSA key cannot be read back.");
    return std::string(text, static_cast<std::size_t>(length));
}

std::string segment_of(std::string_view token, std::size_t index) {
    std::size_t start = 0;
    for (std::size_t i = 0; i < index; ++i) {
        start = token.find('.', start);
        if (start == std::string_view::npos)
            return {};
        ++start;
    }
    const auto end = token.find('.', start);
    if (end == std::string_view::npos)
        return {};
    return std::string(token.substr(start, end - start));
}

}

std::expected<std::vector<published_key>, std::string> read_key_set(std::string_view text) {
    boost::system::error_code error;
    const auto parsed = json::parse(text, error);
    if (error || !parsed.is_object())
        return std::unexpected("The key set is not a JSON object.");
    const auto* keys = parsed.as_object().if_contains("keys");
    if (!keys || !keys->is_array())
        return std::unexpected("The key set publishes no keys.");

    std::vector<published_key> published;
    for (const auto& entry : keys->as_array()) {
        if (!entry.is_object())
            continue;
        const auto& key = entry.as_object();
        if (read_member(key, "kty") != "RSA")
            continue;
        const auto modulus = read_member(key, "n");
        const auto exponent = read_member(key, "e");
        if (modulus.empty() || exponent.empty())
            continue;
        auto pem = pem_of_rsa(modulus, exponent);
        if (!pem)
            continue;
        published.push_back(published_key{read_member(key, "kid"), std::move(*pem)});
    }
    if (published.empty())
        return std::unexpected("The key set publishes no RSA key.");
    return published;
}

std::expected<std::string, std::string> pem_for_kid(std::string_view jwks_json,
                                                    std::string_view kid) {
    auto keys = read_key_set(jwks_json);
    if (!keys)
        return std::unexpected(keys.error());
    for (const auto& key : *keys)
        if (key.kid == kid)
            return key.pem;
    /*
     * A set that publishes one key is not the same as a set that publishes the
     * key the token names: taking the only key would verify a token whose
     * header names something the provider never published.
     */
    return std::unexpected("The key set names no key " + std::string(kid) + ".");
}

std::expected<std::string, std::string> kid_of_token(std::string_view token) {
    const auto header = segment_of(token, 0);
    if (header.empty())
        return std::unexpected("The token has no header.");
    const auto decoded = base64url::decode(header);
    if (decoded.empty())
        return std::unexpected("The token's header is not base64url.");
    boost::system::error_code error;
    const auto parsed = json::parse(decoded, error);
    if (error || !parsed.is_object())
        return std::unexpected("The token's header is not a JSON object.");
    const auto kid = read_member(parsed.as_object(), "kid");
    if (kid.empty())
        return std::unexpected("The token's header names no key.");
    return kid;
}

}
