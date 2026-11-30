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
#ifndef ORES_HTTP_API_TESTS_OIDC_TEST_KEYS_HPP
#define ORES_HTTP_API_TESTS_OIDC_TEST_KEYS_HPP

#include "ores.http.api/oidc/base64url.hpp"
#include <boost/json.hpp>
#include <chrono>
#include <cstdint>
#include <initializer_list>
#include <memory>
#include <openssl/core_names.h>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/rsa.h>
#include <string>
#include <vector>

namespace ores::http::api::tests {

/**
 * @brief A key pair a test signs a provider's ID token with, and its key set.
 *
 * A provider signs with RSA and publishes the public half as a key set, so a
 * test that proves the validation does the same rather than trusting ORE's own
 * signer to agree with itself.
 */
struct test_key_pair final {
    std::string kid;
    std::string private_pem;
    std::string public_pem;
    /// The key set a provider publishes, with this key under =kid=.
    std::string jwks_json;
};

inline test_key_pair make_key_pair(const std::string& kid = "test-key-1") {
    EVP_PKEY_CTX* raw_ctx = EVP_PKEY_CTX_new_from_name(nullptr, "RSA", nullptr);
    std::unique_ptr<EVP_PKEY_CTX, decltype(&EVP_PKEY_CTX_free)> ctx(raw_ctx, EVP_PKEY_CTX_free);
    EVP_PKEY_keygen_init(ctx.get());
    EVP_PKEY_CTX_set_rsa_keygen_bits(ctx.get(), 2048);
    EVP_PKEY* raw_key = nullptr;
    EVP_PKEY_keygen(ctx.get(), &raw_key);
    std::unique_ptr<EVP_PKEY, decltype(&EVP_PKEY_free)> key(raw_key, EVP_PKEY_free);

    auto pem_of = [&](bool is_private) {
        std::unique_ptr<BIO, decltype(&BIO_free)> bio(BIO_new(BIO_s_mem()), BIO_free);
        if (is_private)
            PEM_write_bio_PrivateKey(bio.get(), key.get(), nullptr, nullptr, 0, nullptr, nullptr);
        else
            PEM_write_bio_PUBKEY(bio.get(), key.get());
        char* text = nullptr;
        const auto length = BIO_get_mem_data(bio.get(), &text);
        return std::string(text, static_cast<std::size_t>(length));
    };

    auto member = [&](const char* name) {
        BIGNUM* number = nullptr;
        EVP_PKEY_get_bn_param(key.get(), name, &number);
        std::unique_ptr<BIGNUM, decltype(&BN_free)> held(number, BN_free);
        std::vector<unsigned char> bytes(static_cast<std::size_t>(BN_num_bytes(number)));
        BN_bn2bin(number, bytes.data());
        return ores::http::oidc::base64url::encode(bytes);
    };

    boost::json::object jwk;
    jwk["kty"] = "RSA";
    jwk["kid"] = kid;
    jwk["alg"] = "RS256";
    jwk["use"] = "sig";
    jwk["n"] = member(OSSL_PKEY_PARAM_RSA_N);
    jwk["e"] = member(OSSL_PKEY_PARAM_RSA_E);

    boost::json::object keys;
    keys["keys"] = boost::json::array{jwk};
    return test_key_pair{kid, pem_of(true), pem_of(false), boost::json::serialize(keys)};
}

/**
 * @brief A key set publishing every key given, as a provider publishes several.
 */
inline std::string jwks_json_of(std::initializer_list<test_key_pair> keys) {
    boost::json::array entries;
    for (const auto& key : keys) {
        const auto parsed = boost::json::parse(key.jwks_json).as_object();
        entries.push_back(parsed.at("keys").as_array().front());
    }
    boost::json::object set;
    set["keys"] = std::move(entries);
    return boost::json::serialize(set);
}

/// RS256 over the signing input, the way a provider signs an ID token.
inline std::string rs256_sign(const std::string& private_pem, const std::string& signing_input) {
    std::unique_ptr<BIO, decltype(&BIO_free)> bio(
        BIO_new_mem_buf(private_pem.data(), static_cast<int>(private_pem.size())), BIO_free);
    std::unique_ptr<EVP_PKEY, decltype(&EVP_PKEY_free)> key(
        PEM_read_bio_PrivateKey(bio.get(), nullptr, nullptr, nullptr), EVP_PKEY_free);
    std::unique_ptr<EVP_MD_CTX, decltype(&EVP_MD_CTX_free)> ctx(EVP_MD_CTX_new(), EVP_MD_CTX_free);
    if (!key || !ctx)
        return {};
    if (EVP_DigestSignInit(ctx.get(), nullptr, EVP_sha256(), nullptr, key.get()) != 1)
        return {};
    std::size_t length = 0;
    if (EVP_DigestSign(ctx.get(),
                       nullptr,
                       &length,
                       reinterpret_cast<const unsigned char*>(signing_input.data()),
                       signing_input.size()) != 1)
        return {};
    std::vector<unsigned char> signature(length);
    if (EVP_DigestSign(ctx.get(),
                       signature.data(),
                       &length,
                       reinterpret_cast<const unsigned char*>(signing_input.data()),
                       signing_input.size()) != 1)
        return {};
    signature.resize(length);
    return ores::http::oidc::base64url::encode(signature);
}

/**
 * @brief An ID token a provider would sign, with the claims a sign-in reads.
 */
inline std::string sign_id_token(const test_key_pair& keys,
                                 const std::string& issuer,
                                 const std::string& audience,
                                 const std::string& subject,
                                 const std::string& nonce,
                                 const std::string& email = "person@example.com",
                                 bool email_verified = true,
                                 std::chrono::seconds lifetime = std::chrono::hours(1)) {
    const auto issued = std::chrono::duration_cast<std::chrono::seconds>(
                            std::chrono::system_clock::now().time_since_epoch())
                            .count();

    boost::json::object header;
    header["alg"] = "RS256";
    header["typ"] = "JWT";
    header["kid"] = keys.kid;

    boost::json::object payload;
    payload["iss"] = issuer;
    payload["aud"] = audience;
    payload["sub"] = subject;
    payload["nonce"] = nonce;
    payload["email"] = email;
    payload["email_verified"] = email_verified;
    payload["name"] = "A Person";
    payload["iat"] = issued;
    payload["exp"] = issued + lifetime.count();

    const auto signing_input = ores::http::oidc::base64url::encode(boost::json::serialize(header)) +
                               "." +
                               ores::http::oidc::base64url::encode(boost::json::serialize(payload));
    return signing_input + "." + rs256_sign(keys.private_pem, signing_input);
}

}

#endif
