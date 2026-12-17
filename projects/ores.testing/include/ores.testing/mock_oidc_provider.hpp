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
#ifndef ORES_TESTING_MOCK_OIDC_PROVIDER_HPP
#define ORES_TESTING_MOCK_OIDC_PROVIDER_HPP

#include "ores.testing/mock_http_endpoint.hpp"
#include <boost/json.hpp>
#include <chrono>
#include <cstdint>
#include <map>
#include <memory>
#include <mutex>
#include <openssl/bn.h>
#include <openssl/core_names.h>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <openssl/rand.h>
#include <openssl/rsa.h>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::testing {

/**
 * @brief What the provider signs a person in as, and how it guards the token endpoint.
 */
struct mock_oidc_provider_options final {
    /// The client the provider knows. A sign-in through another one is not refused here, so a
    /// test can mint a token for another audience and prove the relying party refuses it.
    std::string client_id = "ores-test-client";

    /// The secret the token endpoint demands, as the =client_secret= field. Empty accepts any
    /// caller, which is what a public client looks like.
    std::string client_secret;

    /// =sub=, the provider's own identifier for the person.
    std::string subject = "test-subject";

    /// =email=.
    std::string email = "person@example.com";

    /// =name=.
    std::string name = "A Person";

    /// =email_verified=.
    bool email_verified = true;

    /// The =kid= the provider signs with, which its key set publishes.
    std::string kid = "test-provider-key";
};

/**
 * @brief An OpenID Connect provider a test runs itself, on an address it chooses.
 *
 * It answers the four things a relying party reads, and nothing else: the
 * discovery document, the authorization request, the token endpoint and the
 * published key set. It approves whoever asks, because the person at the
 * browser in a test is not the subject of the test.
 *
 * The contract it keeps is the one a real provider keeps, so a suite that
 * proves the flow against it proves it against the standard and not against
 * ORE's own idea of it:
 *
 * - the discovery document states the issuer and the three endpoints;
 * - the authorization request answers with a =302= to the stated
 *   =redirect_uri=, carrying a single-use code and the =state= unchanged;
 * - the token endpoint refuses a caller that does not present the secret, a
 *   code it does not hold, another =redirect_uri=, and a =code_verifier= whose
 *   S256 challenge is not the one the authorization request stated;
 * - the ID token is signed RS256 with a key made at construction, and its key
 *   set publishes the public half.
 *
 * Nothing here reaches the network, so a case that holds one needs no fleet, no
 * environment variable and no account, and cannot skip.
 *
 * The signing is ORE's own reading of RS256 rather than a call into the code
 * under test, so a defect in that code cannot hide behind the same defect here.
 */
class mock_oidc_provider final {
public:
    explicit mock_oidc_provider(mock_oidc_provider_options options = {})
        : options_(std::move(options))
        , endpoint_() {
        make_key_pair();
        endpoint_.on("GET", "/.well-known/openid-configuration", [this](const mock_request&) {
            return discovery();
        });
        endpoint_.on("GET", "/jwks", [this](const mock_request&) { return key_set(); });
        endpoint_.on("GET", "/authorize", [this](const mock_request& request) {
            return authorize(request);
        });
        endpoint_.on(
            "POST", "/token", [this](const mock_request& request) { return token(request); });
    }

    mock_oidc_provider(const mock_oidc_provider&) = delete;
    mock_oidc_provider& operator=(const mock_oidc_provider&) = delete;

    /// The issuer, which is also the address the provider answers on.
    [[nodiscard]] std::string issuer() const {
        return endpoint_.base_url();
    }

    /// The address the provider answers on.
    [[nodiscard]] std::string base_url() const {
        return endpoint_.base_url();
    }

    [[nodiscard]] std::string client_id() const {
        return options_.client_id;
    }

    [[nodiscard]] std::string client_secret() const {
        return options_.client_secret;
    }

    [[nodiscard]] std::string subject() const {
        return options_.subject;
    }

    /// The public half of the signing key, as PEM, beside what the key set publishes.
    [[nodiscard]] std::string public_key_pem() const {
        return public_pem_;
    }

    /// The endpoint, for a test that asserts what the client sent.
    [[nodiscard]] const mock_http_endpoint& endpoint() const {
        return endpoint_;
    }

private:
    /// What the authorization request left behind for the token exchange to close.
    struct pending_code final {
        std::string client_id;
        std::string nonce;
        std::string redirect_uri;
        std::string code_challenge;
        std::string code_challenge_method;
    };

    [[nodiscard]] static mock_response failure(unsigned status, std::string_view error) {
        boost::json::object body;
        body["error"] = error;
        mock_response answer;
        answer.status = status;
        answer.body = boost::json::serialize(body);
        return answer;
    }

    /// =BASE64URL= without padding, which is how a JWT and a key set state bytes.
    [[nodiscard]] static std::string base64url(std::string_view bytes) {
        std::string encoded(4 * ((bytes.size() + 2) / 3), '\0');
        const auto written = EVP_EncodeBlock(reinterpret_cast<unsigned char*>(encoded.data()),
                                             reinterpret_cast<const unsigned char*>(bytes.data()),
                                             static_cast<int>(bytes.size()));
        encoded.resize(static_cast<std::size_t>(written));
        for (auto& c : encoded) {
            if (c == '+')
                c = '-';
            else if (c == '/')
                c = '_';
        }
        while (!encoded.empty() && encoded.back() == '=')
            encoded.pop_back();
        return encoded;
    }

    [[nodiscard]] static std::string sha256(std::string_view bytes) {
        unsigned char digest[EVP_MAX_MD_SIZE];
        unsigned int length = 0;
        if (EVP_Digest(bytes.data(), bytes.size(), digest, &length, EVP_sha256(), nullptr) != 1)
            throw std::runtime_error("the mock provider cannot hash a code verifier");
        return std::string(reinterpret_cast<const char*>(digest), length);
    }

    /// The S256 challenge of @p verifier, which the authorization request stated.
    [[nodiscard]] static std::string challenge_of(std::string_view verifier) {
        return base64url(sha256(verifier));
    }

    [[nodiscard]] static std::string random_code() {
        unsigned char bytes[18];
        if (RAND_bytes(bytes, sizeof(bytes)) != 1)
            throw std::runtime_error("the mock provider cannot make a code");
        return base64url(std::string_view(reinterpret_cast<const char*>(bytes), sizeof(bytes)));
    }

    /// Escapes a value as a form states it, so a redirect carries a code unchanged.
    [[nodiscard]] static std::string form_encode(std::string_view value) {
        static constexpr char hex[] = "0123456789ABCDEF";
        std::string encoded;
        encoded.reserve(value.size());
        for (const auto c : value) {
            const bool unreserved = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
                                    (c >= '0' && c <= '9') || c == '-' || c == '.' || c == '_' ||
                                    c == '~';
            if (unreserved) {
                encoded.push_back(c);
                continue;
            }
            const auto byte = static_cast<unsigned char>(c);
            encoded.push_back('%');
            encoded.push_back(hex[byte >> 4]);
            encoded.push_back(hex[byte & 0x0F]);
        }
        return encoded;
    }

    void make_key_pair() {
        EVP_PKEY_CTX* raw_context = EVP_PKEY_CTX_new_from_name(nullptr, "RSA", nullptr);
        if (!raw_context)
            throw std::runtime_error("the mock provider cannot make a signing key");
        std::unique_ptr<EVP_PKEY_CTX, decltype(&EVP_PKEY_CTX_free)> context(raw_context,
                                                                            EVP_PKEY_CTX_free);
        if (EVP_PKEY_keygen_init(context.get()) != 1 ||
            EVP_PKEY_CTX_set_rsa_keygen_bits(context.get(), 2048) != 1)
            throw std::runtime_error("the mock provider cannot make a signing key");
        EVP_PKEY* raw_key = nullptr;
        if (EVP_PKEY_keygen(context.get(), &raw_key) != 1 || !raw_key)
            throw std::runtime_error("the mock provider cannot make a signing key");
        std::unique_ptr<EVP_PKEY, decltype(&EVP_PKEY_free)> key(raw_key, EVP_PKEY_free);

        auto pem_of = [&key](bool is_private) {
            std::unique_ptr<BIO, decltype(&BIO_free)> bio(BIO_new(BIO_s_mem()), BIO_free);
            const auto written =
                is_private ? PEM_write_bio_PrivateKey(
                                 bio.get(), key.get(), nullptr, nullptr, 0, nullptr, nullptr) :
                             PEM_write_bio_PUBKEY(bio.get(), key.get());
            if (written != 1)
                throw std::runtime_error("the mock provider cannot write its signing key");
            char* text = nullptr;
            const auto length = BIO_get_mem_data(bio.get(), &text);
            return std::string(text, static_cast<std::size_t>(length));
        };

        auto member = [&key](const char* name) {
            BIGNUM* number = nullptr;
            if (EVP_PKEY_get_bn_param(key.get(), name, &number) != 1 || !number)
                throw std::runtime_error("the mock provider cannot read its public numbers");
            std::unique_ptr<BIGNUM, decltype(&BN_free)> held(number, BN_free);
            std::vector<unsigned char> bytes(static_cast<std::size_t>(BN_num_bytes(number)));
            BN_bn2bin(number, bytes.data());
            return base64url(
                std::string_view(reinterpret_cast<const char*>(bytes.data()), bytes.size()));
        };

        private_pem_ = pem_of(true);
        public_pem_ = pem_of(false);

        boost::json::object jwk;
        jwk["kty"] = "RSA";
        jwk["kid"] = options_.kid;
        jwk["use"] = "sig";
        jwk["alg"] = "RS256";
        jwk["n"] = member(OSSL_PKEY_PARAM_RSA_N);
        jwk["e"] = member(OSSL_PKEY_PARAM_RSA_E);

        boost::json::object set;
        set["keys"] = boost::json::array{jwk};
        key_set_json_ = boost::json::serialize(set);
    }

    [[nodiscard]] std::string sign(std::string_view signing_input) const {
        std::unique_ptr<BIO, decltype(&BIO_free)> bio(
            BIO_new_mem_buf(private_pem_.data(), static_cast<int>(private_pem_.size())), BIO_free);
        std::unique_ptr<EVP_PKEY, decltype(&EVP_PKEY_free)> key(
            PEM_read_bio_PrivateKey(bio.get(), nullptr, nullptr, nullptr), EVP_PKEY_free);
        std::unique_ptr<EVP_MD_CTX, decltype(&EVP_MD_CTX_free)> context(EVP_MD_CTX_new(),
                                                                        EVP_MD_CTX_free);
        if (!key || !context ||
            EVP_DigestSignInit(context.get(), nullptr, EVP_sha256(), nullptr, key.get()) != 1)
            throw std::runtime_error("the mock provider cannot sign an ID token");

        auto input = reinterpret_cast<const unsigned char*>(signing_input.data());
        std::size_t length = 0;
        if (EVP_DigestSign(context.get(), nullptr, &length, input, signing_input.size()) != 1)
            throw std::runtime_error("the mock provider cannot sign an ID token");
        std::vector<unsigned char> signature(length);
        if (EVP_DigestSign(context.get(), signature.data(), &length, input, signing_input.size()) !=
            1)
            throw std::runtime_error("the mock provider cannot sign an ID token");
        signature.resize(length);
        return base64url(
            std::string_view(reinterpret_cast<const char*>(signature.data()), signature.size()));
    }

    [[nodiscard]] mock_response discovery() const {
        const auto issuer = endpoint_.base_url();
        boost::json::object document;
        document["issuer"] = issuer;
        document["authorization_endpoint"] = issuer + "/authorize";
        document["token_endpoint"] = issuer + "/token";
        document["jwks_uri"] = issuer + "/jwks";
        document["response_types_supported"] = boost::json::array{"code"};
        document["subject_types_supported"] = boost::json::array{"public"};
        document["id_token_signing_alg_values_supported"] = boost::json::array{"RS256"};
        mock_response answer;
        answer.body = boost::json::serialize(document);
        return answer;
    }

    [[nodiscard]] mock_response key_set() const {
        mock_response answer;
        answer.body = key_set_json_;
        return answer;
    }

    [[nodiscard]] mock_response authorize(const mock_request& request) {
        const auto redirect_uri = request.query("redirect_uri");
        if (!redirect_uri || redirect_uri->empty())
            return failure(400, "invalid_request");

        const auto code = random_code();
        {
            std::lock_guard<std::mutex> lock(codes_mutex_);
            codes_.insert_or_assign(
                code,
                pending_code{request.query("client_id").value_or(options_.client_id),
                             request.query("nonce").value_or(std::string{}),
                             *redirect_uri,
                             request.query("code_challenge").value_or(std::string{}),
                             request.query("code_challenge_method").value_or(std::string{})});
        }

        mock_response answer;
        answer.status = 302;
        answer.content_type.clear();
        answer.headers.emplace_back(
            "Location",
            *redirect_uri + "?code=" + form_encode(code) +
                "&state=" + form_encode(request.query("state").value_or(std::string{})));
        return answer;
    }

    [[nodiscard]] mock_response token(const mock_request& request) {
        if (!options_.client_secret.empty()) {
            const auto presented = request.form("client_secret").value_or(std::string{});
            if (presented != options_.client_secret)
                return failure(401, "invalid_client");
        }

        pending_code held;
        {
            std::lock_guard<std::mutex> lock(codes_mutex_);
            const auto found = codes_.find(request.form("code").value_or(std::string{}));
            if (found == codes_.end())
                return failure(400, "invalid_grant");
            held = found->second;
            codes_.erase(found);
        }

        if (request.form("redirect_uri").value_or(std::string{}) != held.redirect_uri)
            return failure(400, "invalid_grant");

        if (!held.code_challenge.empty()) {
            const auto verifier = request.form("code_verifier").value_or(std::string{});
            if (held.code_challenge_method != "S256" ||
                challenge_of(verifier) != held.code_challenge)
                return failure(400, "invalid_grant");
        }

        boost::json::object answer_body;
        answer_body["access_token"] = "not-a-real-access-token";
        answer_body["token_type"] = "Bearer";
        answer_body["id_token"] = id_token_for(held.client_id, held.nonce);
        mock_response answer;
        answer.body = boost::json::serialize(answer_body);
        return answer;
    }

    [[nodiscard]] std::string id_token_for(const std::string& client_id,
                                           const std::string& nonce) const {
        const auto issued = std::chrono::duration_cast<std::chrono::seconds>(
                                std::chrono::system_clock::now().time_since_epoch())
                                .count();

        boost::json::object header;
        header["alg"] = "RS256";
        header["typ"] = "JWT";
        header["kid"] = options_.kid;

        boost::json::object claims;
        claims["iss"] = endpoint_.base_url();
        claims["aud"] = client_id;
        claims["sub"] = options_.subject;
        claims["nonce"] = nonce;
        claims["email"] = options_.email;
        claims["email_verified"] = options_.email_verified;
        claims["name"] = options_.name;
        claims["iat"] = issued;
        claims["exp"] = issued + 600;

        const auto signing_input = base64url(boost::json::serialize(header)) + "." +
                                   base64url(boost::json::serialize(claims));
        return signing_input + "." + sign(signing_input);
    }

    mock_oidc_provider_options options_;
    std::string private_pem_;
    std::string public_pem_;
    std::string key_set_json_;
    mutable std::mutex codes_mutex_;
    std::map<std::string, pending_code> codes_;
    mock_http_endpoint endpoint_;
};

}

#endif
