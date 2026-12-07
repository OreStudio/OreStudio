/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/boost_json_traits.hpp"
#include <boost/json.hpp>
#include <jwt-cpp/jwt.h>
#include <openssl/bio.h>
#include <openssl/evp.h>
#include <openssl/pem.h>

namespace ores::security::jwt {

using json_traits = ::jwt::traits::boost_json;
using namespace ores::logging;

namespace {

/**
 * @brief Reads the object grants a storage capability carries, if it carries any.
 *
 * A session or run token names none, and the caller falls back to permissions.
 */
template <typename Decoded>
void read_storage_grants(const Decoded& decoded, jwt_claims& claims) {
    if (!decoded.has_payload_claim("storage_grants"))
        return;
    for (const auto& entry : decoded.get_payload_claim("storage_grants").as_array()) {
        const auto& object = entry.as_object();
        storage_grant grant;
        if (const auto* bucket = object.if_contains("bucket"))
            grant.bucket = std::string(bucket->as_string());
        if (const auto* prefix = object.if_contains("prefix"))
            grant.key_prefix = std::string(prefix->as_string());
        if (const auto* op = object.if_contains("op"))
            grant.op = std::string(op->as_string());
        claims.storage_grants.push_back(std::move(grant));
    }
}

}

jwt_authenticator jwt_authenticator::create_hs256(const std::string& secret,
                                                  const std::string& issuer,
                                                  const std::string& audience) {

    jwt_authenticator auth;
    auth.secret_ = secret;
    auth.issuer_ = issuer;
    auth.audience_ = audience;
    auth.algorithm_ = algorithm_type::hs256;
    auth.configured_ = !secret.empty();

    ORES_LOG_SEV(lg(), info) << "JWT authenticator configured with HS256"
                             << ", issuer: " << (issuer.empty() ? "(none)" : issuer)
                             << ", audience: " << (audience.empty() ? "(none)" : audience);

    return auth;
}

jwt_authenticator jwt_authenticator::create_rs256_signer(const std::string& private_key_pem,
                                                         const std::string& issuer,
                                                         const std::string& audience) {

    jwt_authenticator auth;
    auth.private_key_ = private_key_pem;
    auth.issuer_ = issuer;
    auth.audience_ = audience;
    auth.algorithm_ = algorithm_type::rs256_signer;
    auth.configured_ = !private_key_pem.empty();

    ORES_LOG_SEV(lg(), info) << "JWT authenticator configured with RS256 signer"
                             << ", issuer: " << (issuer.empty() ? "(none)" : issuer)
                             << ", audience: " << (audience.empty() ? "(none)" : audience);

    return auth;
}

jwt_authenticator jwt_authenticator::create_rs256_verifier(const std::string& public_key_pem,
                                                           const std::string& issuer,
                                                           const std::string& audience) {

    jwt_authenticator auth;
    auth.public_key_ = public_key_pem;
    auth.issuer_ = issuer;
    auth.audience_ = audience;
    auth.algorithm_ = algorithm_type::rs256_verifier;
    auth.configured_ = !public_key_pem.empty();

    ORES_LOG_SEV(lg(), info) << "JWT authenticator configured with RS256 verifier"
                             << ", issuer: " << (issuer.empty() ? "(none)" : issuer)
                             << ", audience: " << (audience.empty() ? "(none)" : audience);

    return auth;
}

std::expected<jwt_claims, jwt_error> jwt_authenticator::validate(const std::string& token) const {

    if (!configured_) {
        ORES_LOG_SEV(lg(), error) << "JWT authenticator not configured";
        return std::unexpected(jwt_error::invalid_token);
    }

    ORES_LOG_SEV(lg(), trace) << "Validating JWT token";

    try {
        auto decoded = ::jwt::decode<json_traits>(token);

        auto verifier = ::jwt::verify<json_traits>();

        switch (algorithm_) {
            case algorithm_type::hs256:
                verifier = verifier.allow_algorithm(::jwt::algorithm::hs256{secret_});
                break;
            case algorithm_type::rs256_signer:
                // Signer can also verify (public key is derivable from private key)
                verifier = verifier.allow_algorithm(
                    ::jwt::algorithm::rs256(public_key_, private_key_, "", ""));
                break;
            case algorithm_type::rs256_verifier:
                verifier =
                    verifier.allow_algorithm(::jwt::algorithm::rs256(public_key_, "", "", ""));
                break;
        }

        if (!issuer_.empty()) {
            verifier = verifier.with_issuer(issuer_);
        }

        if (!audience_.empty()) {
            verifier = verifier.with_audience(audience_);
        }

        verifier.verify(decoded);

        ORES_LOG_SEV(lg(), trace) << "JWT token verified successfully";

        jwt_claims claims;

        if (decoded.has_subject()) {
            claims.subject = decoded.get_subject();
        }

        if (decoded.has_issuer()) {
            claims.issuer = decoded.get_issuer();
        }

        if (decoded.has_audience()) {
            auto aud_set = decoded.get_audience();
            if (!aud_set.empty()) {
                claims.audience = *aud_set.begin();
            }
        }

        if (decoded.has_expires_at()) {
            claims.expires_at = decoded.get_expires_at();
        }

        if (decoded.has_issued_at()) {
            claims.issued_at = decoded.get_issued_at();
        }

        if (decoded.has_payload_claim("roles")) {
            auto roles_claim = decoded.get_payload_claim("roles");
            auto roles_array = roles_claim.as_array();
            for (const auto& role : roles_array) {
                claims.roles.push_back(std::string(role.as_string()));
            }
        }

        if (decoded.has_payload_claim("username")) {
            claims.username = decoded.get_payload_claim("username").as_string();
        }

        if (decoded.has_payload_claim("email")) {
            claims.email = decoded.get_payload_claim("email").as_string();
        }

        if (decoded.has_payload_claim("session_id")) {
            claims.session_id = decoded.get_payload_claim("session_id").as_string();
        }

        if (decoded.has_payload_claim("session_start")) {
            auto start_ts = decoded.get_payload_claim("session_start").as_integer();
            claims.session_start_time = std::chrono::system_clock::from_time_t(start_ts);
        }

        if (decoded.has_payload_claim("tenant_id")) {
            claims.tenant_id = decoded.get_payload_claim("tenant_id").as_string();
        }

        if (decoded.has_payload_claim("party_id")) {
            claims.party_id = decoded.get_payload_claim("party_id").as_string();
        }

        if (decoded.has_payload_claim("visible_party_ids")) {
            auto vpids_claim = decoded.get_payload_claim("visible_party_ids");
            auto vpids_array = vpids_claim.as_array();
            for (const auto& v : vpids_array) {
                claims.visible_party_ids.push_back(std::string(v.as_string()));
            }
        }

        if (decoded.has_payload_claim("acting_from_tenant_id")) {
            claims.acting_from_tenant_id =
                decoded.get_payload_claim("acting_from_tenant_id").as_string();
        }

        // Absent on every token but a waiting account's, so a reader that does
        // not look for it is reading a session that was never narrower.
        if (decoded.has_payload_claim("awaiting_authorisation"))
            claims.awaiting_authorisation =
                decoded.get_payload_claim("awaiting_authorisation").as_boolean();

        if (decoded.has_payload_claim("act"))
            claims.act = decoded.get_payload_claim("act").as_string();
        if (decoded.has_payload_claim("grant_id"))
            claims.grant_id = decoded.get_payload_claim("grant_id").as_string();
        if (decoded.has_payload_claim("run_id"))
            claims.run_id = decoded.get_payload_claim("run_id").as_string();

        read_storage_grants(decoded, claims);

        ORES_LOG_SEV(lg(), debug) << "JWT claims extracted, subject: " << claims.subject
                                  << ", roles: " << claims.roles.size();

        return claims;

    } catch (const ::jwt::error::signature_verification_exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT signature verification failed: " << e.what();
        return std::unexpected(jwt_error::invalid_signature);

    } catch (const ::jwt::error::token_verification_exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT verification failed: " << e.what();

        // Map from the library's error code. The previous mapping searched
        // the message text for words such as "issuer" and "signature", and
        // jwt-cpp's messages do not contain them, so every specific code fell
        // through to invalid_token and the enum's named cases were
        // unreachable. The only claim values this component constrains are
        // the issuer and the audience, and the audience has a code of its
        // own, so a claim-value mismatch is an issuer mismatch.
        using verify_error = ::jwt::error::token_verification_error;
        switch (static_cast<verify_error>(e.code().value())) {
            case verify_error::token_expired:
                return std::unexpected(jwt_error::expired_token);
            case verify_error::missing_claim:
                return std::unexpected(jwt_error::missing_claims);
            case verify_error::audience_missmatch:
                return std::unexpected(jwt_error::invalid_audience);
            case verify_error::claim_value_missmatch:
                return std::unexpected(jwt_error::invalid_issuer);
            default:
                return std::unexpected(jwt_error::invalid_token);
        }

    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT decode error: " << e.what();
        return std::unexpected(jwt_error::invalid_token);
    }
}

std::expected<jwt_claims, jwt_error>
jwt_authenticator::validate_allow_expired(const std::string& token) const {

    if (!configured_) {
        ORES_LOG_SEV(lg(), error) << "JWT authenticator not configured";
        return std::unexpected(jwt_error::invalid_token);
    }

    ORES_LOG_SEV(lg(), trace) << "Validating JWT token (allow expired)";

    try {
        auto decoded = ::jwt::decode<json_traits>(token);

        // Build verifier with a very large leeway so expired tokens are accepted.
        // The signature is still verified — only the expiry check is relaxed.
        // leeway() takes a size_t count of seconds; 3153600000 = 100 years.
        constexpr size_t max_leeway_s = 3153600000UL;

        auto verifier = ::jwt::verify<json_traits>().leeway(max_leeway_s);

        switch (algorithm_) {
            case algorithm_type::hs256:
                verifier = verifier.allow_algorithm(::jwt::algorithm::hs256{secret_});
                break;
            case algorithm_type::rs256_signer:
                verifier = verifier.allow_algorithm(
                    ::jwt::algorithm::rs256(public_key_, private_key_, "", ""));
                break;
            case algorithm_type::rs256_verifier:
                verifier =
                    verifier.allow_algorithm(::jwt::algorithm::rs256(public_key_, "", "", ""));
                break;
        }

        if (!issuer_.empty())
            verifier = verifier.with_issuer(issuer_);

        if (!audience_.empty())
            verifier = verifier.with_audience(audience_);

        verifier.verify(decoded);

        // Re-use validate() to extract claims now that the token is accepted.
        // Call validate_allow_expired recursively would loop; instead inline
        // the claims extraction (same as in validate()).
        jwt_claims claims;

        if (decoded.has_subject())
            claims.subject = decoded.get_subject();
        if (decoded.has_issuer())
            claims.issuer = decoded.get_issuer();
        if (decoded.has_audience()) {
            auto aud_set = decoded.get_audience();
            if (!aud_set.empty())
                claims.audience = *aud_set.begin();
        }
        if (decoded.has_expires_at())
            claims.expires_at = decoded.get_expires_at();
        if (decoded.has_issued_at())
            claims.issued_at = decoded.get_issued_at();

        if (decoded.has_payload_claim("roles")) {
            for (const auto& r : decoded.get_payload_claim("roles").as_array())
                claims.roles.push_back(std::string(r.as_string()));
        }
        if (decoded.has_payload_claim("username"))
            claims.username = decoded.get_payload_claim("username").as_string();
        if (decoded.has_payload_claim("email"))
            claims.email = decoded.get_payload_claim("email").as_string();
        if (decoded.has_payload_claim("session_id"))
            claims.session_id = decoded.get_payload_claim("session_id").as_string();
        if (decoded.has_payload_claim("session_start")) {
            auto ts = decoded.get_payload_claim("session_start").as_integer();
            claims.session_start_time = std::chrono::system_clock::from_time_t(ts);
        }
        if (decoded.has_payload_claim("tenant_id"))
            claims.tenant_id = decoded.get_payload_claim("tenant_id").as_string();
        if (decoded.has_payload_claim("party_id"))
            claims.party_id = decoded.get_payload_claim("party_id").as_string();
        if (decoded.has_payload_claim("visible_party_ids")) {
            for (const auto& v : decoded.get_payload_claim("visible_party_ids").as_array())
                claims.visible_party_ids.push_back(std::string(v.as_string()));
        }
        if (decoded.has_payload_claim("acting_from_tenant_id"))
            claims.acting_from_tenant_id =
                decoded.get_payload_claim("acting_from_tenant_id").as_string();
        if (decoded.has_payload_claim("awaiting_authorisation"))
            claims.awaiting_authorisation =
                decoded.get_payload_claim("awaiting_authorisation").as_boolean();
        if (decoded.has_payload_claim("act"))
            claims.act = decoded.get_payload_claim("act").as_string();
        if (decoded.has_payload_claim("grant_id"))
            claims.grant_id = decoded.get_payload_claim("grant_id").as_string();
        if (decoded.has_payload_claim("run_id"))
            claims.run_id = decoded.get_payload_claim("run_id").as_string();

        read_storage_grants(decoded, claims);

        ORES_LOG_SEV(lg(), debug) << "JWT claims extracted (allow expired), subject: "
                                  << claims.subject;

        return claims;

    } catch (const ::jwt::error::signature_verification_exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT signature verification failed: " << e.what();
        return std::unexpected(jwt_error::invalid_signature);

    } catch (const ::jwt::error::token_verification_exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT verification failed: " << e.what();

        using verify_error = ::jwt::error::token_verification_error;
        switch (static_cast<verify_error>(e.code().value())) {
            case verify_error::token_expired:
                return std::unexpected(jwt_error::expired_token);
            case verify_error::missing_claim:
                return std::unexpected(jwt_error::missing_claims);
            case verify_error::audience_missmatch:
                return std::unexpected(jwt_error::invalid_audience);
            case verify_error::claim_value_missmatch:
                return std::unexpected(jwt_error::invalid_issuer);
            default:
                return std::unexpected(jwt_error::invalid_token);
        }

    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "JWT decode error: " << e.what();
        return std::unexpected(jwt_error::invalid_token);
    }
}

std::optional<std::string> jwt_authenticator::create_token(const jwt_claims& claims) const {

    if (!configured_) {
        ORES_LOG_SEV(lg(), error) << "JWT authenticator not configured";
        return std::nullopt;
    }

    if (algorithm_ == algorithm_type::rs256_verifier) {
        ORES_LOG_SEV(lg(), error) << "Token creation not supported on RS256 verifier instance";
        return std::nullopt;
    }

    ORES_LOG_SEV(lg(), trace) << "Creating JWT token for subject: " << claims.subject;

    try {
        auto token = ::jwt::create<json_traits>()
                         .set_type("JWT")
                         .set_subject(claims.subject)
                         .set_issued_at(claims.issued_at)
                         .set_expires_at(claims.expires_at);

        if (!claims.issuer.empty()) {
            token = token.set_issuer(claims.issuer);
        } else if (!issuer_.empty()) {
            token = token.set_issuer(issuer_);
        }

        if (!claims.audience.empty()) {
            token = token.set_audience(claims.audience);
        } else if (!audience_.empty()) {
            token = token.set_audience(audience_);
        }

        if (!claims.roles.empty()) {
            boost::json::array roles_array;
            for (const auto& role : claims.roles) {
                roles_array.push_back(boost::json::value(role));
            }
            token = token.set_payload_claim("roles", ::jwt::basic_claim<json_traits>(roles_array));
        }

        if (claims.username) {
            token = token.set_payload_claim(
                "username", ::jwt::basic_claim<json_traits>(std::string(*claims.username)));
        }

        if (claims.email) {
            token = token.set_payload_claim(
                "email", ::jwt::basic_claim<json_traits>(std::string(*claims.email)));
        }

        if (claims.session_id) {
            token = token.set_payload_claim(
                "session_id", ::jwt::basic_claim<json_traits>(std::string(*claims.session_id)));
        }

        if (claims.session_start_time) {
            auto start_ts = std::chrono::system_clock::to_time_t(*claims.session_start_time);
            token = token.set_payload_claim(
                "session_start", ::jwt::basic_claim<json_traits>(boost::json::value(start_ts)));
        }

        if (claims.tenant_id) {
            token = token.set_payload_claim(
                "tenant_id", ::jwt::basic_claim<json_traits>(std::string(*claims.tenant_id)));
        }

        if (claims.party_id) {
            token = token.set_payload_claim(
                "party_id", ::jwt::basic_claim<json_traits>(std::string(*claims.party_id)));
        }

        if (!claims.visible_party_ids.empty()) {
            boost::json::array vpids_array;
            for (const auto& pid : claims.visible_party_ids) {
                vpids_array.push_back(boost::json::value(pid));
            }
            token = token.set_payload_claim("visible_party_ids",
                                            ::jwt::basic_claim<json_traits>(vpids_array));
        }

        if (claims.acting_from_tenant_id) {
            token = token.set_payload_claim(
                "acting_from_tenant_id",
                ::jwt::basic_claim<json_traits>(std::string(*claims.acting_from_tenant_id)));
        }

        if (claims.awaiting_authorisation) {
            token = token.set_payload_claim(
                "awaiting_authorisation",
                ::jwt::basic_claim<json_traits>(json_traits::value_type(true)));
        }

        if (claims.act) {
            token = token.set_payload_claim(
                "act", ::jwt::basic_claim<json_traits>(std::string(*claims.act)));
        }

        if (claims.grant_id) {
            token = token.set_payload_claim(
                "grant_id", ::jwt::basic_claim<json_traits>(std::string(*claims.grant_id)));
        }

        if (claims.run_id) {
            token = token.set_payload_claim(
                "run_id", ::jwt::basic_claim<json_traits>(std::string(*claims.run_id)));
        }

        if (!claims.storage_grants.empty()) {
            boost::json::array grants;
            for (const auto& grant : claims.storage_grants) {
                boost::json::object entry;
                entry["bucket"] = grant.bucket;
                entry["prefix"] = grant.key_prefix;
                entry["op"] = grant.op;
                grants.push_back(std::move(entry));
            }
            token =
                token.set_payload_claim("storage_grants", ::jwt::basic_claim<json_traits>(grants));
        }

        std::string signed_token;
        if (algorithm_ == algorithm_type::hs256) {
            signed_token = token.sign(::jwt::algorithm::hs256{secret_});
        } else {
            // rs256_signer
            signed_token = token.sign(::jwt::algorithm::rs256("", private_key_, "", ""));
        }

        ORES_LOG_SEV(lg(), debug) << "JWT token created successfully";
        return signed_token;

    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "JWT token creation failed: " << e.what();
        return std::nullopt;
    }
}

std::string to_string(jwt_error error) {
    switch (error) {
        case jwt_error::invalid_token:
            return "Invalid token";
        case jwt_error::expired_token:
            return "Token has expired";
        case jwt_error::invalid_signature:
            return "Invalid signature";
        case jwt_error::missing_claims:
            return "Missing required claims";
        case jwt_error::invalid_issuer:
            return "Invalid issuer";
        case jwt_error::invalid_audience:
            return "Invalid audience";
        default:
            return "Unknown error";
    }
}

std::string jwt_authenticator::get_public_key_pem() const {
    if (algorithm_ != algorithm_type::rs256_signer || private_key_.empty())
        return {};

    BIO* bio = BIO_new_mem_buf(private_key_.data(), static_cast<int>(private_key_.size()));
    if (!bio)
        return {};

    EVP_PKEY* pkey = PEM_read_bio_PrivateKey(bio, nullptr, nullptr, nullptr);
    BIO_free(bio);
    if (!pkey)
        return {};

    BIO* pub_bio = BIO_new(BIO_s_mem());
    if (!pub_bio) {
        EVP_PKEY_free(pkey);
        return {};
    }

    PEM_write_bio_PUBKEY(pub_bio, pkey);
    EVP_PKEY_free(pkey);

    BUF_MEM* bptr;
    BIO_get_mem_ptr(pub_bio, &bptr);
    std::string result(bptr->data, bptr->length);
    BIO_free(pub_bio);

    return result;
}

}
