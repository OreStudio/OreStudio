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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_VAULT_API_MESSAGING_SECRET_OPERATIONS_PROTOCOL_HPP
#define ORES_VAULT_API_MESSAGING_SECRET_OPERATIONS_PROTOCOL_HPP

#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.vault.api/export.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <map>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::vault::messaging {

/**
 * @brief Stores a new version of one secret, sealed to the vault.
 *
 * The value is sealed to the vault's transport public key, which the caller
 * reads from =vault.v1.ops.public_key=. The vault opens it with its own private
 * key, seals it again under the key encryption key and stores one row.
 */
struct write_secret_request {
    using response_type = struct write_secret_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.write";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string name;
    std::string owner;
    std::string sealed_value;

    friend bool operator==(const write_secret_request&, const write_secret_request&) = default;
};

struct write_secret_response {
    bool success = false;
    std::string message;
    std::string name;
    std::int32_t key_version = 0;

    friend bool operator==(const write_secret_response&, const write_secret_response&) = default;
};

/**
 * @brief Answers the metadata of one secret, and never its value.
 *
 * The read a screen and an operator use: it says that a value exists, who may
 * resolve it, under which key version and what the labels say it is, and it
 * answers no ciphertext.
 */
struct describe_secret_request {
    using response_type = struct describe_secret_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.describe";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string name;

    friend bool operator==(const describe_secret_request&,
                           const describe_secret_request&) = default;
};

struct describe_secret_response {
    bool success = false;
    std::string message;
    std::string name;
    std::string owner;
    std::int32_t key_version = 0;
    std::chrono::system_clock::time_point written_at;
    std::map<std::string, std::string> labels;

    friend bool operator==(const describe_secret_response&,
                           const describe_secret_response&) = default;
};

/**
 * @brief Replaces the labels of one secret, and touches no value.
 *
 * The act a person takes when a key they already hold needs saying what it is:
 * the value stays sealed and unread, and the whole set is replaced so that a
 * label removed from the set is removed from the row. An empty set clears every
 * label.
 */
struct label_secret_request {
    using response_type = struct label_secret_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.label";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string name;
    std::map<std::string, std::string> labels;

    friend bool operator==(const label_secret_request&, const label_secret_request&) = default;
};

struct label_secret_response {
    bool success = false;
    std::string message;
    std::string name;

    friend bool operator==(const label_secret_response&, const label_secret_response&) = default;
};

/**
 * @brief One secret as a list of them states it: the metadata a screen shows,
 * and no value.
 *
 * A browse answers these, and a folder is not one of them: a folder is a name
 * that the secrets under it share, and the vault keeps no row for it.
 */
struct secret_summary {
    std::string id;
    std::string name;
    std::string owner;
    std::string description;
    std::int32_t key_version = 0;
    std::string modified_by;
    std::string written_at;
    std::map<std::string, std::string> labels;

    friend bool operator==(const secret_summary&, const secret_summary&) = default;
};

/**
 * @brief One folder of the namespace, and what sits below it.
 *
 * The path ends in a slash, as a folder's name does, so a caller can tell a
 * folder from a secret by the name alone.
 */
struct browse_folder {
    std::string path;
    std::int32_t secrets = 0;

    friend bool operator==(const browse_folder&, const browse_folder&) = default;
};

/**
 * @brief Answers one level of the namespace, so a person walks a folder at a time.
 *
 * The read a screen needs to draw a namespace: the folders directly below a
 * path and the secrets that sit directly at it, never their children. An empty
 * path is the root.
 */
struct browse_secrets_request {
    using response_type = struct browse_secrets_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.browse";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string path;
    std::int32_t offset = 0;
    std::int32_t limit = 100;

    friend bool operator==(const browse_secrets_request&, const browse_secrets_request&) = default;
};

struct browse_secrets_response {
    bool success = false;
    std::string message;
    std::string path;
    std::vector<browse_folder> folders;
    std::vector<secret_summary> secrets;
    std::int32_t total = 0;

    friend bool operator==(const browse_secrets_response&,
                           const browse_secrets_response&) = default;
};

/**
 * @brief Answers one secret, sealed to the caller's registered key.
 *
 * The vault chooses the key from the subject in the verified token and never
 * from the request, so a caller cannot ask for a value sealed to somebody
 * else's key. A caller may resolve a secret it owns, and a caller whose token
 * carries =vault::secrets:resolve= may resolve any secret of its tenant: the
 * gateway holds that permission and asks as itself for a person, so the ask is
 * the person's and the audit records both acts.
 */
struct resolve_secret_request {
    using response_type = struct resolve_secret_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.resolve";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string name;

    friend bool operator==(const resolve_secret_request&, const resolve_secret_request&) = default;
};

struct resolve_secret_response {
    bool success = false;
    std::string message;
    std::string name;
    std::int32_t key_version = 0;
    std::string sealed_value;
    std::string subject;

    friend bool operator==(const resolve_secret_response&,
                           const resolve_secret_response&) = default;
};

/**
 * @brief Removes one secret.
 *
 * The use record outlives the row it describes, so the delete leaves its own row
 * in the record and nothing else behind.
 */
struct remove_secret_request {
    using response_type = struct remove_secret_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string name;

    friend bool operator==(const remove_secret_request&, const remove_secret_request&) = default;
};

struct remove_secret_response {
    bool success = false;
    std::string message;

    friend bool operator==(const remove_secret_response&, const remove_secret_response&) = default;
};

/**
 * @brief Re-wraps every secret of the tenant under a new key version.
 *
 * One audited act: every stored value is opened under the version that sealed it
 * and sealed again under the new one, and no plaintext leaves the process. A run
 * that fails part way leaves the rows it has not reached under the old version,
 * which is why every row records its own version.
 */
struct rotate_secrets_request {
    using response_type = struct rotate_secrets_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.rotate";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const rotate_secrets_request&, const rotate_secrets_request&) = default;
};

struct rotate_secrets_response {
    bool success = false;
    std::string message;
    std::int32_t rotated = 0;
    std::int32_t key_version = 0;

    friend bool operator==(const rotate_secrets_response&,
                           const rotate_secrets_response&) = default;
};

/**
 * @brief Answers the transport public key a caller seals a write to.
 *
 * A public key is not a secret and this read needs no permission beyond a
 * session: a caller cannot seal a value to the vault without it.
 */
struct vault_public_key_request {
    using response_type = struct vault_public_key_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.public_key";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const vault_public_key_request&,
                           const vault_public_key_request&) = default;
};

struct vault_public_key_response {
    bool success = false;
    std::string message;
    std::string public_key;

    friend bool operator==(const vault_public_key_response&,
                           const vault_public_key_response&) = default;
};

/**
 * @brief Issues the nonce a workload answers to prove which consumer it is.
 *
 * The caller holds no token yet: obtaining one is what the exchange makes
 * possible. The request therefore names the consumer, and the answer is sealed
 * to that consumer's registered key, so only the holder of the private half can
 * open it. A caller that names another consumer learns nothing.
 */
struct challenge_request {
    using response_type = struct challenge_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.challenge";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string consumer;

    friend bool operator==(const challenge_request&, const challenge_request&) = default;
};

struct challenge_response {
    bool success = false;
    std::string message;
    std::string challenge_id;
    std::string nonce;

    friend bool operator==(const challenge_response&, const challenge_response&) = default;
};

/**
 * @brief Answers a challenge and asks for the consumer's own secret.
 *
 * The answer is the nonce the challenge carried, sealed to the vault's
 * transport key under a context that names the consumer, the challenge and the
 * secret, so the vault knows which consumer proved itself and which secret the
 * proof was spent on. A challenge is good once.
 */
struct credential_request {
    using response_type = struct credential_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.credential";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string consumer;
    std::string challenge_id;
    std::string name;
    std::string sealed_answer;

    friend bool operator==(const credential_request&, const credential_request&) = default;
};

struct credential_response {
    bool success = false;
    std::string message;
    std::string name;
    std::int32_t key_version = 0;
    std::string sealed_value;

    friend bool operator==(const credential_response&, const credential_response&) = default;
};

/**
 * @brief Registers the caller's own public key, so that a resolve can seal to it.
 *
 * The row is about the caller and nobody else: the name is the subject the
 * verified token carries, never a field of this message, so a caller cannot
 * register a key for somebody else. It needs no permission beyond a session for
 * the same reason: the only consumer it can touch is itself.
 */
struct register_consumer_request {
    using response_type = struct register_consumer_response;
    static constexpr std::string_view nats_subject = "vault.v1.ops.register_consumer";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string public_key;

    friend bool operator==(const register_consumer_request&,
                           const register_consumer_request&) = default;
};

struct register_consumer_response {
    bool success = false;
    std::string message;

    friend bool operator==(const register_consumer_response&,
                           const register_consumer_response&) = default;
};

/**
 * @brief The members of write_secret_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<write_secret_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &write_secret_request::name},
        ::ores::utility::codec::field{"owner", &write_secret_request::owner},
        ::ores::utility::codec::field{"sealed_value", &write_secret_request::sealed_value},
    };
}

/**
 * @brief The members of write_secret_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<write_secret_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &write_secret_response::success},
        ::ores::utility::codec::field{"message", &write_secret_response::message},
        ::ores::utility::codec::field{"name", &write_secret_response::name},
        ::ores::utility::codec::field{"key_version", &write_secret_response::key_version},
    };
}

/**
 * @brief The members of describe_secret_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<describe_secret_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &describe_secret_request::name},
    };
}

/**
 * @brief The members of describe_secret_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<describe_secret_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &describe_secret_response::success},
        ::ores::utility::codec::field{"message", &describe_secret_response::message},
        ::ores::utility::codec::field{"name", &describe_secret_response::name},
        ::ores::utility::codec::field{"owner", &describe_secret_response::owner},
        ::ores::utility::codec::field{"key_version", &describe_secret_response::key_version},
        ::ores::utility::codec::field{"written_at", &describe_secret_response::written_at},
        ::ores::utility::codec::field{"labels", &describe_secret_response::labels},
    };
}

/**
 * @brief The members of label_secret_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<label_secret_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &label_secret_request::name},
        ::ores::utility::codec::field{"labels", &label_secret_request::labels},
    };
}

/**
 * @brief The members of label_secret_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<label_secret_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &label_secret_response::success},
        ::ores::utility::codec::field{"message", &label_secret_response::message},
        ::ores::utility::codec::field{"name", &label_secret_response::name},
    };
}

/**
 * @brief The members of secret_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<secret_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &secret_summary::id},
        ::ores::utility::codec::field{"name", &secret_summary::name},
        ::ores::utility::codec::field{"owner", &secret_summary::owner},
        ::ores::utility::codec::field{"description", &secret_summary::description},
        ::ores::utility::codec::field{"key_version", &secret_summary::key_version},
        ::ores::utility::codec::field{"modified_by", &secret_summary::modified_by},
        ::ores::utility::codec::field{"written_at", &secret_summary::written_at},
        ::ores::utility::codec::field{"labels", &secret_summary::labels},
    };
}

/**
 * @brief The members of browse_folder, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<browse_folder>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"path", &browse_folder::path},
        ::ores::utility::codec::field{"secrets", &browse_folder::secrets},
    };
}

/**
 * @brief The members of browse_secrets_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<browse_secrets_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"path", &browse_secrets_request::path},
        ::ores::utility::codec::field{"offset", &browse_secrets_request::offset},
        ::ores::utility::codec::field{"limit", &browse_secrets_request::limit},
    };
}

/**
 * @brief The members of browse_secrets_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<browse_secrets_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &browse_secrets_response::success},
        ::ores::utility::codec::field{"message", &browse_secrets_response::message},
        ::ores::utility::codec::field{"path", &browse_secrets_response::path},
        ::ores::utility::codec::field{"folders", &browse_secrets_response::folders},
        ::ores::utility::codec::field{"secrets", &browse_secrets_response::secrets},
        ::ores::utility::codec::field{"total", &browse_secrets_response::total},
    };
}

/**
 * @brief The members of resolve_secret_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_secret_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &resolve_secret_request::name},
    };
}

/**
 * @brief The members of resolve_secret_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_secret_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &resolve_secret_response::success},
        ::ores::utility::codec::field{"message", &resolve_secret_response::message},
        ::ores::utility::codec::field{"name", &resolve_secret_response::name},
        ::ores::utility::codec::field{"key_version", &resolve_secret_response::key_version},
        ::ores::utility::codec::field{"sealed_value", &resolve_secret_response::sealed_value},
        ::ores::utility::codec::field{"subject", &resolve_secret_response::subject},
    };
}

/**
 * @brief The members of remove_secret_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<remove_secret_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"name", &remove_secret_request::name},
    };
}

/**
 * @brief The members of remove_secret_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<remove_secret_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &remove_secret_response::success},
        ::ores::utility::codec::field{"message", &remove_secret_response::message},
    };
}

/**
 * @brief The members of rotate_secrets_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<rotate_secrets_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of rotate_secrets_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<rotate_secrets_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &rotate_secrets_response::success},
        ::ores::utility::codec::field{"message", &rotate_secrets_response::message},
        ::ores::utility::codec::field{"rotated", &rotate_secrets_response::rotated},
        ::ores::utility::codec::field{"key_version", &rotate_secrets_response::key_version},
    };
}

/**
 * @brief The members of vault_public_key_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vault_public_key_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of vault_public_key_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vault_public_key_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &vault_public_key_response::success},
        ::ores::utility::codec::field{"message", &vault_public_key_response::message},
        ::ores::utility::codec::field{"public_key", &vault_public_key_response::public_key},
    };
}

/**
 * @brief The members of challenge_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<challenge_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"consumer", &challenge_request::consumer},
    };
}

/**
 * @brief The members of challenge_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<challenge_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &challenge_response::success},
        ::ores::utility::codec::field{"message", &challenge_response::message},
        ::ores::utility::codec::field{"challenge_id", &challenge_response::challenge_id},
        ::ores::utility::codec::field{"nonce", &challenge_response::nonce},
    };
}

/**
 * @brief The members of credential_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<credential_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"consumer", &credential_request::consumer},
        ::ores::utility::codec::field{"challenge_id", &credential_request::challenge_id},
        ::ores::utility::codec::field{"name", &credential_request::name},
        ::ores::utility::codec::field{"sealed_answer", &credential_request::sealed_answer},
    };
}

/**
 * @brief The members of credential_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<credential_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &credential_response::success},
        ::ores::utility::codec::field{"message", &credential_response::message},
        ::ores::utility::codec::field{"name", &credential_response::name},
        ::ores::utility::codec::field{"key_version", &credential_response::key_version},
        ::ores::utility::codec::field{"sealed_value", &credential_response::sealed_value},
    };
}

/**
 * @brief The members of register_consumer_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<register_consumer_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"public_key", &register_consumer_request::public_key},
    };
}

/**
 * @brief The members of register_consumer_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<register_consumer_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &register_consumer_response::success},
        ::ores::utility::codec::field{"message", &register_consumer_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::write_secret_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::write_secret_request& v);
    static ores::vault::messaging::write_secret_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::write_secret_request& v);
    static ores::vault::messaging::write_secret_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::write_secret_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::write_secret_response& v);
    static ores::vault::messaging::write_secret_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::write_secret_response& v);
    static ores::vault::messaging::write_secret_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::describe_secret_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::describe_secret_request& v);
    static ores::vault::messaging::describe_secret_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::describe_secret_request& v);
    static ores::vault::messaging::describe_secret_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::describe_secret_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::describe_secret_response& v);
    static ores::vault::messaging::describe_secret_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::describe_secret_response& v);
    static ores::vault::messaging::describe_secret_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::label_secret_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::label_secret_request& v);
    static ores::vault::messaging::label_secret_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::label_secret_request& v);
    static ores::vault::messaging::label_secret_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::label_secret_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::label_secret_response& v);
    static ores::vault::messaging::label_secret_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::label_secret_response& v);
    static ores::vault::messaging::label_secret_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::secret_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::secret_summary& v);
    static ores::vault::messaging::secret_summary read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::secret_summary& v);
    static ores::vault::messaging::secret_summary read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::browse_folder> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::browse_folder& v);
    static ores::vault::messaging::browse_folder read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::browse_folder& v);
    static ores::vault::messaging::browse_folder read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::browse_secrets_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::browse_secrets_request& v);
    static ores::vault::messaging::browse_secrets_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::browse_secrets_request& v);
    static ores::vault::messaging::browse_secrets_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::browse_secrets_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::browse_secrets_response& v);
    static ores::vault::messaging::browse_secrets_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::browse_secrets_response& v);
    static ores::vault::messaging::browse_secrets_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::resolve_secret_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::resolve_secret_request& v);
    static ores::vault::messaging::resolve_secret_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::resolve_secret_request& v);
    static ores::vault::messaging::resolve_secret_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::resolve_secret_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::resolve_secret_response& v);
    static ores::vault::messaging::resolve_secret_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::resolve_secret_response& v);
    static ores::vault::messaging::resolve_secret_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::remove_secret_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::remove_secret_request& v);
    static ores::vault::messaging::remove_secret_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::remove_secret_request& v);
    static ores::vault::messaging::remove_secret_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::remove_secret_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::remove_secret_response& v);
    static ores::vault::messaging::remove_secret_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::remove_secret_response& v);
    static ores::vault::messaging::remove_secret_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::rotate_secrets_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::rotate_secrets_request& v);
    static ores::vault::messaging::rotate_secrets_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::rotate_secrets_request& v);
    static ores::vault::messaging::rotate_secrets_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::rotate_secrets_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::rotate_secrets_response& v);
    static ores::vault::messaging::rotate_secrets_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::rotate_secrets_response& v);
    static ores::vault::messaging::rotate_secrets_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::vault_public_key_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::vault_public_key_request& v);
    static ores::vault::messaging::vault_public_key_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::vault_public_key_request& v);
    static ores::vault::messaging::vault_public_key_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::vault_public_key_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::vault_public_key_response& v);
    static ores::vault::messaging::vault_public_key_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::vault_public_key_response& v);
    static ores::vault::messaging::vault_public_key_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::challenge_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::challenge_request& v);
    static ores::vault::messaging::challenge_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::challenge_request& v);
    static ores::vault::messaging::challenge_request read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::challenge_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::challenge_response& v);
    static ores::vault::messaging::challenge_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::challenge_response& v);
    static ores::vault::messaging::challenge_response read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::credential_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::credential_request& v);
    static ores::vault::messaging::credential_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::credential_request& v);
    static ores::vault::messaging::credential_request read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::credential_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::credential_response& v);
    static ores::vault::messaging::credential_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::credential_response& v);
    static ores::vault::messaging::credential_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::register_consumer_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::register_consumer_request& v);
    static ores::vault::messaging::register_consumer_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::register_consumer_request& v);
    static ores::vault::messaging::register_consumer_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_VAULT_API_EXPORT wire_traits<ores::vault::messaging::register_consumer_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::vault::messaging::register_consumer_response& v);
    static ores::vault::messaging::register_consumer_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::vault::messaging::register_consumer_response& v);
    static ores::vault::messaging::register_consumer_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
