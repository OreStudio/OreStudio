/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
/**
 * @brief Stores a new version of one secret, sealed to the vault.
 *
 * The value is sealed to the vault's transport public key, which the caller
 * reads from =vault.v1.ops.public_key=. The vault opens it with its own private
 * key, seals it again under the key encryption key and stores one row.
 */
export interface WriteSecretRequest {
    name: string;
    owner: string;
    sealed_value: string;
}

export interface WriteSecretResponse {
    success: boolean;
    message: string;
    name: string;
    key_version: number;
}

/**
 * @brief Answers the metadata of one secret, and never its value.
 *
 * The read a screen and an operator use: it says that a value exists, who may
 * resolve it, under which key version and what the labels say it is, and it
 * answers no ciphertext.
 */
export interface DescribeSecretRequest {
    name: string;
}

export interface DescribeSecretResponse {
    success: boolean;
    message: string;
    name: string;
    owner: string;
    key_version: number;
    written_at: string;
    labels: Record<string, string>;
}

/**
 * @brief Replaces the labels of one secret, and touches no value.
 *
 * The act a person takes when a key they already hold needs saying what it is:
 * the value stays sealed and unread, and the whole set is replaced so that a
 * label removed from the set is removed from the row. An empty set clears every
 * label.
 */
export interface LabelSecretRequest {
    name: string;
    labels: Record<string, string>;
}

export interface LabelSecretResponse {
    success: boolean;
    message: string;
    name: string;
}

/**
 * @brief One secret as a list of them states it: the metadata a screen shows,
 * and no value.
 *
 * A browse answers these, and a folder is not one of them: a folder is a name
 * that the secrets under it share, and the vault keeps no row for it.
 */
export interface SecretSummary {
    id: string;
    name: string;
    owner: string;
    description: string;
    key_version: number;
    modified_by: string;
    written_at: string;
    labels: Record<string, string>;
}

/**
 * @brief One folder of the namespace, and what sits below it.
 *
 * The path ends in a slash, as a folder's name does, so a caller can tell a
 * folder from a secret by the name alone.
 */
export interface BrowseFolder {
    path: string;
    secrets: number;
}

/**
 * @brief Answers one level of the namespace, so a person walks a folder at a time.
 *
 * The read a screen needs to draw a namespace: the folders directly below a
 * path and the secrets that sit directly at it, never their children. An empty
 * path is the root.
 */
export interface BrowseSecretsRequest {
    path: string;
    offset: number;
    limit: number;
}

export interface BrowseSecretsResponse {
    success: boolean;
    message: string;
    path: string;
    folders: BrowseFolder[];
    secrets: SecretSummary[];
    total: number;
}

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
export interface ResolveSecretRequest {
    name: string;
}

export interface ResolveSecretResponse {
    success: boolean;
    message: string;
    name: string;
    key_version: number;
    sealed_value: string;
    subject: string;
}

/**
 * @brief Removes one secret.
 *
 * The use record outlives the row it describes, so the delete leaves its own row
 * in the record and nothing else behind.
 */
export interface RemoveSecretRequest {
    name: string;
}

export interface RemoveSecretResponse {
    success: boolean;
    message: string;
}

/**
 * @brief Re-wraps every secret of the tenant under a new key version.
 *
 * One audited act: every stored value is opened under the version that sealed it
 * and sealed again under the new one, and no plaintext leaves the process. A run
 * that fails part way leaves the rows it has not reached under the old version,
 * which is why every row records its own version.
 */
export interface RotateSecretsRequest {}

export interface RotateSecretsResponse {
    success: boolean;
    message: string;
    rotated: number;
    key_version: number;
}

/**
 * @brief Answers the transport public key a caller seals a write to.
 *
 * A public key is not a secret and this read needs no permission beyond a
 * session: a caller cannot seal a value to the vault without it.
 */
export interface VaultPublicKeyRequest {}

export interface VaultPublicKeyResponse {
    success: boolean;
    message: string;
    public_key: string;
}

/**
 * @brief Issues the nonce a workload answers to prove which consumer it is.
 *
 * The caller holds no token yet: obtaining one is what the exchange makes
 * possible. The request therefore names the consumer, and the answer is sealed
 * to that consumer's registered key, so only the holder of the private half can
 * open it. A caller that names another consumer learns nothing.
 */
export interface ChallengeRequest {
    consumer: string;
}

export interface ChallengeResponse {
    success: boolean;
    message: string;
    challenge_id: string;
    nonce: string;
}

/**
 * @brief Answers a challenge and asks for the consumer's own secret.
 *
 * The answer is the nonce the challenge carried, sealed to the vault's
 * transport key under a context that names the consumer, the challenge and the
 * secret, so the vault knows which consumer proved itself and which secret the
 * proof was spent on. A challenge is good once.
 */
export interface CredentialRequest {
    consumer: string;
    challenge_id: string;
    name: string;
    sealed_answer: string;
}

export interface CredentialResponse {
    success: boolean;
    message: string;
    name: string;
    key_version: number;
    sealed_value: string;
}

/**
 * @brief Registers the caller's own public key, so that a resolve can seal to it.
 *
 * The row is about the caller and nobody else: the name is the subject the
 * verified token carries, never a field of this message, so a caller cannot
 * register a key for somebody else. It needs no permission beyond a session for
 * the same reason: the only consumer it can touch is itself.
 */
export interface RegisterConsumerRequest {
    public_key: string;
}

export interface RegisterConsumerResponse {
    success: boolean;
    message: string;
}

export const subjects = {
    write_secret_request: 'vault.v1.ops.write',
    describe_secret_request: 'vault.v1.ops.describe',
    label_secret_request: 'vault.v1.ops.label',
    browse_secrets_request: 'vault.v1.ops.browse',
    resolve_secret_request: 'vault.v1.ops.resolve',
    remove_secret_request: 'vault.v1.ops.delete',
    rotate_secrets_request: 'vault.v1.ops.rotate',
    vault_public_key_request: 'vault.v1.ops.public_key',
    challenge_request: 'vault.v1.ops.challenge',
    credential_request: 'vault.v1.ops.credential',
    register_consumer_request: 'vault.v1.ops.register_consumer',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    write_secret_request: true,
    describe_secret_request: true,
    label_secret_request: true,
    browse_secrets_request: true,
    resolve_secret_request: true,
    remove_secret_request: true,
    rotate_secrets_request: true,
    vault_public_key_request: true,
    challenge_request: true,
    credential_request: true,
    register_consumer_request: true,
} as const;
