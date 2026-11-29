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

import { z } from 'zod';
import { request } from './transport.js';

/**
 * The vault screens' reads and writes.
 *
 * The four doors are the gateway's own and none of them is generated: a write
 * hands the gateway a value it seals to the vault's transport key before the
 * value leaves it, and a reveal is an ask the vault records against the person
 * who made it. The list and the record carry no value at all.
 *
 * A row is typed from the wire's own field names, because they are the keys the
 * codec writes; the only row this client drops is the stored ciphertext, which
 * no screen has any use for.
 */

/** The outcome a read states when it has nothing else to say. */
export interface VaultResult {
    readonly outcome:
        'ok' | 'invalid' | 'denied' | 'missing' | 'conflict' | 'unavailable' | 'failed';
    readonly code: string;
    readonly message: string;
}

/** One secret as a browse of its level carries it: what the vault holds, never a value. */
export interface VaultSecret {
    readonly id: string;
    readonly name: string;
    readonly owner: string;
    readonly description: string;
    readonly key_version: number;
    readonly modified_by: string;
    readonly written_at: string;
    readonly labels: Labels;
}

/**
 * One folder of the vault's namespace, and what sits below it.
 *
 * A folder is a name that the secrets under it share: the vault keeps no row for
 * one, and the path always ends in a slash so a folder reads apart from a secret.
 */
export interface VaultFolder {
    readonly path: string;
    readonly secrets: number;
}

/** One level of the namespace: the folders below it and the secrets that sit at it. */
export interface VaultLevel {
    readonly path: string;
    readonly folders: readonly VaultFolder[];
    readonly secrets: readonly VaultSecret[];
    readonly total: number;
}

/**
 * What a secret is, as key and value pairs.
 *
 * A name says where a secret lives and a label says what it is, so a family of
 * keys shares a path and a set of labels. A label is stored beside the value and
 * is sealed with nothing: it is what a person reads and groups on, and it is
 * never the value.
 */
export type Labels = Readonly<Record<string, string>>;

/** The record of one secret: the metadata a person reads before asking for the value. */
export interface SecretDescription {
    readonly name: string;
    readonly owner: string;
    readonly key_version: number;
    readonly written_at: string;
    readonly labels: Labels;
}

/** One consumer: a service the vault may seal a value to. */
export interface VaultConsumer {
    readonly id: string;
    readonly name: string;
    readonly actor: string;
    readonly public_key: string;
    readonly is_enabled: boolean;
    readonly description: string;
    readonly recorded_at: string;
}

/** The answer to a reveal, and the version it came from. */
export interface SecretReveal {
    readonly name: string;
    readonly key_version: number;
    readonly value: string;
}

/** What a write states once the vault has stored the version. */
export interface SecretWrite {
    readonly name: string;
    readonly key_version: number;
}

const resultSchema = z.object({
    outcome: z.enum(['ok', 'invalid', 'denied', 'missing', 'conflict', 'unavailable', 'failed']),
    code: z.string(),
    message: z.string(),
});

const labelsSchema = z.record(z.string(), z.string());

const secretSchema = z.looseObject({
    id: z.string(),
    name: z.string(),
    owner: z.string(),
    description: z.string(),
    key_version: z.int(),
    modified_by: z.string(),
    written_at: z.string(),
    labels: labelsSchema,
});

const folderSchema = z.looseObject({
    path: z.string(),
    secrets: z.int(),
});

const consumerSchema = z.looseObject({
    id: z.string(),
    name: z.string(),
    actor: z.string(),
    public_key: z.string(),
    is_enabled: z.boolean(),
    description: z.string(),
    recorded_at: z.string(),
});

/** Throws the vault's own sentence when a read states something other than ok. */
function unlessOk(answer: { result: VaultResult }): void {
    if (answer.result.outcome !== 'ok') {
        throw new Error(answer.result.message);
    }
}

/**
 * One level of the vault's namespace.
 *
 * A secret's name is a path, so a screen shows one level at a time: the folders
 * directly below the path and the secrets that sit at it. The path ends in a
 * slash, and an empty path is the root.
 */
export async function browseSecrets(path = '', offset = 0, limit = 100): Promise<VaultLevel> {
    const query = `path=${encodeURIComponent(path)}&offset=${offset}&limit=${limit}`;
    const page = await request(`/api/v1/vault/secrets?${query}`, { method: 'GET' });
    const answer = z
        .object({
            success: z.boolean(),
            message: z.string(),
            path: z.string(),
            folders: z.array(folderSchema),
            secrets: z.array(secretSchema),
            total: z.int(),
        })
        .parse(page);
    if (!answer.success) {
        throw new Error(answer.message);
    }
    return {
        path: answer.path,
        folders: answer.folders,
        secrets: answer.secrets,
        total: answer.total,
    };
}

/**
 * The record of one secret.
 *
 * The door answers the metadata and never the value: a screen that shows a
 * secret is showing what the vault holds, and the value is a separate ask.
 */
export async function describeSecret(name: string): Promise<SecretDescription> {
    const page = await request(`/api/v1/vault/secrets/${encodeURIComponent(name)}`, {
        method: 'GET',
    });
    const answer = z
        .object({
            success: z.boolean(),
            message: z.string(),
            name: z.string(),
            owner: z.string(),
            key_version: z.int(),
            written_at: z.string(),
            labels: labelsSchema,
        })
        .parse(page);
    if (!answer.success) {
        throw new Error(answer.message);
    }
    return {
        name: answer.name,
        owner: answer.owner,
        key_version: answer.key_version,
        written_at: answer.written_at,
        labels: answer.labels,
    };
}

/**
 * One version of a secret's record.
 *
 * The versions are the record's own history: each says when it was recorded,
 * which key version sealed the value, who wrote it and what it said it was. A
 * version never carries the value.
 */
export interface VaultSecretVersion {
    /** When the version was recorded, in the wire's own timestamp. */
    readonly version: string;
    readonly key_version: number;
    readonly modified_by: string;
    readonly performed_by: string;
    readonly description: string;
    readonly change_commentary: string;
    readonly labels: Labels;
}

/** The versions of one secret, newest first. */
export async function secretVersions(
    name: string,
    offset = 0,
    limit = 100,
): Promise<readonly VaultSecretVersion[]> {
    const page = await request(
        `/api/v1/vault/secrets/${encodeURIComponent(name)}/versions?offset=${offset}&limit=${limit}`,
        { method: 'GET' },
    );
    const answer = z
        .object({
            versions: z.array(
                z.object({
                    version: z.string(),
                    key_version: z.int(),
                    modified_by: z.string(),
                    performed_by: z.string(),
                    description: z.string(),
                    change_commentary: z.string(),
                    labels: labelsSchema,
                }),
            ),
            total: z.int(),
        })
        .parse(page);
    return answer.versions;
}

/**
 * Ask the vault for one value.
 *
 * The ask is the act the audit records: the gateway resolves as itself because
 * it holds the key the answer is sealed to, and the vault records the person
 * whose permission let the ask happen.
 */
export async function revealSecret(name: string): Promise<SecretReveal> {
    const page = await request(`/api/v1/vault/secrets/${encodeURIComponent(name)}/value`, {
        method: 'GET',
    });
    return z.object({ name: z.string(), key_version: z.int(), value: z.string() }).parse(page);
}

/**
 * Write one version of a secret.
 *
 * The owner is the consumer the vault seals to and the only one that may resolve
 * the value. The value travels to the gateway, which seals it to the vault's
 * transport key, so the bus carries ciphertext and the vault never accepts a
 * plain value.
 */
export async function writeSecret(write: {
    readonly name: string;
    readonly owner: string;
    readonly value: string;
}): Promise<SecretWrite> {
    const page = await request('/api/v1/vault/secrets', {
        method: 'POST',
        body: JSON.stringify(write),
    });
    const answer = z
        .object({
            success: z.boolean(),
            message: z.string(),
            name: z.string(),
            key_version: z.int(),
        })
        .parse(page);
    if (!answer.success) {
        throw new Error(answer.message);
    }
    return { name: answer.name, key_version: answer.key_version };
}

/** Remove one secret, and the use record it leaves behind outlives it. */
export async function removeSecret(name: string): Promise<void> {
    const page = await request(`/api/v1/vault/secrets/${encodeURIComponent(name)}`, {
        method: 'DELETE',
    });
    const answer = z.object({ success: z.boolean(), message: z.string() }).parse(page);
    if (!answer.success) {
        throw new Error(answer.message);
    }
}

/**
 * Say what one secret is, without reading or changing its value.
 *
 * The whole set is replaced, so a label left out of @p labels leaves the row and
 * an empty set clears every label. The vault states what a label may be; the
 * dialog asks the same questions before it sends one, so a person reads the rule
 * while they type rather than after.
 */
export async function labelSecret(name: string, labels: Labels): Promise<void> {
    const page = await request(`/api/v1/vault/secrets/${encodeURIComponent(name)}/labels`, {
        method: 'PUT',
        body: JSON.stringify({ labels }),
    });
    const answer = z.object({ success: z.boolean(), message: z.string() }).parse(page);
    if (!answer.success) {
        throw new Error(answer.message);
    }
}

/** The services that may receive a secret, and whether each is enabled. */
export async function listConsumers(
    offset = 0,
    limit = 100,
): Promise<{ consumers: readonly VaultConsumer[]; total: number }> {
    const page = await request(`/api/v1/vault/consumers?offset=${offset}&limit=${limit}`, {
        method: 'GET',
    });
    const answer = z
        .object({
            result: resultSchema,
            consumers: z.array(consumerSchema),
            total: z.number(),
        })
        .parse(page);
    unlessOk(answer);
    return { consumers: answer.consumers, total: answer.total };
}

/**
 * Whether a name is a path the vault can group.
 *
 * A secret is named by a path so that a family of them shares a prefix, as a
 * key-value store does: =vendor/bloomberg/production/api_key=. Each segment is
 * lower case letters, digits and the separators a service name uses, so a name
 * that predates paths is one segment and still valid. The gateway refuses a name
 * that breaks the rule, and the dialog asks before it sends one.
 */
export function isSecretPath(name: string): boolean {
    if (name === '' || name.length > 255 || name.startsWith('/') || name.endsWith('/')) {
        return false;
    }
    return name.split('/').every((segment) => segment !== '' && /^[a-z0-9_.-]+$/.test(segment));
}

/** The part of a consumer's key that tells two of them apart, for a table cell. */
export function keyFingerprint(publicKey: string): string {
    return publicKey.length <= 12 ? publicKey : `${publicKey.slice(0, 12)}…`;
}

/** The bytes a string takes, which is the length the vault checks. */
function byteLength(value: string): number {
    return new TextEncoder().encode(value).length;
}

/** The most labels one secret carries, which is the vault's own limit. */
export const MAX_LABELS = 32;

/** The longest key a label has. */
export const MAX_LABEL_KEY = 64;

/** The longest value a label has. */
export const MAX_LABEL_VALUE = 256;

/**
 * Whether a label key is a word the vault groups on.
 *
 * The same alphabet as one segment of a name, because a label sits beside a path
 * and is read in the same column: lower case letters, digits and the separators
 * a service name uses. The vault refuses a key that breaks the rule, and the
 * dialog asks before it sends one.
 */
export function isLabelKey(key: string): boolean {
    return key !== '' && key.length <= MAX_LABEL_KEY && /^[a-z0-9_.-]+$/.test(key);
}

/**
 * Whether a label value is text a person can read.
 *
 * A value says what the secret is and never what it holds, so it is one line of
 * printable text and not a document.
 */
export function isLabelValue(value: string): boolean {
    // A non-ASCII value takes more bytes than characters, and the vault counts
    // bytes: a dialog that counted characters would accept what the vault refuses.
    return (
        value !== '' && byteLength(value) <= MAX_LABEL_VALUE && !/[\u0000-\u001f\u007f]/.test(value)
    );
}
