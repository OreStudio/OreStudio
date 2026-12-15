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
import type { DerivationMethodNote } from '../domain/derivation_method_note.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface DerivationMethodNoteKey {
    derivation_kind: string;
    method_version: number;
}

export interface DerivationMethodNoteWrite {
    derivation_kind: string;
    method_version: number;
    name: string;
    assumptions: string;
    fits: string;
    does_not_fit: string;
    initialisation: string;
    knowledge_page: string;
}

export interface DerivationMethodNoteChange {
    write: DerivationMethodNoteWrite;
    precondition: Precondition;
}

export interface DerivationMethodNoteRemoval {
    key: DerivationMethodNoteKey;
    precondition: Precondition;
}

export interface DerivationMethodNoteLookup {
    key: DerivationMethodNoteKey;
    derivation_method_note: DerivationMethodNote | null;
}

export interface DerivationMethodNoteEvent {
    event_id: string;
    key: DerivationMethodNoteKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface DerivationMethodNoteVersionKey {
    derivation_method_note: DerivationMethodNoteKey;
    version: number;
}

export interface DerivationMethodNoteVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListDerivationMethodNotesRequest {
    offset: number;
    limit: number;
    order: Order;
    as_of: string | null;
}

export interface ListDerivationMethodNotesResponse {
    result: Result;
    notes: DerivationMethodNote[];
    total: number;
}

export interface GetDerivationMethodNoteRequest {
    key: DerivationMethodNoteKey;
}

export interface GetDerivationMethodNoteResponse {
    result: Result;
    derivation_method_note: DerivationMethodNote | null;
}

export interface GetManyDerivationMethodNotesRequest {
    keys: DerivationMethodNoteKey[];
}

export interface GetManyDerivationMethodNotesResponse {
    result: Result;
    entries: DerivationMethodNoteLookup[];
}

export interface PutDerivationMethodNoteRequest {
    change: DerivationMethodNoteChange;
    intent: ChangeIntent;
}

export interface PutDerivationMethodNoteResponse {
    result: Result;
    derivation_method_note: DerivationMethodNote | null;
}

export interface PutManyDerivationMethodNotesRequest {
    changes: DerivationMethodNoteChange[];
    intent: ChangeIntent;
}

export interface PutManyDerivationMethodNotesResponse {
    result: Result;
    notes: DerivationMethodNote[];
}

export interface DeleteDerivationMethodNoteRequest {
    removal: DerivationMethodNoteRemoval;
    intent: ChangeIntent;
}

export interface DeleteDerivationMethodNoteResponse {
    result: Result;
}

export interface DeleteManyDerivationMethodNotesRequest {
    removals: DerivationMethodNoteRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyDerivationMethodNotesResponse {
    result: Result;
}

export interface ListDerivationMethodNoteVersionsRequest {
    key: DerivationMethodNoteKey;
    offset: number;
    limit: number;
    order: Order;
    filter: DerivationMethodNoteVersionsFilter | null;
}

export interface ListDerivationMethodNoteVersionsResponse {
    result: Result;
    versions: DerivationMethodNote[];
    total: number;
}

export interface GetDerivationMethodNoteVersionRequest {
    key: DerivationMethodNoteVersionKey;
}

export interface GetDerivationMethodNoteVersionResponse {
    result: Result;
    version: DerivationMethodNote | null;
}

export const subjects = {
    list_derivation_method_notes_request: 'refdata.v1.derivation_method_notes.list',
    get_derivation_method_note_request: 'refdata.v1.derivation_method_notes.get',
    get_many_derivation_method_notes_request: 'refdata.v1.derivation_method_notes.get_many',
    put_derivation_method_note_request: 'refdata.v1.derivation_method_notes.put',
    put_many_derivation_method_notes_request: 'refdata.v1.derivation_method_notes.put_many',
    delete_derivation_method_note_request: 'refdata.v1.derivation_method_notes.delete',
    delete_many_derivation_method_notes_request: 'refdata.v1.derivation_method_notes.delete_many',
    list_derivation_method_note_versions_request:
        'refdata.v1.derivation_method_notes_versions.list',
    get_derivation_method_note_version_request: 'refdata.v1.derivation_method_notes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_derivation_method_notes_request: true,
    get_derivation_method_note_request: true,
    get_many_derivation_method_notes_request: true,
    put_derivation_method_note_request: true,
    put_many_derivation_method_notes_request: true,
    delete_derivation_method_note_request: true,
    delete_many_derivation_method_notes_request: true,
    list_derivation_method_note_versions_request: true,
    get_derivation_method_note_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.derivation_method_notes.created',
    updated: 'refdata.v1.events.derivation_method_notes.updated',
    deleted: 'refdata.v1.events.derivation_method_notes.deleted',
} as const;
