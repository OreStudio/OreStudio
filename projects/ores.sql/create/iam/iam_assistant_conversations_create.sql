/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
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
 * Template: sql_schema_domain_entity_create.mustache
 * To modify, update the template and regenerate.
 *
 * Assistant Conversation Table
 *
 * A row is one conversation of a person with the assistant. It belongs to the
 * tenant, the account and the party that the person acted for when it began, and
 * nobody else reads or deletes it: every statement of the store filters by the
 * three. Its exchanges are rows of [[id:D6C51E92-7AC7-4FA3-A896-9E58754CD874][ores.iam.assistant_turn]].
 *
 * Its tenant_id is an ordinary text column isolated by a policy in
 * iam_rls_policies_create.sql, as the agent call log is. Only ores.http writes
 * it, through a session of the conversation's own tenant.
 *
 * The table is internal, so only the data layer and the SQL schema are generated.
 * The reads and the changes stay hand-written in assistant_conversation_store.
 */

create table if not exists "ores_iam_assistant_conversations_tbl" (
    "tenant_id" text not null,
    "id" text not null,
    "party_id" text not null default '',
    "account_id" text not null default '',
    "title" text not null default '',
    "created_at" timestamp with time zone not null,
    "updated_at" timestamp with time zone not null,
    primary key (tenant_id, id),
    check ("tenant_id" <> ''),
    check ("id" <> '')
);



create index if not exists assistant_conversations_owner_idx
on "ores_iam_assistant_conversations_tbl" (tenant_id, account_id, party_id, updated_at desc);

create or replace function ores_iam_assistant_conversations_insert_fn()
returns trigger as $$
declare
begin


    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_iam_assistant_conversations_insert_trg
before insert on "ores_iam_assistant_conversations_tbl"
for each row execute function ores_iam_assistant_conversations_insert_fn();

