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
 * Assistant Turn Table
 *
 * A row is one exchange of a [[id:09EF8736-B2BA-4E07-9EEF-DD3F4DD44580][conversation]]: the question, the
 * operations the model was given, the answer and the reasoning as they stand, and
 * how the exchange ended. It is inserted as streaming when the question is
 * asked and settled once, as done, failed or stopped. A row left
 * streaming by a process that stopped stays streaming in the table: one
 * gateway cannot tell another's live stream from a dead one, so no process
 * settles another's row. A read states such a row as cut once it has gone
 * fifteen minutes without a change. A live stream cannot be silent that long,
 * because it fails after ten minutes without a line from the model.
 *
 * retrieval, done and failure hold the events the live stream sent, as
 * JSON text, so a restored conversation cannot differ from the one that streamed.
 *
 * Its tenant_id is an ordinary text column isolated by a policy in
 * iam_rls_policies_create.sql.
 *
 * The table is internal, so only the data layer and the SQL schema are generated.
 * The reads and the changes stay hand-written in assistant_conversation_store.
 */

create table if not exists "ores_iam_assistant_turns_tbl" (
    "tenant_id" text not null,
    "id" text not null,
    "conversation_id" text not null default '',
    "ord" integer not null default 0,
    "question" text not null default '',
    "asked_at" timestamp with time zone not null,
    "retrieval" text not null default '',
    "answer" text not null default '',
    "thought" text not null default '',
    "status" text not null default '',
    "done" text not null default '',
    "failure" text not null default '',
    "model" text not null default '',
    "updated_at" timestamp with time zone not null,
    primary key (tenant_id, id),
    check ("tenant_id" <> ''),
    check ("id" <> '')
);



create unique index if not exists assistant_turns_conversation_ord_idx
on "ores_iam_assistant_turns_tbl" (tenant_id, conversation_id, ord);

create index if not exists assistant_turns_streaming_idx
on "ores_iam_assistant_turns_tbl" (tenant_id, conversation_id)
where status = 'streaming';

create or replace function ores_iam_assistant_turns_insert_fn()
returns trigger as $$
declare
begin


    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_iam_assistant_turns_insert_trg
before insert on "ores_iam_assistant_turns_tbl"
for each row execute function ores_iam_assistant_turns_insert_fn();

