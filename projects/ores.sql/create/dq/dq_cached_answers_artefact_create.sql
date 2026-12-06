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
 * Cached answers: a publisher's answers, kept exactly as its API sent them.
 *
 * A cache dataset holds one row per answer: the request that produced it, the
 * first and last day it holds a value of, the body byte for byte, and the
 * body's sha256. No row holds a parsed, rebased, inverted or rounded value,
 * because the official adapter replays each body through the parser and the
 * ingest a live read uses, and the ingest is the one writer of a fixing.
 *
 * The check on the digest refuses a body that is not the one the download
 * recorded, so a snapshot that was edited, truncated or re-encoded fails when
 * it loads rather than when a value is read.
 */

create table if not exists "ores_dq_cached_answers_artefact_tbl" (
    "dataset_id" uuid not null,
    "tenant_id" uuid not null,
    "row_id" uuid not null default gen_random_uuid(),
    "request" text not null,
    "first_date" date not null,
    "last_date" date not null,
    "body" text not null,
    "sha256" text not null,
    "fetched_at" timestamp with time zone not null,
    check ("request" <> ''),
    check ("first_date" <= "last_date"),
    check ("sha256" = encode(sha256(convert_to("body", 'UTF8')), 'hex')),
    primary key ("tenant_id", "row_id")
);

create unique index if not exists dq_cached_answers_artefact_dataset_first_idx
on ores_dq_cached_answers_artefact_tbl (tenant_id, dataset_id, first_date);

create index if not exists dq_cached_answers_artefact_dataset_last_idx
on ores_dq_cached_answers_artefact_tbl (tenant_id, dataset_id, last_date);

/**
 * The first answer of a cache dataset that holds a day from p_from to p_to.
 *
 * The read is where a cache's licence is checked: it raises, naming the
 * licence and its terms page, before any answer leaves the store. The answers
 * are the installation's, held in the system tenant, and every tenant reads
 * the same ones.
 */
create or replace function ores_dq_read_cached_answer_fn(
    p_dataset_code text,
    p_from date,
    p_to date
) returns table (
    request text,
    first_date date,
    last_date date,
    body text,
    sha256 text
) as $$
begin
    perform ores_dq_refuse_unaccepted_licences_fn(p_dataset_code);

    return query
    select a.request, a.first_date, a.last_date, a.body, a.sha256
    from ores_dq_cached_answers_artefact_tbl a
    join ores_dq_datasets_tbl d
      on d.id = a.dataset_id
     and d.tenant_id = a.tenant_id
    where d.code = p_dataset_code
      and d.tenant_id = ores_utility_system_tenant_id_fn()
      and d.valid_to = ores_utility_infinity_timestamp_fn()
      and a.last_date >= p_from
      and a.first_date <= p_to
    order by a.first_date
    limit 1;
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;
