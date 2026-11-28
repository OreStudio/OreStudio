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
 * Publication Table
 *
 * One act of publishing, as the act and not as the items it moved.
 *
 * A scheduled republication moves every curve a party has inside one clock minute,
 * and it does so through one call that holds the party, the account, one as-of and
 * the list of curves it publishes. None of that was recorded: each set stamped its
 * own published_at when its own apply committed, so the sets of one act could be
 * told apart only by reading the clock, and two acts in one minute could not be
 * told apart at all.
 *
 * This row states the act once. Every publish row of every kind names the
 * publication it belongs to, so the items of one act are a join rather than an
 * inference, a notice about the act is one notice, and the screen that lists what an
 * act published is a read of the sets that name it.
 *
 * It is a record and not a lifecycle: a row is written when the act first moves a
 * set and nothing edits it afterwards. The publisher and the instant are stamped on
 * the row rather than on each set, and a set keeps its own copy of both so that a
 * reader of a set alone still reads when and by whom it was published.
 */

create table if not exists "ores_marketdata_publications_tbl" (
    "id" uuid not null,
    "tenant_id" uuid not null,
    "version" integer not null,
    "party_id" uuid not null,
    "published_by" text not null,
    "published_at" timestamp with time zone not null,
    "as_of" timestamp with time zone not null,
    "origin_code" text not null,
    "modified_by" text not null,
    "performed_by" text not null,
    "acting_agent" text not null default '',
    "change_reason_code" text not null,
    "change_commentary" text not null,
    "valid_from" timestamp with time zone not null,
    "valid_to" timestamp with time zone not null,
    primary key (tenant_id, id, valid_from, valid_to),
    exclude using gist (
        tenant_id WITH =,
        id WITH =,
        tstzrange(valid_from, valid_to) WITH &&
    ),
    check ("valid_from" < "valid_to"),
    check ("id" <> ores_utility_nil_uuid_fn()),
    check ("party_id" <> ores_utility_nil_uuid_fn()),
    check ("published_by" <> ''),
    check ("origin_code" <> '')
);

-- Version uniqueness for optimistic concurrency
create unique index if not exists publications_version_uniq_idx
on "ores_marketdata_publications_tbl" (tenant_id, id, version)
where valid_to = ores_utility_infinity_timestamp_fn();

create unique index if not exists publications_id_uniq_idx
on "ores_marketdata_publications_tbl" (tenant_id, id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists publications_tenant_idx
on "ores_marketdata_publications_tbl" (tenant_id)
where valid_to = ores_utility_infinity_timestamp_fn();

create index if not exists publications_published_at_idx
on "ores_marketdata_publications_tbl" (published_at);

create index if not exists publications_party_idx
on "ores_marketdata_publications_tbl" (party_id);

create index if not exists publications_tenant_idx
on "ores_marketdata_publications_tbl" (tenant_id);

create or replace function ores_marketdata_publications_insert_fn()
returns trigger as $$
declare
    current_version integer;
begin
    -- Validate tenant_id
    NEW.tenant_id := ores_iam_validate_tenant_fn(NEW.tenant_id);

    -- Validate change_reason_code
    NEW.change_reason_code := ores_dq_validate_change_reason_fn(NEW.tenant_id, NEW.change_reason_code);

    -- The actor is validated before the version management and any parent
    -- touch below: the validator accepts a username only while a current
    -- account row holds it, and a self write retires that row.
    NEW.modified_by := ores_iam_validate_account_username_fn(NEW.modified_by);

    -- Version management
    select version into current_version
    from "ores_marketdata_publications_tbl"
    where tenant_id = NEW.tenant_id
      and id = NEW.id
      and valid_to = ores_utility_infinity_timestamp_fn()
    for update;

    if found then
        -- The write states what it believes about the row, and the store is
        -- what decides. Version zero means one thing: no current row exists.
        -- So a create that collides with a live row is refused here, for every
        -- client, rather than by a check each client has to remember.
        if NEW.version = 0 then
            if not ores_utility_version_replace_allowed_fn() then
                perform ores_outcome_raise_fn(
                    'already_exists',
                    'publication',
                    'id');
            end if;
        elsif NEW.version != current_version then
            perform ores_outcome_raise_fn(
                'version_conflict',
                'publication',
                'id',
                NEW.version::text,
                current_version::text);
        end if;
        NEW.version = current_version + 1;
        -- clock_timestamp(), not current_timestamp: current_timestamp is
        -- frozen for the whole transaction, so a same-transaction
        -- multi-write to this row (e.g. a composite entity's parent
        -- touched twice by two different children in one transaction)
        -- would collide with itself. clock_timestamp() always advances.
        update "ores_marketdata_publications_tbl"
        set valid_to = clock_timestamp()
        where tenant_id = NEW.tenant_id
          and id = NEW.id
          and valid_to = ores_utility_infinity_timestamp_fn()
          and valid_from < clock_timestamp();
    else
        NEW.version = 1;
    end if;

    NEW.valid_from = clock_timestamp();
    NEW.valid_to = ores_utility_infinity_timestamp_fn();
    NEW.performed_by = coalesce(ores_iam_current_service_fn(), current_user);
    NEW.acting_agent = coalesce(ores_iam_current_agent_fn(), '');

    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_marketdata_publications_insert_trg
before insert on "ores_marketdata_publications_tbl"
for each row execute function ores_marketdata_publications_insert_fn();

create or replace rule ores_marketdata_publications_delete_rule as
on delete to "ores_marketdata_publications_tbl" do instead (
    update "ores_marketdata_publications_tbl"
    set valid_to = clock_timestamp()
    where tenant_id = OLD.tenant_id
      and id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn();
);

-- =============================================================================
-- Row-level security: tenant isolation for Publication
-- =============================================================================
alter table ores_marketdata_publications_tbl enable row level security;

drop policy if exists publications_tbl_tenant_isolation_policy
    on ores_marketdata_publications_tbl;

create policy publications_tbl_tenant_isolation_policy
on ores_marketdata_publications_tbl
for all using (
    tenant_id = ores_iam_current_tenant_id_fn()
)
with check (
    tenant_id = ores_iam_current_tenant_id_fn()
);
