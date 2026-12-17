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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

-- =============================================================================
-- The product approval matrices, and the rule that joins them
-- =============================================================================
-- A party states the product types it permits, each of its desks may state a
-- subset of them, and each book may state a subset of its desk's. All three sets
-- are junctions with a flag on the row they hang from, and the absence of rows
-- means opposite things on either side of the flag: every type when the flag is
-- false, and none when it is true.
--
-- The functions below resolve a set along the chain without reading the product
-- type catalogue, which belongs to the trading component. A null answer
-- therefore means "every type the catalogue states", and it is the caller that
-- knows the catalogue. An empty array means none.
--
-- The triggers keep the subset rule true at every link: a desk may not name a
-- type its party does not permit, a book may not name a type its desk or party
-- does not permit, a level may not drop a type a level below it still carries,
-- and a level may not start restricting while a level below it carries a type
-- outside the set it is about to state. The drops are guarded only where the
-- link really goes away: a version replacement closes the row and re-creates it
-- for the same type, so it leaves the set as it was and the guard stays quiet.

create or replace function ores_refdata_party_allowed_product_types_fn(
    p_party_id uuid
)
returns text[] as $$
declare
    v_restricts boolean;
begin
    select p.restricts_product_types into v_restricts
    from ores_refdata_parties_tbl p
    where p.id = p_party_id
      and p.valid_to = ores_utility_infinity_timestamp_fn();

    -- A party the caller cannot see answers no set rather than an open one, so
    -- a check that reads the answer refuses instead of permitting.
    if v_restricts is null then
        return '{}'::text[];
    end if;

    if not v_restricts then
        return null;
    end if;

    return coalesce(
        (select array_agg(distinct j.product_type_code order by j.product_type_code)
         from ores_refdata_party_product_types_tbl j
         where j.party_id = p_party_id
           and j.valid_to = ores_utility_infinity_timestamp_fn()),
        '{}'::text[]);
end;
$$ language plpgsql stable;

comment on function ores_refdata_party_allowed_product_types_fn(uuid) is
    'The product types a party permits, or null when it permits every type the catalogue states.';

create or replace function ores_refdata_business_unit_allowed_product_types_fn(
    p_business_unit_id uuid
)
returns text[] as $$
declare
    v_restricts boolean;
    v_party_id uuid;
begin
    select u.restricts_product_types, u.party_id into v_restricts, v_party_id
    from ores_refdata_business_units_tbl u
    where u.id = p_business_unit_id
      and u.valid_to = ores_utility_infinity_timestamp_fn();

    if v_restricts is null then
        return '{}'::text[];
    end if;

    if not v_restricts then
        return ores_refdata_party_allowed_product_types_fn(v_party_id);
    end if;

    return coalesce(
        (select array_agg(distinct j.product_type_code order by j.product_type_code)
         from ores_refdata_business_unit_product_types_tbl j
         where j.business_unit_id = p_business_unit_id
           and j.valid_to = ores_utility_infinity_timestamp_fn()),
        '{}'::text[]);
end;
$$ language plpgsql stable;

comment on function ores_refdata_business_unit_allowed_product_types_fn(uuid) is
    'The product types a desk permits, resolved through its party, or null when both permit every type the catalogue states.';

-- A book's parent is its desk where it names one and its party where it does not,
-- and the two callers that need that answer ask for it once rather than twice.
create or replace function ores_refdata_book_parent_allowed_product_types_fn(
    p_party_id uuid,
    p_business_unit_id uuid
) returns text[] as $$
begin
    if p_business_unit_id is null then
        return ores_refdata_party_allowed_product_types_fn(p_party_id);
    end if;

    return ores_refdata_business_unit_allowed_product_types_fn(p_business_unit_id);
end;
$$ language plpgsql stable;

comment on function ores_refdata_book_parent_allowed_product_types_fn(uuid, uuid) is
    'The set a book inherits from the level above it: its desk where it names one, else its party.';

create or replace function ores_refdata_book_allowed_product_types_fn(
    p_book_id uuid
) returns text[] as $$
declare
    v_restricts boolean;
    v_party_id uuid;
    v_business_unit_id uuid;
begin
    select b.restricts_product_types, b.party_id, b.owner_unit_id
    into v_restricts, v_party_id, v_business_unit_id
    from ores_refdata_books_tbl b
    where b.id = p_book_id
      and b.valid_to = ores_utility_infinity_timestamp_fn();

    if v_restricts is null then
        return '{}'::text[];
    end if;

    -- A book that states no set carries its parent's, and the parent is its desk
    -- where it names one and its party where it does not.
    if not v_restricts then
        return ores_refdata_book_parent_allowed_product_types_fn(
            v_party_id, v_business_unit_id);
    end if;

    return coalesce(
        (select array_agg(distinct j.product_type_code order by j.product_type_code)
         from ores_refdata_book_product_types_tbl j
         where j.book_id = p_book_id
           and j.valid_to = ores_utility_infinity_timestamp_fn()),
        '{}'::text[]);
end;
$$ language plpgsql stable;

comment on function ores_refdata_book_allowed_product_types_fn(uuid) is
    'The product types a book may carry, resolved from the book, its desk and its party, or null when all of them permit every type the catalogue states.';

-- The same resolution for many books at once, in the order the caller named them.
-- A caller that chooses products before it writes them reads a book at a time, and
-- one call per book would ask the chain once per book for one answer.
create or replace function ores_refdata_book_product_approvals_fn(
    p_book_ids uuid[]
) returns table (
    book_id uuid,
    permits_every_type boolean,
    product_type_code text
) as $$
select book.book_id,
       resolved.permitted is null,
       type.code
from unnest(p_book_ids) with ordinality as book(book_id, position)
cross join lateral (
    select ores_refdata_book_allowed_product_types_fn(book.book_id) as permitted
) resolved
left join lateral unnest(resolved.permitted) as type(code) on true
order by book.position, type.code;
$$ language sql stable;

comment on function ores_refdata_book_product_approvals_fn(uuid[]) is
    'The product types each of the books permits, one row per type, and one row naming no type for a book that either permits every type or permits nothing: permits_every_type tells the two apart.';

-- The set each of the books inherits from the level above it, in the rows the
-- resolution above answers. A screen that narrows a book draws the inherited set
-- beside the book's own, and the book's own set cannot stand in for it: a type the
-- book dropped is in the first and not in the second. A book the caller cannot see
-- inherits nothing, as it permits nothing.
create or replace function ores_refdata_book_inherited_product_types_fn(
    p_book_ids uuid[]
) returns table (
    book_id uuid,
    permits_every_type boolean,
    product_type_code text
) as $$
select book.book_id,
       resolved.permitted is null,
       type.code
from unnest(p_book_ids) with ordinality as book(book_id, position)
left join ores_refdata_books_tbl b
  on b.id = book.book_id
 and b.valid_to = ores_utility_infinity_timestamp_fn()
cross join lateral (
    select case
               when b.id is null then '{}'::text[]
               else ores_refdata_book_parent_allowed_product_types_fn(
                        b.party_id, b.owner_unit_id)
           end as permitted
) resolved
left join lateral unnest(resolved.permitted) as type(code) on true
order by book.position, type.code;
$$ language sql stable;

comment on function ores_refdata_book_inherited_product_types_fn(uuid[]) is
    'The product types each of the books inherits from its desk where it names one, else its party, one row per type, and one row naming no type for a book that inherits every type or none: permits_every_type tells the two apart.';

-- A book may name a type only when its desk permits it, and its desk only when
-- its party permits it.
create or replace function ores_refdata_book_product_types_approval_fn()
returns trigger as $$
declare
    v_party_id uuid;
    v_business_unit_id uuid;
    v_allowed text[];
begin
    if new.valid_to <> ores_utility_infinity_timestamp_fn() then
        return new;
    end if;

    select b.party_id, b.owner_unit_id into v_party_id, v_business_unit_id
    from ores_refdata_books_tbl b
    where b.id = new.book_id
      and b.valid_to = ores_utility_infinity_timestamp_fn();

    if v_party_id is null then
        return new;
    end if;

    v_allowed := ores_refdata_book_parent_allowed_product_types_fn(
        v_party_id, v_business_unit_id);
    if v_allowed is null then
        return new;
    end if;

    if not (new.product_type_code = any(v_allowed)) then
        raise exception
            'Book % may not carry product type %: the set it inherits permits %.',
            new.book_id, new.product_type_code,
            coalesce(nullif(array_to_string(v_allowed, ', '), ''), 'nothing')
            using errcode = '23514';
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_book_product_types_approval_fn() is
    'Refuses a book product type its desk or party does not permit.';

-- A party may not drop a type a desk or a book of its own still carries.
create or replace function ores_refdata_party_product_types_close_fn()
returns trigger as $$
begin
    -- A closed_by marker means the link was deleted. A row closed without one
    -- is being replaced for the same type, which leaves the set as it was.
    if old.valid_to = ores_utility_infinity_timestamp_fn()
       and new.valid_to <> ores_utility_infinity_timestamp_fn()
       and new.closed_by is not null and old.closed_by is null then
        perform 1
        from ores_refdata_business_units_tbl u
        join ores_refdata_business_unit_product_types_tbl j
          on j.business_unit_id = u.id
         and j.product_type_code = old.product_type_code
         and j.valid_to = ores_utility_infinity_timestamp_fn()
        where u.party_id = old.party_id
          and u.restricts_product_types
          and u.valid_to = ores_utility_infinity_timestamp_fn();
        if found then
            raise exception
                'Party % may not drop product type %: a desk of the party permits it.',
                old.party_id, old.product_type_code
                using errcode = '23514';
        end if;

        perform 1
        from ores_refdata_books_tbl b
        join ores_refdata_book_product_types_tbl j
          on j.book_id = b.id
         and j.product_type_code = old.product_type_code
         and j.valid_to = ores_utility_infinity_timestamp_fn()
        where b.party_id = old.party_id
          and b.restricts_product_types
          and b.valid_to = ores_utility_infinity_timestamp_fn();
        if found then
            raise exception
                'Party % may not drop product type %: a book of the party carries it.',
                old.party_id, old.product_type_code
                using errcode = '23514';
        end if;
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_party_product_types_close_fn() is
    'Refuses a party product type that a desk or a book of the party still carries.';

-- A party may not start restricting while a desk or a book carries a type
-- outside the set the party is about to state.
create or replace function ores_refdata_parties_approval_restriction_fn()
returns trigger as $$
declare
    v_outside text;
    v_was_restricting boolean;
begin
    if not new.restricts_product_types then
        return new;
    end if;

    -- The party is version-inserted, so a flip arrives as an INSERT that closes
    -- the live row and writes the next version; a direct UPDATE is the other way
    -- in. Either is a flip only where the live row did not restrict.
    if tg_op = 'UPDATE' then
        v_was_restricting := old.restricts_product_types;
    else
        select p.restricts_product_types into v_was_restricting
        from ores_refdata_parties_tbl p
        where p.tenant_id = new.tenant_id
          and p.id = new.id
          and p.valid_to = ores_utility_infinity_timestamp_fn();
    end if;

    if coalesce(v_was_restricting, false) then
        return new;
    end if;

    select j.product_type_code into v_outside
    from ores_refdata_business_units_tbl u
    join ores_refdata_business_unit_product_types_tbl j
      on j.business_unit_id = u.id
     and j.valid_to = ores_utility_infinity_timestamp_fn()
    where u.party_id = new.id
      and u.restricts_product_types
      and u.valid_to = ores_utility_infinity_timestamp_fn()
      and not exists (
          select 1
          from ores_refdata_party_product_types_tbl p
          where p.party_id = new.id
            and p.product_type_code = j.product_type_code
            and p.valid_to = ores_utility_infinity_timestamp_fn())
    limit 1;

    if v_outside is not null then
        raise exception
            'Party % may not start restricting: a desk permits product type %, which the party would not permit.',
            new.id, v_outside
            using errcode = '23514';
    end if;

    select j.product_type_code into v_outside
    from ores_refdata_books_tbl b
    join ores_refdata_book_product_types_tbl j
      on j.book_id = b.id
     and j.valid_to = ores_utility_infinity_timestamp_fn()
    where b.party_id = new.id
      and b.restricts_product_types
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      and not exists (
          select 1
          from ores_refdata_party_product_types_tbl p
          where p.party_id = new.id
            and p.product_type_code = j.product_type_code
            and p.valid_to = ores_utility_infinity_timestamp_fn())
    limit 1;

    if v_outside is not null then
        raise exception
            'Party % may not start restricting: a book carries product type %, which the party would not permit.',
            new.id, v_outside
            using errcode = '23514';
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_parties_approval_restriction_fn() is
    'Refuses a party that starts restricting while a desk or a book carries a type the party would not permit.';

-- A desk may name a type only when its party permits it.
create or replace function ores_refdata_business_unit_product_types_approval_fn()
returns trigger as $$
declare
    v_party_id uuid;
    v_allowed text[];
begin
    if new.valid_to <> ores_utility_infinity_timestamp_fn() then
        return new;
    end if;

    select u.party_id into v_party_id
    from ores_refdata_business_units_tbl u
    where u.id = new.business_unit_id
      and u.valid_to = ores_utility_infinity_timestamp_fn();

    if v_party_id is null then
        return new;
    end if;

    v_allowed := ores_refdata_party_allowed_product_types_fn(v_party_id);
    if v_allowed is null then
        return new;
    end if;

    if not (new.product_type_code = any(v_allowed)) then
        raise exception
            'Business unit % may not permit product type %: its party permits %.',
            new.business_unit_id, new.product_type_code,
            coalesce(nullif(array_to_string(v_allowed, ', '), ''), 'nothing')
            using errcode = '23514';
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_business_unit_product_types_approval_fn() is
    'Refuses a desk product type its party does not permit.';

-- A desk may not drop a type a book of its own still carries.
create or replace function ores_refdata_business_unit_product_types_close_fn()
returns trigger as $$
begin
    if old.valid_to = ores_utility_infinity_timestamp_fn()
       and new.valid_to <> ores_utility_infinity_timestamp_fn()
       and new.closed_by is not null and old.closed_by is null then
        perform 1
        from ores_refdata_books_tbl b
        join ores_refdata_book_product_types_tbl j
          on j.book_id = b.id
         and j.product_type_code = old.product_type_code
         and j.valid_to = ores_utility_infinity_timestamp_fn()
        where b.owner_unit_id = old.business_unit_id
          and b.restricts_product_types
          and b.valid_to = ores_utility_infinity_timestamp_fn();
        if found then
            raise exception
                'Business unit % may not drop product type %: a book of the desk carries it.',
                old.business_unit_id, old.product_type_code
                using errcode = '23514';
        end if;
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_business_unit_product_types_close_fn() is
    'Refuses a desk product type that a book of the desk still carries.';

-- A desk may not start restricting while a book carries a type outside the set
-- the desk is about to state.
create or replace function ores_refdata_business_units_approval_restriction_fn()
returns trigger as $$
declare
    v_outside text;
    v_was_restricting boolean;
begin
    if not new.restricts_product_types then
        return new;
    end if;

    -- The desk is version-inserted, so a flip arrives as an INSERT; see the
    -- party's guard for why both statements are read.
    if tg_op = 'UPDATE' then
        v_was_restricting := old.restricts_product_types;
    else
        select u.restricts_product_types into v_was_restricting
        from ores_refdata_business_units_tbl u
        where u.tenant_id = new.tenant_id
          and u.id = new.id
          and u.valid_to = ores_utility_infinity_timestamp_fn();
    end if;

    if coalesce(v_was_restricting, false) then
        return new;
    end if;

    select j.product_type_code into v_outside
    from ores_refdata_books_tbl b
    join ores_refdata_book_product_types_tbl j
      on j.book_id = b.id
     and j.valid_to = ores_utility_infinity_timestamp_fn()
    where b.owner_unit_id = new.id
      and b.restricts_product_types
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      and not exists (
          select 1
          from ores_refdata_business_unit_product_types_tbl p
          where p.business_unit_id = new.id
            and p.product_type_code = j.product_type_code
            and p.valid_to = ores_utility_infinity_timestamp_fn())
    limit 1;

    if v_outside is not null then
        raise exception
            'Business unit % may not start restricting: a book carries product type %, which the desk would not permit.',
            new.id, v_outside
            using errcode = '23514';
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_business_units_approval_restriction_fn() is
    'Refuses a desk that starts restricting while a book carries a type the desk would not permit.';

-- A desk answers for the approval of its own party, so a book may not sit under
-- a desk of another party: the chain would then resolve a set the book's party
-- never approved.
create or replace function ores_refdata_books_owner_unit_fn()
returns trigger as $$
declare
    v_unit_party_id uuid;
    v_previous_unit_id uuid;
    v_allowed text[];
    v_outside text;
begin
    if new.owner_unit_id is not null then
        select u.party_id into v_unit_party_id
        from ores_refdata_business_units_tbl u
        where u.id = new.owner_unit_id
          and u.valid_to = ores_utility_infinity_timestamp_fn();

        if v_unit_party_id is not null and v_unit_party_id <> new.party_id then
            raise exception
                'Book % may not belong to business unit %: the unit belongs to another party.',
                new.id, new.owner_unit_id
                using errcode = '23514';
        end if;
    end if;

    -- A book that moves to another desk must keep every type it states inside
    -- the set the new desk permits; the desk it left has no say over it.
    if tg_op = 'UPDATE' then
        v_previous_unit_id := old.owner_unit_id;
    else
        select b.owner_unit_id into v_previous_unit_id
        from ores_refdata_books_tbl b
        where b.tenant_id = new.tenant_id
          and b.id = new.id
          and b.valid_to = ores_utility_infinity_timestamp_fn();
    end if;

    if v_previous_unit_id is not distinct from new.owner_unit_id then
        return new;
    end if;

    v_allowed := ores_refdata_book_parent_allowed_product_types_fn(
        new.party_id, new.owner_unit_id);
    if v_allowed is null then
        return new;
    end if;

    select j.product_type_code into v_outside
    from ores_refdata_book_product_types_tbl j
    where j.book_id = new.id
      and j.valid_to = ores_utility_infinity_timestamp_fn()
      and not (j.product_type_code = any(v_allowed))
    limit 1;

    if v_outside is not null then
        raise exception
            'Book % may not move to business unit %: it carries product type %, which the desk does not permit.',
            new.id, new.owner_unit_id, v_outside
            using errcode = '23514';
    end if;

    return new;
end;
$$ language plpgsql;

comment on function ores_refdata_books_owner_unit_fn() is
    'Refuses a book whose desk belongs to another party, and a book that moves to a desk whose set does not hold every type the book states.';

create or replace trigger ores_refdata_books_owner_unit_trg
before insert or update of owner_unit_id, party_id on "ores_refdata_books_tbl"
for each row execute function ores_refdata_books_owner_unit_fn();

create or replace trigger ores_refdata_book_product_types_approval_trg
before insert or update on "ores_refdata_book_product_types_tbl"
for each row execute function ores_refdata_book_product_types_approval_fn();

create or replace trigger ores_refdata_party_product_types_close_trg
before update on "ores_refdata_party_product_types_tbl"
for each row execute function ores_refdata_party_product_types_close_fn();

create or replace trigger ores_refdata_parties_approval_restriction_trg
before insert or update on "ores_refdata_parties_tbl"
for each row execute function ores_refdata_parties_approval_restriction_fn();

create or replace trigger ores_refdata_business_unit_product_types_approval_trg
before insert or update on "ores_refdata_business_unit_product_types_tbl"
for each row execute function ores_refdata_business_unit_product_types_approval_fn();

create or replace trigger ores_refdata_business_unit_product_types_close_trg
before update on "ores_refdata_business_unit_product_types_tbl"
for each row execute function ores_refdata_business_unit_product_types_close_fn();

create or replace trigger ores_refdata_business_units_approval_restriction_trg
before insert or update on "ores_refdata_business_units_tbl"
for each row execute function ores_refdata_business_units_approval_restriction_fn();
