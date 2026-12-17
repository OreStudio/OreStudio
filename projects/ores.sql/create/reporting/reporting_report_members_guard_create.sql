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
 * The rules of a composite report's members that no column states.
 *
 * A member row relates a composite definition to a member definition. The
 * insert guard refuses a row that would break the model of
 * doc/knowledge/architecture/composite_reports_definitions_composed_of_member_reports.org:
 * a definition that is its own member, a member that closes a cycle in the
 * dependency graph, a composite whose report type combines no members, a role
 * that type does not state, a member whose report type's output is a comparison,
 * and a mode or maximum age that do not agree.
 *
 * The retire guard refuses to close the last current version of a definition
 * that a current composite names as a member. A composite that is itself
 * retired names nothing, so its member rows do not hold their members. Closing a version is also how a
 * new version is written, so the guard cannot decide when the row is closed. It
 * is a deferred constraint trigger, and it decides at commit, when a new version
 * either exists or does not.
 *
 * A report type is seeded once, under the system tenant, and shared by every
 * tenant; a tenant's own row of the same code takes precedence.
 */

create or replace function ores_reporting_report_type_of_definition_fn(
    p_tenant_id uuid,
    p_definition_id uuid
) returns table (definition_name text, report_type text, member_roles text, output_kind text)
language sql stable as $$
    select d.name, rt.code, rt.member_roles, rt.output_kind
      from ores_reporting_report_definitions_tbl d
      join lateral (
          select t.code, t.member_roles, t.output_kind
            from ores_reporting_report_types_tbl t
           where t.code = d.report_type
             and t.tenant_id in (d.tenant_id, ores_utility_system_tenant_id_fn())
             and t.valid_to = ores_utility_infinity_timestamp_fn()
           order by (t.tenant_id = d.tenant_id) desc
           limit 1
      ) rt on true
     where d.tenant_id = p_tenant_id
       and d.id = p_definition_id
       and d.valid_to = ores_utility_infinity_timestamp_fn();
$$;

create or replace function ores_reporting_validate_report_member_fn()
returns trigger as $$
declare
    v_composite record;
    v_member record;
    v_cycle uuid[];
begin
    if NEW.composite_definition_id = NEW.member_definition_id then
        raise exception 'A report definition cannot be a member of itself: %',
            NEW.composite_definition_id
            using errcode = '23514';
    end if;

    if NEW.mode not in ('launch', 'latest') then
        raise exception 'A member''s mode is launch or latest, not ''%''.', NEW.mode
            using errcode = '23514';
    end if;
    if NEW.mode = 'launch' and NEW.maximum_age_seconds <> 0 then
        raise exception 'A launch member states no maximum age; this one states % seconds.',
            NEW.maximum_age_seconds
            using errcode = '23514';
    end if;
    if NEW.mode = 'latest' and NEW.maximum_age_seconds <= 0 then
        raise exception 'A latest member states a positive maximum age; this one states % seconds.',
            NEW.maximum_age_seconds
            using errcode = '23514';
    end if;

    select * into v_composite
      from ores_reporting_report_type_of_definition_fn(NEW.tenant_id, NEW.composite_definition_id);
    select * into v_member
      from ores_reporting_report_type_of_definition_fn(NEW.tenant_id, NEW.member_definition_id);

    if v_composite.member_roles is null or v_composite.member_roles = '' then
        raise exception 'The report % is of type %, which combines no members.',
            coalesce(v_composite.definition_name, NEW.composite_definition_id::text),
            coalesce(v_composite.report_type, 'unknown')
            using errcode = '23514';
    end if;
    if not (NEW.member_role = any (
            select trim(r) from unnest(string_to_array(v_composite.member_roles, ',')) r)) then
        raise exception 'The report % is of type %, whose roles are %; it has no role %.',
            v_composite.definition_name, v_composite.report_type,
            v_composite.member_roles, NEW.member_role
            using errcode = '23514';
    end if;
    if v_member.output_kind = 'comparison' then
        raise exception 'The report % is of type %, whose output is a comparison, so it cannot be a member of %.',
            v_member.definition_name, v_member.report_type, v_composite.definition_name
            using errcode = '23514';
    end if;

    -- Two writes that each add half of a cycle would each walk a graph without
    -- the other's edge, so the walk holds the tenant's member graph until commit.
    perform pg_advisory_xact_lock(hashtext('ores_reporting_report_members'), hashtext(NEW.tenant_id::text));

    -- Walk the members of the new member, and theirs, looking for the
    -- composite. A path back to it would make a run start itself.
    with recursive reach (definition_id, path) as (
        select NEW.member_definition_id, array[NEW.member_definition_id]
        union all
        select m.member_definition_id, r.path || m.member_definition_id
          from reach r
          join ores_reporting_report_members_tbl m
            on m.tenant_id = NEW.tenant_id
           and m.composite_definition_id = r.definition_id
           and m.valid_to = ores_utility_infinity_timestamp_fn()
         where not (m.member_definition_id = any (r.path))
    )
    select path into v_cycle
      from reach
     where definition_id = NEW.composite_definition_id
     limit 1;

    if v_cycle is not null then
        raise exception 'The report % cannot be a member of %: % already reaches it, so a run would start itself (%).',
            v_member.definition_name, v_composite.definition_name, v_member.definition_name,
            (select string_agg(coalesce(d.name, p::text), ' -> ' order by o)
               from unnest(array[NEW.composite_definition_id] || v_cycle) with ordinality as u(p, o)
               left join ores_reporting_report_definitions_tbl d
                 on d.tenant_id = NEW.tenant_id
                and d.id = u.p
                and d.valid_to = ores_utility_infinity_timestamp_fn())
            using errcode = '23514';
    end if;

    return NEW;
end;
$$ language plpgsql;

-- Row triggers of one event fire in name order, and this one must follow the
-- generated insert trigger, which checks both definitions exist and closes the
-- row a new version replaces, so the walk never sees the edge being replaced.
create or replace trigger ores_reporting_report_members_validate_trg
before insert on "ores_reporting_report_members_tbl"
for each row execute function ores_reporting_validate_report_member_fn();

create or replace function ores_reporting_guard_retired_member_fn()
returns trigger as $$
declare
    v_composites text;
begin
    if exists (
        select 1
          from ores_reporting_report_definitions_tbl d
         where d.tenant_id = NEW.tenant_id
           and d.id = NEW.id
           and d.valid_to = ores_utility_infinity_timestamp_fn()
    ) then
        return null;
    end if;

    select string_agg(c.name, ', ' order by c.name)
      into v_composites
      from ores_reporting_report_members_tbl m
      join ores_reporting_report_definitions_tbl c
        on c.tenant_id = m.tenant_id
       and c.id = m.composite_definition_id
       and c.valid_to = ores_utility_infinity_timestamp_fn()
     where m.tenant_id = NEW.tenant_id
       and m.member_definition_id = NEW.id
       and m.valid_to = ores_utility_infinity_timestamp_fn();

    if v_composites is not null then
        raise exception 'The report % cannot be retired: it is a member of %.',
            NEW.name, v_composites
            using errcode = '23503';
    end if;
    return null;
end;
$$ language plpgsql;

drop trigger if exists ores_reporting_report_definitions_member_retire_trg
    on "ores_reporting_report_definitions_tbl";

create constraint trigger ores_reporting_report_definitions_member_retire_trg
after update of valid_to on "ores_reporting_report_definitions_tbl"
deferrable initially deferred
for each row
when (OLD.valid_to = ores_utility_infinity_timestamp_fn()
      and NEW.valid_to <> ores_utility_infinity_timestamp_fn())
execute function ores_reporting_guard_retired_member_fn();
