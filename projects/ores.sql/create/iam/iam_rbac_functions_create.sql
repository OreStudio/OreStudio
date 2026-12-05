/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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

-- SECURITY DEFINER to bypass RLS - authorization must work before tenant context is set
create or replace function ores_iam_get_effective_permissions_fn(p_account_id uuid)
returns table(code text) as $$
begin
    return query
    select distinct p.code
    from ores_iam_permissions_tbl p
    join ores_iam_role_permissions_tbl rp on p.id = rp.permission_id
        and p.tenant_id = rp.tenant_id
    join ores_iam_account_roles_tbl ar on rp.role_id = ar.role_id
        and rp.tenant_id = ar.tenant_id
    where ar.account_id = p_account_id
    and p.valid_to = ores_utility_infinity_timestamp_fn()
    and rp.valid_to = ores_utility_infinity_timestamp_fn()
    and ar.valid_to = ores_utility_infinity_timestamp_fn()
    order by p.code;
end;
$$ language plpgsql stable security definer;

-- SECURITY DEFINER to bypass RLS - used for loading role permissions cache
create or replace function ores_iam_get_all_role_permission_codes_fn()
returns table(role_id text, code text) as $$
begin
    return query
    select rp.role_id::text, p.code
    from ores_iam_role_permissions_tbl rp
    join ores_iam_permissions_tbl p on rp.permission_id = p.id
        and rp.tenant_id = p.tenant_id
    where rp.valid_to = ores_utility_infinity_timestamp_fn()
    and p.valid_to = ores_utility_infinity_timestamp_fn()
    order by rp.role_id, p.code;
end;
$$ language plpgsql stable security definer;

-- SECURITY DEFINER to bypass RLS - used for loading role permissions
create or replace function ores_iam_get_role_permission_codes_fn(p_role_ids uuid[])
returns table(role_id text, code text) as $$
begin
    return query
    select rp.role_id::text, p.code
    from ores_iam_role_permissions_tbl rp
    join ores_iam_permissions_tbl p on rp.permission_id = p.id
        and rp.tenant_id = p.tenant_id
    where rp.role_id = any(p_role_ids)
    and rp.valid_to = ores_utility_infinity_timestamp_fn()
    and p.valid_to = ores_utility_infinity_timestamp_fn()
    order by rp.role_id, p.code;
end;
$$ language plpgsql stable security definer;

-- SECURITY DEFINER to bypass RLS - used for loading roles
create or replace function ores_iam_get_roles_by_ids_fn(p_role_ids uuid[])
returns table(
    id uuid,
    version integer,
    name text,
    description text,
    modified_by text
) as $$
begin
    return query
    select r.id, r.version, r.name, r.description, r.modified_by
    from ores_iam_roles_tbl r
    where r.id = any(p_role_ids)
    and r.valid_to = ores_utility_infinity_timestamp_fn()
    order by r.name;
end;
$$ language plpgsql stable security definer;

-- SECURITY DEFINER to bypass RLS - used for listing account roles
create or replace function ores_iam_get_account_roles_with_permissions_fn(p_account_id uuid)
returns table(
    role_id uuid,
    role_version integer,
    role_name text,
    role_description text,
    role_modified_by text,
    permission_codes text
) as $$
begin
    return query
    select
        r.id,
        r.version,
        r.name,
        r.description,
        r.modified_by,
        coalesce(string_agg(p.code, ',' order by p.code), '') as permission_codes
    from ores_iam_account_roles_tbl ar
    join ores_iam_roles_tbl r on ar.role_id = r.id
        and ar.tenant_id = r.tenant_id
    left join ores_iam_role_permissions_tbl rp on r.id = rp.role_id
        and r.tenant_id = rp.tenant_id
        and rp.valid_to = ores_utility_infinity_timestamp_fn()
    left join ores_iam_permissions_tbl p on rp.permission_id = p.id
        and rp.tenant_id = p.tenant_id
        and p.valid_to = ores_utility_infinity_timestamp_fn()
    where ar.account_id = p_account_id
    and ar.valid_to = ores_utility_infinity_timestamp_fn()
    and r.valid_to = ores_utility_infinity_timestamp_fn()
    group by r.id, r.version, r.name, r.description, r.modified_by
    order by r.name;
end;
$$ language plpgsql stable security definer;

-- SECURITY DEFINER to bypass RLS - permission check by username
create or replace function ores_iam_account_has_permission_fn(p_username text, p_permission_code text)
returns boolean as $$
declare
    v_account_id uuid;
begin
    select id into v_account_id
    from ores_iam_accounts_tbl
    where username = p_username
    and valid_to = ores_utility_infinity_timestamp_fn();

    if v_account_id is null then
        return false;
    end if;

    return exists (
        select 1
        from ores_iam_account_roles_tbl ar
        join ores_iam_role_permissions_tbl rp on ar.role_id = rp.role_id
            and ar.tenant_id = rp.tenant_id
        join ores_iam_permissions_tbl p on rp.permission_id = p.id
            and rp.tenant_id = p.tenant_id
        where ar.account_id = v_account_id
        and p.code = p_permission_code
        and ar.valid_to = ores_utility_infinity_timestamp_fn()
        and rp.valid_to = ores_utility_infinity_timestamp_fn()
        and p.valid_to = ores_utility_infinity_timestamp_fn()
    );
end;
$$ language plpgsql stable security definer;

-- Whether the session's actor may do what a permission code names.
--
-- The answer follows the rule the services and the client already use: a
-- granted code says yes, the wildcard of its area says yes to every code in
-- that area, and the everything wildcard says yes to every code. The seeded
-- administrator role holds the everything wildcard and not the individual
-- codes, so a lookup for one exact code answers no to what that person is
-- allowed to do. A rule that hides a record from the person who may act on it
-- is wrong, so a policy asks this function and not an exact code.
--
-- The actor is resolved in the session's tenant first and in the shared
-- accounts of the system tenant second, which is the order the rest of the
-- session uses. The body is security definer, because it reads the actor's own
-- account and that read would otherwise apply the policy being decided.
create or replace function ores_iam_actor_covers_fn(p_permission_code text)
returns boolean as $$
begin
    return exists (
        select 1
        from ores_iam_get_effective_permissions_fn(
            (select a.id
             from ores_iam_accounts_tbl a
             where a.username = ores_iam_current_actor_fn()
               and (a.tenant_id = ores_iam_current_tenant_id_fn()
                    or (a.tenant_id = ores_utility_system_tenant_id_fn() and a.shared))
               and a.valid_to = ores_utility_infinity_timestamp_fn()
             order by (a.tenant_id = ores_iam_current_tenant_id_fn()) desc
             limit 1)) granted
        where granted.code = '*'
           or granted.code = p_permission_code
           or granted.code = split_part(p_permission_code, '::', 1) || '::*'
    );
end;
$$ language plpgsql stable security definer set search_path = public, pg_temp;

-- SECURITY DEFINER to bypass RLS - permission check by account ID
create or replace function ores_iam_account_has_permission_by_id_fn(p_account_id uuid, p_permission_code text)
returns boolean as $$
begin
    return exists (
        select 1
        from ores_iam_account_roles_tbl ar
        join ores_iam_role_permissions_tbl rp on ar.role_id = rp.role_id
            and ar.tenant_id = rp.tenant_id
        join ores_iam_permissions_tbl p on rp.permission_id = p.id
            and rp.tenant_id = p.tenant_id
        where ar.account_id = p_account_id
        and p.code = p_permission_code
        and ar.valid_to = ores_utility_infinity_timestamp_fn()
        and rp.valid_to = ores_utility_infinity_timestamp_fn()
        and p.valid_to = ores_utility_infinity_timestamp_fn()
    );
end;
$$ language plpgsql stable security definer;
