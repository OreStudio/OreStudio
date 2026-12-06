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
 * Drop Environment Roles
 *
 * Removes all cluster-level roles belonging to a specific environment.
 * This script revokes group memberships, drops individual user roles, then
 * drops group roles — in the correct dependency order.
 *
 * The environment database must be dropped BEFORE running this script.
 *
 * Required psql variables:
 *   :env_label    The environment label, e.g. local1, local2
 *
 * USAGE:
 *   psql -U postgres -v env_label=local2 -f drop_roles.sql
 *
 * This script is idempotent — missing roles are silently skipped.
 */

\set ON_ERROR_STOP on

\echo '=== Dropping environment roles for:' :env_label '==='
\echo ''

-- psql does not interpolate variables inside dollar-quoted DO blocks, so we
-- pass the label via a session-level config parameter instead.
\pset tuples_only on
select set_config('app.ores_env_label', :'env_label', false);
\pset tuples_only off

do $$
declare
    v_label   text := current_setting('app.ores_env_label');
    v_owner   text;
    v_rw      text;
    v_ro      text;
    v_service text;
    v_users   text[];
    v_role    text;
    v_group   text;
    v_param   text;
begin
    v_owner   := 'ores_' || v_label || '_owner';
    v_rw      := 'ores_' || v_label || '_rw';
    v_ro      := 'ores_' || v_label || '_ro';
    v_service := 'ores_' || v_label || '_service';

    v_users := array[
        'ores_' || v_label || '_ddl_user',
        'ores_' || v_label || '_cli_user',
        'ores_' || v_label || '_shell_user',
        'ores_' || v_label || '_http_user',
        'ores_' || v_label || '_test_ddl_user',
        'ores_' || v_label || '_test_dml_user',
        'ores_' || v_label || '_readonly_user',
        'ores_' || v_label || '_iam_service',
        'ores_' || v_label || '_refdata_service',
        'ores_' || v_label || '_dq_service',
        'ores_' || v_label || '_variability_service',
        'ores_' || v_label || '_assets_service',
        'ores_' || v_label || '_synthetic_service',
        'ores_' || v_label || '_scheduler_service',
        'ores_' || v_label || '_reporting_service',
        'ores_' || v_label || '_telemetry_service',
        'ores_' || v_label || '_trading_service',
        'ores_' || v_label || '_compute_service',
        'ores_' || v_label || '_workflow_service',
        'ores_' || v_label || '_ore_service',
        'ores_' || v_label || '_marketdata_service',
        'ores_' || v_label || '_marketdata_writer',
        'ores_' || v_label || '_analytics_service'
    ];

    -- Every domain service the registry holds, and the fixture login beside
    -- each one, by pattern rather than by list: a list here goes stale the
    -- moment a service is added, and a role this environment created and never
    -- dropped keeps a password the next recreate did not set.
    --
    -- A fixture is a member of the service role beside it and PostgreSQL
    -- refuses to drop a role another role is a member of, so the fixtures are
    -- dropped first and named here rather than left to the order of a list.
    v_users := array(
        select rolname from pg_roles
        where rolname ~ ('^ores_' || v_label || '_.+_service_test$'))
        || array(
            select rolname from pg_roles
            where rolname ~ ('^ores_' || v_label || '_.+_service$'))
        || v_users;
    v_users := array(select distinct unnest(v_users));

    -- Revoke group memberships and drop user roles
    foreach v_role in array v_users loop
        if exists (select 1 from pg_roles where rolname = v_role) then
            -- Only revoke memberships that actually exist to avoid spurious warnings
            foreach v_group in array array[v_owner, v_rw, v_ro, v_service] loop
                if exists (
                    select 1 from pg_auth_members am
                    join pg_roles gr on gr.oid = am.roleid
                    join pg_roles ur on ur.oid = am.member
                    where gr.rolname = v_group and ur.rolname = v_role
                ) then
                    execute format('revoke %I from %I', v_group, v_role);
                end if;
            end loop;
            -- A privilege on a configuration parameter is held by the cluster,
            -- not the database, so dropping the database leaves it, and the
            -- role cannot be dropped while it holds one.
            for v_param in
                select p.parname
                from pg_parameter_acl p, aclexplode(p.paracl) a
                where a.grantee = (select oid from pg_roles where rolname = v_role)
            loop
                execute format('revoke all on parameter %I from %I', v_param, v_role);
            end loop;
            execute format('drop role %I', v_role);
            raise notice 'Dropped role: %', v_role;
        else
            raise notice 'Role not found (skipping): %', v_role;
        end if;
    end loop;

    -- Drop group roles (after all members are removed)
    foreach v_role in array array[v_owner, v_rw, v_ro, v_service] loop
        if exists (select 1 from pg_roles where rolname = v_role) then
            execute format('drop role %I', v_role);
            raise notice 'Dropped role: %', v_role;
        else
            raise notice 'Role not found (skipping): %', v_role;
        end if;
    end loop;
end $$;

\echo ''
\echo '=== Role removal complete ==='
\echo ''
