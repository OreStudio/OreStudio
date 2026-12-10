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
 * IR Curve Bootstrap Config Retire Guard
 * A blueprint is retired when its live row is closed. The trigger refuses to
 * retire a blueprint while a live blueprint discounts off it, and names that
 * blueprint, so a family never keeps a projection whose anchor is gone.
 * A new version also closes the live row, from inside the insert trigger; the
 * nesting depth tells that close from a retire, so a version save passes.
 * The depth test passes every nested close, not only a version save: a function
 * or trigger that closes a blueprint is not guarded, and must check for itself.
 * The tenant purger deletes with the rules disabled, so it closes no row here.
 * A retire and an insert of a new member that reads it can race: neither sees
 * the other's uncommitted row, so both can commit. The reader is any live
 * blueprint of the tenant, whatever its party.
 */

create or replace function ores_refdata_ir_curve_bootstrap_configs_retire_guard_fn()
returns trigger as $$
declare
    v_reader text;
begin
    if pg_trigger_depth() > 1
       or OLD.valid_to <> ores_utility_infinity_timestamp_fn()
       or NEW.valid_to = ores_utility_infinity_timestamp_fn() then
        return NEW;
    end if;

    select name into v_reader
    from ores_refdata_ir_curve_bootstrap_configs_tbl
    where tenant_id = OLD.tenant_id
      and discount_curve_config_id = OLD.id
      and valid_to = ores_utility_infinity_timestamp_fn()
    order by name
    limit 1;

    if v_reader is not null then
        raise exception 'Cannot remove the curve blueprint %: % discounts off it. Remove the members that read it first.',
            OLD.name, v_reader
            using errcode = '23503';
    end if;

    return NEW;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_refdata_ir_curve_bootstrap_configs_retire_guard_trg
before update of valid_to on ores_refdata_ir_curve_bootstrap_configs_tbl
for each row execute function ores_refdata_ir_curve_bootstrap_configs_retire_guard_fn();
