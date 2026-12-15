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
 * The note that explains a derived value.
 *
 * A derived series stamps its derivation kind and the version it was made
 * under. The note for that pair is the note at that exact version, or, for a
 * kind whose stamped version is a config's rather than the method's, the note
 * the kind keeps at version 0 for every config version. A kind whose method
 * carries its own version keeps no version-0 note, so a new method version with
 * no note of its own finds nothing.
 *
 * Returns the note's method_version, or null when no note explains the pair.
 * Reads the system tenant's notes, which every tenant's values are explained by.
 */
create or replace function ores_refdata_derivation_method_note_version_fn(
    p_kind text,
    p_version integer
) returns integer as $$
    select n.method_version
    from ores_refdata_derivation_method_notes_tbl n
    where n.tenant_id = ores_utility_system_tenant_id_fn()
      and n.derivation_kind = p_kind
      and n.method_version in (p_version, 0)
      and n.valid_to = ores_utility_infinity_timestamp_fn()
    order by n.method_version desc
    limit 1;
$$ language sql stable security definer set search_path = public, pg_temp;

/**
 * A derivation kind that a person can read the limits of.
 *
 * Validates the kind, then refuses a derived kind and version that no note
 * explains, so no value exists whose method nobody can read. An observed value
 * is no derivation and needs no note. The insert trigger of
 * ores_marketdata_market_series_tbl calls this with the series' kind and
 * version.
 *
 * Returns the kind, as every insert-trigger validation returns its column.
 */
create or replace function ores_refdata_validate_noted_derivation_kind_fn(
    p_tenant_id uuid,
    p_kind text,
    p_version integer
) returns text as $$
begin
    p_kind := ores_refdata_validate_derivation_kind_fn(p_tenant_id, p_kind);

    if p_kind <> 'OBSERVED'
       and ores_refdata_derivation_method_note_version_fn(p_kind, p_version) is null then
        raise exception 'No method note explains derivation kind % at version %: a derived value needs a note that states its limits.',
            p_kind, p_version using errcode = '23514';
    end if;

    return p_kind;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;
