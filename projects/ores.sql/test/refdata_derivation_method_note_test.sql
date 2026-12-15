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
 * pgTAP tests for the note that explains a derived value.
 *
 * A derived series stamps its kind and version, and a person reads the limits
 * of its values in the note for that pair. The guarantees are these:
 *
 * - every derived series the seed holds is explained by a note, because the
 *   insert trigger refuses one that is not;
 * - every derived kind has a note, so no kind can write a value nobody can read
 *   the limits of;
 * - a kind whose method carries its own version is explained only at that
 *   version, so a new method version with no note writes nothing;
 * - a kind whose stamped version is a config's is explained at every config
 *   version by its note at version 0;
 * - a write of a derived series that no note explains is refused.
 *
 * Run with: pg_prove -d <database> test/refdata_derivation_method_note_test.sql
 */

begin;

select plan(7);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

select is(
    (select count(*)
     from ores_marketdata_market_series_tbl s
     where s.valid_to = ores_utility_infinity_timestamp_fn()
       and s.derivation_kind <> 'OBSERVED'
       and ores_refdata_derivation_method_note_version_fn(
               s.derivation_kind, s.derivation_config_version) is null),
    0::bigint,
    'every derived series the seed holds is explained by a note');

select is(
    (select count(*)
     from ores_refdata_derivation_kinds_tbl k
     where k.tenant_id = ores_utility_system_tenant_id_fn()
       and k.valid_to = ores_utility_infinity_timestamp_fn()
       and k.code <> 'OBSERVED'
       and not exists (
           select 1
           from ores_refdata_derivation_method_notes_tbl n
           where n.tenant_id = k.tenant_id
             and n.derivation_kind = k.code
             and n.valid_to = ores_utility_infinity_timestamp_fn())),
    0::bigint,
    'every derived kind has a note');

select is(
    ores_refdata_derivation_method_note_version_fn('IR_VOL_DERIVATION', 5),
    5,
    'a method-versioned kind is explained at the version it stamps');

select is(
    ores_refdata_derivation_method_note_version_fn('IR_VOL_DERIVATION', 6),
    null::integer,
    'a method version with no note of its own is explained by nothing');

select is(
    ores_refdata_derivation_method_note_version_fn('IR_VOL_SURFACE_CALIBRATION', 17),
    0,
    'a config-versioned kind is explained at any config version by its note at 0');

select is(
    ores_refdata_validate_noted_derivation_kind_fn(
        ores_utility_system_tenant_id_fn(), 'OBSERVED', 0),
    'OBSERVED',
    'an observed value is no derivation and needs no note');

select throws_like(
    $$ insert into ores_marketdata_market_series_tbl (
           id, tenant_id, version, party_id, oresmd_uri, series_subclass,
           probability_measure, provider_code, derivation_kind,
           derivation_config_id, derivation_config_version,
           modified_by, performed_by, change_reason_code, change_commentary)
       select gen_random_uuid(), s.tenant_id, 0, s.party_id, s.oresmd_uri,
              s.series_subclass, s.probability_measure, s.provider_code,
              'IR_VOL_DERIVATION', gen_random_uuid(), 999, current_user, current_user,
              'system.test', 'a method version no note explains'
       from ores_marketdata_market_series_tbl s
       where s.valid_to = ores_utility_infinity_timestamp_fn()
       limit 1 $$,
    'No method note explains derivation kind IR_VOL_DERIVATION at version 999%',
    'a derived series that no note explains is refused');

select * from finish();

rollback;
