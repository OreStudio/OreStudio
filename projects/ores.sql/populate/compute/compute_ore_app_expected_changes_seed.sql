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
 * The changes ORE 1.8.18.0 is expected to make to a run's figures, against
 * 1.8.17.0, in the terms a comparison of two runs reads. Each row comes from
 * the release note of v18 seeded with the version:
 *
 * - swaption straddles take the full premium for the whole straddle, which
 *   moves the value of a swaption, and they now write cashflows;
 * - the XVA report gains the AllocatedFBA and AllocatedFCA columns.
 *
 * The straddle cannot be told apart from another swaption by its trade type, so
 * the moved row names every swaption: a moved swaption is expected, and the
 * reader of a comparison judges whether the move is the straddle's. The rows are
 * the platform's, so they belong to the system tenant. A row is added only when
 * the version holds none with its description, so this script is idempotent.
 */

\echo '--- ORE 1.8.18.0 expected changes ---'

insert into ores_compute_app_version_expected_changes_tbl (
    id, tenant_id, version, app_version_id, family, measure, trade_type,
    change_kind, description,
    modified_by, performed_by, change_reason_code, change_commentary,
    valid_from, valid_to
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), 1, av.id,
       e.family, e.measure, e.trade_type, e.change_kind, e.description,
       current_user, current_user, 'system.new_record',
       'Expected changes of ORE 1.8.18.0', current_timestamp,
       ores_utility_infinity_timestamp_fn()
from ores_compute_app_versions_tbl av
join ores_compute_apps_tbl a
    on a.id = av.app_id
   and a.name = 'ORE'
   and a.tenant_id = ores_utility_system_tenant_id_fn()
   and a.valid_to = ores_utility_infinity_timestamp_fn()
cross join (values
    ('npv_report', null, 'Swaption', 'moved',
     'A swaption straddle is priced with the full premium for the whole straddle; ORE expected the halved premium before.'),
    ('cashflow_report', null, 'Swaption', 'new',
     'A swaption straddle now writes its flows in the cashflow report.'),
    ('xva_report', 'AllocatedFBA', null, 'new',
     'The XVA report gains the AllocatedFBA column.'),
    ('xva_report', 'AllocatedFCA', null, 'new',
     'The XVA report gains the AllocatedFCA column.')
) as e(family, measure, trade_type, change_kind, description)
where av.engine_version = '1.8.18.0'
  and av.tenant_id = ores_utility_system_tenant_id_fn()
  and av.valid_to = ores_utility_infinity_timestamp_fn()
  and not exists (
      select 1 from ores_compute_app_version_expected_changes_tbl x
      where x.tenant_id = ores_utility_system_tenant_id_fn()
        and x.app_version_id = av.id
        and x.description = e.description
        and x.valid_to = ores_utility_infinity_timestamp_fn()
  );
