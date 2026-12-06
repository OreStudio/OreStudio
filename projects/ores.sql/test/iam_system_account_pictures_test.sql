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
 * pgTAP tests for the pictures of the system tenant's accounts.
 *
 * Tenant provisioning copies the picture each account names from the System
 * Avatar Images dataset, and a missing picture ends the step with a warning.
 * The test asserts that every picture code of a system account is an image of
 * that dataset, so a new service account without an avatar fails here first.
 *
 * Run with: pg_prove -d <database> test/iam_system_account_pictures_test.sql
 */

begin;

select plan(2);

select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, true);

create temp view t_avatars as
select i.key
from ores_dq_images_artefact_tbl i
join ores_dq_datasets_tbl d
  on d.id = i.dataset_id and d.valid_to = ores_utility_infinity_timestamp_fn()
where d.name = 'System Avatar Images'
  and d.subject_area_name = 'System Avatars'
  and d.domain_name = 'Reference Data';

select ok(
    exists (select 1 from t_avatars),
    'the system avatar dataset holds images');

select is_empty(
    $$select a.username, a.picture_code
      from ores_iam_accounts_tbl a
      where a.tenant_id = ores_utility_system_tenant_id_fn()
        and a.valid_to = ores_utility_infinity_timestamp_fn()
        and a.picture_code is not null
        and a.picture_code not in (select key from t_avatars)$$,
    'every system account names a picture the avatar dataset holds');

select * from finish();

rollback;
