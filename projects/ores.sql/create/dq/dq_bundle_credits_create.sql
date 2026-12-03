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
 * The credits a bundle's values require.
 *
 * A bundle carries datasets, a dataset names its licences, and a licence carries
 * the credit a screen must display. This reads that chain, so the credits a
 * bundle needs are the union of its members' and no publisher can be left out
 * by a list someone forgot to update.
 *
 * It is derived and not stored. A stored credits list beside the licences is a
 * second copy of the same fact, and the copy is what goes stale when a dataset
 * joins the bundle.
 */

create or replace function ores_dq_bundle_credits_fn(
    p_bundle_code text
)
returns table (
    licence_code text,
    licence_name text,
    credit text,
    terms_url text
) as $$
    select distinct l.code, l.name, l.credit, l.terms_url
    from ores_dq_dataset_bundle_members_tbl m
    join ores_dq_dataset_licences_tbl dl
      on dl.dataset_code = m.dataset_code
     and dl.valid_to = ores_utility_infinity_timestamp_fn()
    join ores_dq_licences_tbl l
      on l.code = dl.licence_code
     and l.valid_to = ores_utility_infinity_timestamp_fn()
    where m.bundle_code = p_bundle_code
      and m.valid_to = ores_utility_infinity_timestamp_fn()
    order by l.code;
$$ language sql stable security definer set search_path = public, pg_temp;
