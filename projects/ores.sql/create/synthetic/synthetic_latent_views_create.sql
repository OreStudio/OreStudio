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
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: sql_schema_domain_entity_create.mustache
 * To modify, update the template and regenerate.
 *
 * Latent View Table
 *
 * A latent view is what one vendor quotes of a latent object, measured at the
 * instant of a sample: the points it is expected to quote, the points it
 * delivered, those among them that repeat the value before, the distance of its
 * worst fresh point from the clean value and the distance its profile allows. The
 * views checks grade these measures. It also states the noise profile the view
 * applied, so a reader sees what each vendor was set to do beside what it did.
 *
 * The table belongs to no tenant and no party: every generator is owned by the
 * system tenant, and the rows are read through the synthetic service under the
 * permission that reads the latent market. It carries no row-level security.
 *
 * The table has no trigger, no valid_to and one unique index, on the key of a
 * point and the time. It states no retention policy of its own: the retained store
 * catalogue declares it, and the housekeeping sweep drops whole chunks past the
 * period of its policy. See
 * doc/knowledge/architecture/recording_of_the_latent_market_as_time_series.org.
 */

create table if not exists "ores_synthetic_latent_views_tbl" (
    "object_id" uuid not null,
    "view_name" text not null,
    "ts" timestamp with time zone not null,
    "expected" integer not null,
    "delivered" integer not null,
    "repeated" integer not null,
    "distance" double precision not null,
    "allowed" double precision not null,
    "noise" double precision not null,
    "wing_widening" double precision not null,
    "expiry_widening" double precision not null,
    "quote_step" double precision not null,
    "missing_probability" double precision not null,
    "stale_probability" double precision not null,
    "outlier_probability" double precision not null,
    "outlier_size" double precision not null,
    "bias" double precision not null
);

create unique index if not exists synthetic_latent_views_point_idx
on "ores_synthetic_latent_views_tbl" (object_id, view_name, ts desc);

do $$
declare
    tsdb_installed boolean;
begin
    select exists (
        select 1 from pg_extension where extname = 'timescaledb'
    ) into tsdb_installed;

    if tsdb_installed then
        raise notice 'TimescaleDB detected - creating hypertable (1 hour chunks)';

        perform public.create_hypertable(
            '"ores_synthetic_latent_views_tbl"',
            'ts',
            chunk_time_interval => interval '1 hour',
            if_not_exists => true
        );
    else
        raise notice 'TimescaleDB not available - using regular table (manual cleanup required)';
    end if;
end $$;
