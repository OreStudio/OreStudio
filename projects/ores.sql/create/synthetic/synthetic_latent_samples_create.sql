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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

-- =============================================================================
-- The short history of the latent market.
-- The synthetic service writes one row for each latent object it holds a
-- sample of, once a minute, so a reader can see how an object moved and
-- compare it before and after a change of its settings. The rows are
-- telemetry: the retained store catalogue declares the table, and the
-- housekeeping sweep drops its chunks past the policy's period. The table
-- states no retention of its own, because a TimescaleDB retention job does
-- not run on the Apache edition and the sweep is the one executor.
-- Every generator is the system tenant's, so the table carries no tenant.
-- =============================================================================

create table if not exists ores_synthetic_latent_samples_tbl (
    "sampled_at"    timestamp with time zone not null default current_timestamp,
    "object_name"   text not null,
    "kind"          text not null,
    "health"        text not null,
    "observed_at"   timestamp with time zone not null,
    "latent_values" jsonb not null default '[]'::jsonb,
    "checks"        jsonb not null default '[]'::jsonb,
    primary key (sampled_at, object_name)
);

create index if not exists ores_synthetic_latent_samples_object_idx
    on ores_synthetic_latent_samples_tbl (object_name, sampled_at desc);

do $$
begin
    if exists (select 1 from pg_extension where extname = 'timescaledb') then
        perform public.create_hypertable(
            'ores_synthetic_latent_samples_tbl',
            'sampled_at',
            chunk_time_interval => interval '6 hours',
            if_not_exists => true
        );
    end if;
end $$;
