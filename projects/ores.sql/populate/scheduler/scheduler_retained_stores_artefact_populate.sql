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
 * Retained Stores Artefact Population Script
 *
 * Stages the stores the installation keeps, and the bound each one ships with.
 * The default periods follow the data: a quarter for the run output, a quarter
 * for quotes, a month for delivery counters, a week for job inputs, a day for
 * scratch. Two stores take no default. The engine package cache is bounded by
 * its content keying, so a policy would bound nothing. The calendar dates are
 * bounded by nothing a period can express: a policy bounds by age, and a day
 * behind the horizon is out of range rather than old, so that store needs a
 * delete by range before it can be bounded at all.
 */

\echo '--- Retained Stores Artefacts ---'

select id as v_dataset_id from ores_dq_datasets_tbl
where code = 'scheduler.retained_stores'
  and valid_to = ores_utility_infinity_timestamp_fn() \gset

delete from ores_dq_retained_stores_artefact_tbl
where dataset_id = :'v_dataset_id';

insert into ores_dq_retained_stores_artefact_tbl (
    tenant_id, dataset_id, code, version, display_name, description,
    owner_component, scope, target_kind, target, time_column, measure_kind,
    bound_kind, default_action, default_retention_days, default_cadence_hours,
    default_reason
)
values
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'refdata.calendar_dates', 0,
     'Calendar dates',
     'The business days of every calendar, one row per calendar per day, derived from the calendar''s rules and its exceptions. The installation publishes them once and every tenant reads the same copy.',
     'refdata', 'platform', 'chunked_table', 'public.ores_refdata_calendar_dates_tbl',
     'valid_from', 'relation_rows', 'none', null, null, 24, null),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'reporting.report_cashflows', 0,
     'Report run cashflows',
     'The cashflow rows each report run writes: the projected flows of every trade the run priced, one row per flow per measure. Kept so a run can be read again without pricing it again.',
     'reporting', 'platform', 'chunked_table', 'public.ores_reporting_report_cashflows_tbl',
     'valid_from', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A run''s cashflows, kept for the quarter its figures are compared over'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'reporting.report_metrics', 0,
     'Report run metrics',
     'The summary figures each report run writes beside its cashflows, one row per metric per run. Kept under the same bound as the cashflows, because the two are read together.',
     'reporting', 'platform', 'chunked_table', 'public.ores_reporting_report_metrics_tbl',
     'valid_from', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A run''s metrics, kept for the quarter its figures are compared over'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'reporting.report_text_values', 0,
     'Report run text values',
     'The text each report run writes: the headings and the labels its figures carry, one row per value per run.',
     'reporting', 'platform', 'chunked_table', 'public.ores_reporting_report_text_values_tbl',
     'valid_from', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A run''s text values, kept for the quarter its figures are compared over'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'marketdata.ticks', 0,
     'Market data ticks',
     'The quotes every feed delivered, as they arrived. The raw record a curve is built from, kept longer than anything derived from it.',
     'marketdata', 'platform', 'chunked_table', 'public.ores_marketdata_ticks_tbl',
     'ts', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A curve is rebuilt from its quotes within a quarter; an older quote is superseded'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'scheduler.store_samples', 0,
     'Store samples',
     'One measurement of every store the database can see, every hour: the series the housekeeping screens plot. It is a store in its own right, and so it needs the bound it measures.',
     'scheduler', 'platform', 'chunked_table', 'public.ores_scheduler_retained_store_samples_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 180, 24,
     'Half a year of store sizes is what a year-on-year capacity question is read over'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'synthetic.latent_values', 0,
     'Latent values',
     'Every value every latent object of the market generator states, each sample: the series a person reads to see how an object moved before it stopped behaving.',
     'synthetic', 'platform', 'chunked_table', 'public.ores_synthetic_latent_values_tbl',
     'ts', 'relation_rows', 'policy', 'drop_chunks', 1, 1,
     'A latent object is troubleshot within the hour it stops behaving; a day is the shortest period housekeeping states'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'synthetic.latent_grades', 0,
     'Latent grades',
     'The grade of every check of every latent object at every grading: the series the health of an object is read from, now and over the last hour.',
     'synthetic', 'platform', 'chunked_table', 'public.ores_synthetic_latent_grades_tbl',
     'ts', 'relation_rows', 'policy', 'drop_chunks', 1, 1,
     'A latent object is troubleshot within the hour it stops behaving; a day is the shortest period housekeeping states'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'synthetic.latent_faults', 0,
     'Latent faults',
     'The cells where a check of a latent object fails at a grading: where a grade the health shows went wrong.',
     'synthetic', 'platform', 'chunked_table', 'public.ores_synthetic_latent_faults_tbl',
     'ts', 'relation_rows', 'policy', 'drop_chunks', 1, 1,
     'A latent object is troubleshot within the hour it stops behaving; a day is the shortest period housekeeping states'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'synthetic.latent_views', 0,
     'Latent views',
     'What each vendor view of a latent object delivered at each sample, and how far its worst point stood from the clean value.',
     'synthetic', 'platform', 'chunked_table', 'public.ores_synthetic_latent_views_tbl',
     'ts', 'relation_rows', 'policy', 'drop_chunks', 1, 1,
     'A latent object is troubleshot within the hour it stops behaving; a day is the shortest period housekeeping states'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'scheduler.capacity_samples', 0,
     'Capacity samples',
     'The installation''s own size and the space its host has left, every fifteen minutes: the series the capacity panel plots. A quarter of a year is what a disk question is asked over.',
     'scheduler', 'platform', 'chunked_table', 'public.ores_scheduler_capacity_samples_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A quarter of a year of capacity is what the projection to a full disk needs'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'scheduler.relation_sizes', 0,
     'Relation sizes',
     'Every relation the installation holds, measured once a day so a screen can state what a table is doing and not only what it holds. The series that decides which tables need a period, and so it needs one itself.',
     'scheduler', 'platform', 'chunked_table', 'public.ores_scheduler_relation_sizes_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 90, 24,
     'A quarter of a table''s own history is what a growth question is read over'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'marketdata.delivery_counts', 0,
     'Market data delivery counts',
     'How many items each feed delivered for each series in each period: one row per series per period, carried forward on every flush rather than appended.',
     'marketdata', 'platform', 'table', 'public.ores_marketdata_delivery_counts_tbl',
     'period_start', 'relation_rows', 'policy', 'delete_rows', 30, 24,
     'A delivery counter is read for a month; an older row is read only during an incident'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'compute.job_inputs', 0,
     'Compute job inputs',
     'The input archives a report run hands to the grid, one per work unit: the trade set, the configuration and the market data the engine reads.',
     'compute', 'platform', 'object_prefix', 'compute/input/',
     null, 'objects', 'policy', 'expire_prefix', 7, 24,
     'An input archive is the run''s own copy of what it priced, and the run keeps its output, so a week is enough'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'compute.job_outputs', 0,
     'Compute job outputs',
     'The result archives the grid writes back, one per work unit: the engine''s own output files and its log, packed together.',
     'compute', 'platform', 'object_prefix', 'compute/output/',
     null, 'objects', 'policy', 'expire_prefix', 90, 24,
     'Run output is kept as long as the database rows of the same run, which is a quarter'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'compute.node_scratch', 0,
     'Compute node scratch',
     'The working folder each grid node keeps while it runs a job: the unpacked input, the engine''s log and the output, until the job''s result is uploaded.',
     'compute', 'platform', 'directory', 'publish/run/wrappers',
     null, 'files', 'policy', 'release_directory', 1, 24,
     'A job''s folder is scratch once its output is uploaded; a day covers a job that is still running'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'compute.package_cache', 0,
     'Engine package cache',
     'The unpacked engine packages a host shares between its nodes, named by the package''s digest so two versions holding the same bytes are one copy. Bounded by that keying rather than by a policy.',
     'compute', 'platform', 'directory', 'publish/run/packages',
     null, 'files', 'keying', null, null, 24, null),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'telemetry.logs', 0,
     'Telemetry log store',
     'The log records every service publishes about itself, one row per record: the screen an operator reads to answer why a service behaved as it did. A month is the span an incident is investigated over, and the store is fed at the fleet''s logging rate, so the bound is also what keeps it from growing without one: the storage engine carries the same thirty days as its own policy, but only on a licence that runs it, and this sweep is the bound on the others.',
     'telemetry', 'platform', 'chunked_table', 'public.ores_telemetry_logs_tbl',
     'timestamp', 'relation_rows', 'policy', 'drop_chunks', 30, 24,
     'An incident is investigated within the month it happened; older records answer nothing the console log of that day does not'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'telemetry.service_samples', 0,
     'Service liveness samples',
     'One sample per service per heartbeat: its state, its version and its age, which is the series the service screens plot to show what the fleet was doing at a moment. Kept under the same month as the log records, because a sample and the records around it are read together.',
     'telemetry', 'platform', 'chunked_table', 'public.ores_telemetry_service_samples_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 30, 24,
     'A sample answers what happened at a moment, and moments older than the month the records are kept for have nothing to be read against'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'telemetry.nats_server_samples', 0,
     'NATS server samples',
     'The NATS server''s own counters as the scrape reads them, one row per scrape: the series the messaging screens plot. It is a store in its own right and takes the bound the other samples take.',
     'telemetry', 'platform', 'chunked_table', 'public.ores_telemetry_nats_server_samples_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 30, 24,
     'Messaging health is asked about the month it was measured in'),
    (ores_utility_system_tenant_id_fn(), :'v_dataset_id', 'telemetry.nats_stream_samples', 0,
     'NATS stream samples',
     'The size and the message count of each JetStream stream as the scrape reads them, one row per stream per scrape: the series that says whether a stream is filling.',
     'telemetry', 'platform', 'chunked_table', 'public.ores_telemetry_nats_stream_samples_tbl',
     'sampled_at', 'relation_rows', 'policy', 'drop_chunks', 30, 24,
     'A stream''s growth is read over the month it grew in');
