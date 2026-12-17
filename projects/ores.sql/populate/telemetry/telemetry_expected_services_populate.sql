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
 * Template: sql_service_expected_services_populate.mustache
 *
 * Expected Services
 *
 * The registry's services, with their details, dependencies, grants, database
 * access and secret references. The services roster reads the enabled rows.
 *
 * This script is idempotent.
 */

\echo '--- Services ---'

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.iam.service', 'IAM Service', 'IAM', 'Signs people and services in, issues their tokens, and serves tenants, accounts, roles and permissions.',
        'iam_service@system.ores', 1, true,
        '', '',
        :'iam_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.refdata.service', 'Reference Data Service', 'Reference Data', 'Serves reference data: currencies, countries, parties, counterparties, books, portfolios and market conventions.',
        'refdata_service@system.ores', 1, true,
        '', '',
        :'refdata_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.dq.service', 'Data Quality Service', 'Data Quality', 'Serves data quality: datasets and their bundles, code domains, badges and severities, and publishes datasets into tenants.',
        'dq_service@system.ores', 1, true,
        '', '',
        :'dq_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.variability.service', 'Variability Service', 'Variability', 'Serves the typed system settings each tenant and party keeps, with their history.',
        'variability_service@system.ores', 1, true,
        '', '',
        :'variability_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.assets.service', 'Assets Service', 'Assets', 'Serves images, their tags and the pictures attached to accounts and parties.',
        'assets_service@system.ores', 1, true,
        '', '',
        :'assets_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.scheduler.service', 'Scheduler Service', 'Scheduler', 'Runs scheduled jobs on their cron expressions.',
        'scheduler_service@system.ores', 1, true,
        '', '',
        :'scheduler_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.reporting.service', 'Reporting Service', 'Reporting', 'Serves report definitions and risk report configurations, and tracks each report instance through its lifecycle.',
        'reporting_service@system.ores', 1, true,
        '', '',
        :'reporting_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.telemetry.service', 'Telemetry Service', 'Telemetry', 'Stores logs, service heartbeats and message-bus samples, and serves them to the operations screens.',
        'telemetry_service@system.ores', 1, true,
        '', '',
        :'telemetry_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.trading.service', 'Trading Service', 'Trading', 'Serves trades, their instruments, lifecycle events and party roles.',
        'trading_service@system.ores', 1, true,
        '', '',
        :'trading_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.compute.service', 'Compute Service', 'Compute Grid', 'Orchestrates the compute grid: hosts, apps, batches and the work units it hands to the wrapper nodes.',
        'compute_service@system.ores', 1, true,
        '', '',
        :'compute_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.synthetic.service', 'Synthetic Data Service', 'Synthetic', 'Generates synthetic market data from its generation configs and publishes the ticks.',
        'synthetic_service@system.ores', 1, true,
        '', '',
        :'synthetic_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.workflow.service', 'Workflow Service', 'Workflow Orchestration', 'Runs multi-step workflows such as tenant provisioning, step by step, with compensation when a step fails.',
        'workflow_service@system.ores', 1, true,
        '', '',
        :'workflow_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.ore.service', 'ORE Service', 'ORE Import', 'Imports and exports ORE documents and market data, and plans imports into the domain model.',
        'ore_service@system.ores', 1, true,
        '', '',
        :'ore_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.marketdata.service', 'Market Data Service', 'Market Data', 'Serves market series, observations and fixings.',
        'marketdata_service@system.ores', 1, true,
        '', '',
        :'marketdata_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.analytics.service', 'Analytics Service', 'Analytics', 'Serves pricing configuration: pricing models, engine types and product parameter mappings.',
        'analytics_service@system.ores', 1, true,
        '', '',
        :'analytics_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.http.server', 'HTTP Server', 'HTTP API gateway', 'Serves the REST API, projecting the services'' operations onto HTTP routes.',
        'http_user@system.ores', 1, true,
        '', '',
        :'http_user',
        'http_gateway',
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.test.provider', 'Test Identity Provider', 'An identity provider a suite proves a sign-in through', 'Speaks OpenID Connect discovery, authorization, the token endpoint and the key set, and approves everyone who asks, so a suite proves a sign-in with no Google account and no network.',
        '', 1, false,
        'script', 'build/scripts/test_oidc_provider.py',
        null,
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.web.service', 'Web Service', 'TypeScript web interface. One process serves the browser bundle and the HTTP API on ORES_WEB_PORT, and reaches the services over NATS.', 'Serves the web interface and its API, and reaches the services over the message bus on the browser''s behalf.',
        '', 1, true,
        'node', 'packages/bff/dist/main.js',
        null,
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.storage.service', 'Storage Service', 'Object Storage', 'Stores and serves files as objects over the message bus.',
        'storage_service@system.ores', 1, true,
        '', '',
        :'storage_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.inbox.service', 'Inbox Service', 'Inbox', 'Serves approval requests and notifications: what waits on a person''s decision, and what a person is told.',
        'inbox_service@system.ores', 1, true,
        '', '',
        :'inbox_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.marketdata.official', 'Official Rates Adapter', 'Official rates adapter. Reads the daily rates that central banks and public bodies publish, through Frankfurter, and sends them to the market data service as fixings. It has no database.', 'Reads the daily rates central banks publish and sends them to the market data service as fixings.',
        'marketdata_official@system.ores', 1, true,
        '', '',
        :'marketdata_official_user',
        'marketdata_official',
        'services/marketdata_official_password')
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.compute.wrapper', 'Compute Wrapper', 'Compute grid worker nodes. {host_id} = stable UUID derived from hostname:replica_index; {work_dir} = ../run/wrappers/node_N, the node''s own scratch; the package cache is ../run/packages, one directory per host shared by every replica; all replicas share the same certificate (ores.compute.wrapper.crt).', 'Runs work units from the compute grid on one node and reports their results and logs.',
        '', 5, true,
        '', '',
        :'compute_wrapper_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;

insert into ores_telemetry_services_tbl
    (service_name, display_name, description, summary, email, replicas, enabled,
     runtime, entry_point, service_account, vault_consumer, password_secret)
values ('ores.vault.service', 'Vault Service', 'Vault', 'Keeps the secrets ORE must present to another party, sealed under a key that lives outside the database, and seals each answer to the consumer that asked.',
        'vault_service@system.ores', 1, true,
        '', '',
        :'vault_service_user',
        null,
        null)
on conflict (service_name) do update set
    display_name = excluded.display_name,
    description = excluded.description,
    summary = excluded.summary,
    email = excluded.email,
    replicas = excluded.replicas,
    enabled = excluded.enabled,
    runtime = excluded.runtime,
    entry_point = excluded.entry_point,
    service_account = excluded.service_account,
    vault_consumer = excluded.vault_consumer,
    password_secret = excluded.password_secret;


\echo '--- Service Dependencies ---'

-- The catalogue owns the whole table, so a run clears what the registry no
-- longer states rather than leaving it behind.
delete from ores_telemetry_service_dependencies_tbl;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.iam.service', v.depends_on
from (values (null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.iam.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.refdata.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.refdata.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.dq.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.dq.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.variability.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.variability.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.assets.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.assets.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.scheduler.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.scheduler.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.reporting.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.reporting.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.telemetry.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.telemetry.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.trading.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.trading.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.compute.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.compute.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.synthetic.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.synthetic.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.workflow.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.workflow.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.ore.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.ore.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.marketdata.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.marketdata.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.analytics.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.analytics.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.http.server', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.http.server'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.test.provider', v.depends_on
from (values (null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.test.provider'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.web.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.web.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.storage.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.storage.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.inbox.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.inbox.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.marketdata.official', v.depends_on
from (values ('ores.marketdata.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.marketdata.official'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.compute.wrapper', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.compute.wrapper'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.vault.service', v.depends_on
from (values ('ores.iam.service'),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.vault.service'
on conflict do nothing;


\echo '--- Service Grants ---'

-- The catalogue owns the whole table, so a run clears what the registry no
-- longer states rather than leaving it behind.
delete from ores_telemetry_service_grants_tbl;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.iam.service', 'dml', v.prefix, v.comment
from (values ('ores_iam_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.iam.service', 'select', v.prefix, v.comment
from (values ('ores_assets_', $comment$The Acme provisioner (internal-impersonation orchestrator) checks the new tenant's own images for an already-copied logo (RLS-visible, just needs the table grant), then reads the system-tenant template via a security-definer function (see Execute prefixes below).$comment$),('ores_dq_', $comment$grant_cross_entity_access (tenant_handler.hpp) reads role/ business_unit_code straight from the DQ accounts artefact tables already published by the office loop, to identify which staff get cross-entity party membership -- ores_iam_accounts_tbl itself carries no business-unit reference to query this from post-publish.$comment$),('ores_refdata_', $comment$The account_party junction's soft-FK validation (ores_iam_account_parties_insert_fn) reads the party row in ores_refdata_parties_tbl under the plain invoker idiom. Regeneration dropped the function's legacy SECURITY DEFINER attribute, and that made this grant load-bearing (see iam_account_party_create.sql).$comment$),('ores_geo_', $comment$The login path resolves the caller's country through ores_geo_ip2country_lookup_fn (auth_handler.hpp), which selects from ores_geo_ip2country_tbl on the invoker's own behalf. Without the grant the lookup is refused with "permission denied for table ores_geo_ip2country_tbl", the sign-in logs it and continues, and every session loses the country it would have carried.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.iam.service', 'execute', v.prefix, v.comment
from (values ('ores_assets_get_template_image_', $comment$Security-definer function that reads the system-tenant template image across the tenant-isolation RLS policy (see ores_assets_get_template_image_fn).$comment$),('ores_iam_unapplied_role_grants_', $comment$Security-definer reconciliation that lists, across every tenant, the roles approved role requests asked for and their accounts do not yet hold (see ores_iam_unapplied_role_grants_fn).$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'dml', v.prefix, v.comment
from (values ('ores_refdata_', $comment$$comment$),('ores_inbox_approval_requests_', $comment$Raising a request for a gated change, and applying it, are the refdata service's work, so it writes the request, its parts and the notices that tell the deciders and the person who asked. It writes one decision: the system's, when the approvals mode closes the request on the raise. Every decision of a person and every other kind of notice row belongs to the inbox service.$comment$),('ores_inbox_approval_request_parts_', $comment$$comment$),('ores_inbox_approval_decisions_', $comment$$comment$),('ores_inbox_notifications_', $comment$$comment$),('ores_inbox_notification_arguments_', $comment$$comment$),('ores_inbox_notification_recipients_', $comment$$comment$),('ores_inbox_notification_deliveries_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'select', v.prefix, v.comment
from (values ('ores_variability_', $comment$$comment$),('ores_assets_', $comment$Parties/counterparties validate image_id as a soft FK against ores_assets_images_tbl (see refdata_parties_create.sql).$comment$),('ores_inbox_approval_', $comment$The raise reads the kind, the policy and the parts, and the triggers of the rows it writes check the state, the request and the account. A notice checks its kind, channel and outcome. The notice tables themselves are not readable: a person's notices are the person's own.$comment$),('ores_inbox_notification_kinds_', $comment$$comment$),('ores_inbox_notification_channels_', $comment$$comment$),('ores_inbox_delivery_outcome_types_', $comment$$comment$),('ores_iam_accounts_', $comment$$comment$),('ores_iam_account_parties_', $comment$A read of an account is limited by a restrictive policy that looks at the parties the caller's account works in, and a policy runs with the privileges of the caller, so the service must be able to read the account-party links.$comment$),('ores_variability_system_settings_', $comment$The approvals mode: the service raises approvals with the inbox library, in its own session, and the library reads the mode on every raise.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'execute', v.prefix, v.comment
from (values ('ores_refdata_publish_', $comment$$comment$),('ores_refdata_book_change_parties_', $comment$The book apply workflow runs for the tenant, which has no party, and a book belongs to a party. This security-definer function answers the parties of one request's lines so the apply can scope itself to them and to no others (see refdata_book_change_parties_fn_create.sql).$comment$),('ores_refdata_counterparty_change_parties_', $comment$The counterparty apply workflow runs for the tenant, which has no party, and a link between a party and a counterparty belongs to a party. This security-definer function answers the parties of one request's link lines so the apply can scope itself to them (see refdata_counterparty_change_parties_fn_create.sql).$comment$),('ores_refdata_portfolio_change_parties_', $comment$The portfolio apply workflow runs for the tenant, which has no party, and a portfolio belongs to a party. This security-definer function answers the parties of one request's lines so the apply can scope itself to them (see refdata_portfolio_change_parties_fn_create.sql).$comment$),('ores_refdata_book_delete_refusal_', $comment$A removal of a book or a portfolio first asks whether the row may go: a book that holds trades and a portfolio that holds a book or a portfolio may not (see refdata_delete_refusals_fn_create.sql).$comment$),('ores_refdata_portfolio_delete_refusal_', $comment$$comment$),('ores_assets_get_template_image_', $comment$The LEI party publish copies the system tenant's template logo onto a known-LEI counterparty, and reads it through the same security-definer accessor the Acme provisioner uses (see refdata_publish_from_dq_create.sql). The accessor no longer carries the default PUBLIC grant, so this role needs it named here.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.dq.service', 'dml', v.prefix, v.comment
from (values ('ores_dq_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.dq.service', 'select', v.prefix, v.comment
from (values ('ores_assets_images_', $comment$An artefact row whose point is a picture holds the image's id, and the contents read answers the image's code so a screen can draw it instead of resolving a reference. The read joins the image for one page of rows, which is why this service reads the images table and not one security-definer accessor: the join is per row and a function call per row would be the same read with a wrapper around it. The policy already admits the system tenant's images, so nothing here reads across it.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.dq.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.variability.service', 'dml', v.prefix, v.comment
from (values ('ores_variability_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.variability.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.variability.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.assets.service', 'dml', v.prefix, v.comment
from (values ('ores_assets_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.assets.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.assets.service', 'execute', v.prefix, v.comment
from (values ('ores_assets_publish_', $comment$$comment$),('ores_assets_get_template_image_fn', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.scheduler.service', 'dml', v.prefix, v.comment
from (values ('ores_scheduler_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.scheduler.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.scheduler.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.reporting.service', 'dml', v.prefix, v.comment
from (values ('ores_reporting_', $comment$$comment$),('ores_inbox_approval_requests_', $comment$A change to a number-changing group of engine run settings is a proposal, so the service raises the approval request that decides it and writes the parts of that request. It writes one decision: the system's, when a policy closes the request on the raise. Every decision of a person belongs to the inbox service.$comment$),('ores_inbox_approval_request_parts_', $comment$$comment$),('ores_inbox_approval_decisions_', $comment$$comment$),('ores_inbox_notifications_', $comment$$comment$),('ores_inbox_notification_arguments_', $comment$$comment$),('ores_inbox_notification_recipients_', $comment$$comment$),('ores_inbox_notification_deliveries_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.reporting.service', 'select', v.prefix, v.comment
from (values ('ores_dq_fsm_', $comment$The report_instance_lifecycle state map loads from DQ's own tables, through fsm_state_repository::read_latest_by_machine_name: a state's name is unique only within its machine, so the machine is resolved where its name lives.$comment$),('ores_inbox_approval_', $comment$The raise reads the kind, the parts the kind names, and the decisions the request has taken, through the approval lifecycle. It reads the account the actor signs in as, which is the account the request is raised for.$comment$),('ores_inbox_notification_kinds_', $comment$$comment$),('ores_inbox_notification_channels_', $comment$$comment$),('ores_inbox_delivery_outcome_types_', $comment$$comment$),('ores_iam_accounts_', $comment$$comment$),('ores_iam_account_parties_', $comment$A read of an account is limited by a policy that looks at the account-party links, and a policy runs with the privileges of the caller.$comment$),('ores_variability_system_settings_', $comment$The approvals mode: the service raises approvals with the inbox library, in its own session, and the library reads the mode on every raise.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.reporting.service', 'execute', v.prefix, v.comment
from (values ('ores_reporting_publish_', $comment$$comment$),('ores_reporting_unapplied_', $comment$The apply of an approved cut authorisation is a reconciliation: it reads every tenant's decided requests that the cut has not been stamped with, and writes each cut in its own tenant. The function runs as its owner, so the inbox's tables need no grant here.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.telemetry.service', 'dml', v.prefix, v.comment
from (values ('ores_telemetry_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.telemetry.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.telemetry.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.trading.service', 'dml', v.prefix, v.comment
from (values ('ores_trading_', $comment$$comment$),('ores_inbox_approval_requests_', $comment$Raising an operational authorisation request when an actual trade goes live is the trading service's work, so it writes the request and the notices that tell the deciders. It writes one decision: the system's, when a policy closes the request on the raise. Every decision of a person belongs to the inbox service. An operational authorisation names no part, so the service writes no part row.$comment$),('ores_inbox_approval_decisions_', $comment$$comment$),('ores_inbox_notifications_', $comment$$comment$),('ores_inbox_notification_arguments_', $comment$$comment$),('ores_inbox_notification_recipients_', $comment$$comment$),('ores_inbox_notification_deliveries_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.trading.service', 'select', v.prefix, v.comment
from (values ('ores_inbox_approval_', $comment$The raise reads the kind, and the triggers of the rows it writes check the state, the request and the account. A notice checks its kind, channel and outcome.$comment$),('ores_inbox_notification_kinds_', $comment$$comment$),('ores_inbox_notification_channels_', $comment$$comment$),('ores_inbox_delivery_outcome_types_', $comment$$comment$),('ores_iam_accounts_', $comment$$comment$),('ores_iam_account_parties_', $comment$A read of an account is limited by a policy that looks at the account-party links, and a policy runs with the privileges of the caller.$comment$),('ores_variability_system_settings_', $comment$The approvals mode: the service raises approvals with the inbox library, in its own session, and the library reads the mode on every raise.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.trading.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.service', 'dml', v.prefix, v.comment
from (values ('ores_compute_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.synthetic.service', 'dml', v.prefix, v.comment
from (values ('ores_synthetic_', $comment$$comment$),('ores_refdata_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.synthetic.service', 'select', v.prefix, v.comment
from (values ('ores_iam_', $comment$$comment$),('ores_marketdata_', $comment$$comment$),('ores_dq_', $comment$$comment$),('ores_trading_', $comment$$comment$),('ores_variability_', $comment$$comment$),('ores_assets_', $comment$$comment$),('ores_reporting_', $comment$$comment$),('ores_scheduler_', $comment$$comment$),('ores_compute_', $comment$$comment$),('ores_telemetry_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.synthetic.service', 'execute', v.prefix, v.comment
from (values ('ores_synthetic_publish_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.workflow.service', 'dml', v.prefix, v.comment
from (values ('ores_workflow_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.workflow.service', 'select', v.prefix, v.comment
from (values ('ores_dq_fsm_', $comment$The workflow_instance and workflow_step state maps load from DQ's own tables, through fsm_state_repository::read_latest_by_machine_name: a state's name is unique only within its machine, so the machine is resolved where its name lives.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.workflow.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.ore.service', 'dml', v.prefix, v.comment
from (values ('ores_ore_', $comment$The service owns the description of ORE: the files of an ORE run, their categories and their contents per release.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.ore.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.ore.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.service', 'dml', v.prefix, v.comment
from (values ('ores_marketdata_', $comment$$comment$),('ores_inbox_approval_requests_', $comment$The publish is a request, so the service raises one and reads the decision. It writes the request and its parts, and reads the kinds that say who decides, the states a request moves through, and the parts it names. A curve of the tenant's own party needs nobody, so the service closes that request in the same act and writes the decision that closed it, which is why it writes the decisions too.$comment$),('ores_inbox_approval_request_parts_', $comment$$comment$),('ores_inbox_approval_decisions_', $comment$$comment$),('ores_inbox_notifications_', $comment$The notices a published curve raises. A component that tells the readers of its own record writes the notice itself, as the reference data and reporting services already do for the kinds they raise; the inbox owns the rows and the raise function, and the reader resolves the audience the same way.$comment$),('ores_inbox_notification_arguments_', $comment$$comment$),('ores_inbox_notification_recipients_', $comment$$comment$),('ores_inbox_notification_deliveries_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.service', 'select', v.prefix, v.comment
from (values ('ores_refdata_', $comment$$comment$),('ores_ore_', $comment$$comment$),('ores_inbox_approval_', $comment$$comment$),('ores_iam_accounts_', $comment$$comment$),('ores_iam_account_parties_', $comment$A read of an account is limited by a policy that looks at the account-party links, and a policy runs with the privileges of the caller.$comment$),('ores_variability_system_settings_', $comment$The approvals mode: the service raises approvals with the inbox library, in its own session, and the library reads the mode on every raise.$comment$),('ores_synthetic_fx_vol_surface_feeds_', $comment$A party's synthetic feeds. The subscribe step routes a party to the synthetic sources it runs, and those rows are the synthetic service's: the catalogue is written here, the sources are read there.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.analytics.service', 'dml', v.prefix, v.comment
from (values ('ores_analytics_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.analytics.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.analytics.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.http.server', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.http.server', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.http.server', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.test.provider', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.test.provider', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.test.provider', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.web.service', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.web.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.web.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.storage.service', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.storage.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.storage.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.inbox.service', 'dml', v.prefix, v.comment
from (values ('ores_inbox_', $comment$$comment$),('ores_variability_system_settings_', $comment$The approvals mode: the inbox reads it on every raise and writes it when a tenant changes it.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.inbox.service', 'select', v.prefix, v.comment
from (values ('ores_iam_', $comment$A notification raised to a permission resolves its recipients from the accounts, roles and permissions IAM holds.$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.inbox.service', 'execute', v.prefix, v.comment
from (values ('ores_inbox_expire_approval_requests_', $comment$Security-definer sweeps that read across every tenant: one closes the approval requests nobody answered before their kind's deadline (see ores_inbox_expire_approval_requests_fn) and one answers the requests close to running out so the service can warn their deciders (see ores_inbox_remind_expiring_approval_requests_fn). A third lists the approved requests whose apply has not finished, so the service can resume each one (see ores_inbox_stalled_applies_fn). The inbox owns the requests, so it is the service that runs all three.$comment$),('ores_inbox_remind_expiring_approval_requests_', $comment$$comment$),('ores_inbox_stalled_applies_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.official', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.official', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.official', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.wrapper', 'dml', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.wrapper', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.compute.wrapper', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.vault.service', 'dml', v.prefix, v.comment
from (values ('ores_vault_', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.vault.service', 'select', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.vault.service', 'execute', v.prefix, v.comment
from (values (null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;


\echo '--- Service Database Access ---'

-- The catalogue owns the whole table, so a run clears what the registry no
-- longer states rather than leaving it behind.
delete from ores_telemetry_service_db_access_tbl;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.iam.service', 'iam_service', 'IAM_SERVICE', 'IamService',
        :'iam_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.refdata.service', 'refdata_service', 'REFDATA_SERVICE', 'RefdataService',
        :'refdata_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.dq.service', 'dq_service', 'DQ_SERVICE', 'DqService',
        :'dq_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.variability.service', 'variability_service', 'VARIABILITY_SERVICE', 'VariabilityService',
        :'variability_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.assets.service', 'assets_service', 'ASSETS_SERVICE', 'AssetsService',
        :'assets_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.scheduler.service', 'scheduler_service', 'SCHEDULER_SERVICE', 'SchedulerService',
        :'scheduler_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.reporting.service', 'reporting_service', 'REPORTING_SERVICE', 'ReportingService',
        :'reporting_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.telemetry.service', 'telemetry_service', 'TELEMETRY_SERVICE', 'TelemetryService',
        :'telemetry_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.trading.service', 'trading_service', 'TRADING_SERVICE', 'TradingService',
        :'trading_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.compute.service', 'compute_service', 'COMPUTE_SERVICE', 'ComputeService',
        :'compute_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.synthetic.service', 'synthetic_service', 'SYNTHETIC_SERVICE', 'SyntheticService',
        :'synthetic_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.workflow.service', 'workflow_service', 'WORKFLOW_SERVICE', 'WorkflowService',
        :'workflow_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.ore.service', 'ore_service', 'ORE_SERVICE', 'OreService',
        :'ore_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.marketdata.service', 'marketdata_service', 'MARKETDATA_SERVICE', 'MarketdataService',
        :'marketdata_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.analytics.service', 'analytics_service', 'ANALYTICS_SERVICE', 'AnalyticsService',
        :'analytics_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.storage.service', 'storage_service', 'STORAGE_SERVICE', 'StorageService',
        :'storage_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.inbox.service', 'inbox_service', 'INBOX_SERVICE', 'InboxService',
        :'inbox_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;

insert into ores_telemetry_service_db_access_tbl
    (service_name, psql_var, env_key, iam_role, account_var)
values ('ores.vault.service', 'vault_service', 'VAULT_SERVICE', 'VaultService',
        :'vault_service_user')
on conflict (service_name) do update set
    psql_var = excluded.psql_var,
    env_key = excluded.env_key,
    iam_role = excluded.iam_role,
    account_var = excluded.account_var;


\echo '--- Service Secret References ---'

-- The catalogue owns the whole table, so a run clears what the registry no
-- longer states rather than leaving it behind.
delete from ores_telemetry_service_secret_refs_tbl;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.iam.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.iam.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.refdata.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.refdata.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.dq.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.dq.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.variability.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.variability.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.assets.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.assets.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.scheduler.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.scheduler.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.reporting.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.reporting.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.telemetry.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.telemetry.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.trading.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.trading.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.compute.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.compute.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.synthetic.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.synthetic.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.workflow.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.workflow.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.ore.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.ore.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.marketdata.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.marketdata.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.analytics.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.analytics.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.http.server', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.http.server', 'placed_secret', v.secret
from (values ('identity_providers'),(null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.test.provider', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.test.provider', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.web.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.web.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.storage.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.storage.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.inbox.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.inbox.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.marketdata.official', 'publisher_key', v.key
from (values ('banxico_api_key'),('bcch_user'),('bcch_password'),('riksbank_api_key'),(null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.marketdata.official', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.compute.wrapper', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.compute.wrapper', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.vault.service', 'publisher_key', v.key
from (values (null)) as v(key)
where v.key is not null
on conflict do nothing;

insert into ores_telemetry_service_secret_refs_tbl
    (service_name, ref_kind, name)
select 'ores.vault.service', 'placed_secret', v.secret
from (values (null)) as v(secret)
where v.secret is not null
on conflict do nothing;


-- Summary
select 'Services' as entity, count(*) as count from ores_telemetry_services_tbl;
select 'Service Dependencies' as entity, count(*) as count
from ores_telemetry_service_dependencies_tbl;
select 'Service Grants' as entity, count(*) as count from ores_telemetry_service_grants_tbl;
select 'Service Database Access' as entity, count(*) as count
from ores_telemetry_service_db_access_tbl;
select 'Service Secret References' as entity, count(*) as count
from ores_telemetry_service_secret_refs_tbl;
