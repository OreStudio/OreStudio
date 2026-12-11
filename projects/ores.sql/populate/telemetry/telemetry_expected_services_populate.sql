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
values ('ores.iam.service', 'IAM Service', '', 'Signs people and services in, issues their tokens, and serves tenants, accounts, roles and permissions.',
        '', 1, true,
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
values ('ores.refdata.service', 'Reference Data Service', '', 'Serves reference data: currencies, countries, parties, counterparties, books, portfolios and market conventions.',
        '', 1, true,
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
values ('ores.dq.service', 'Data Quality Service', '', 'Serves data quality: datasets and their bundles, code domains, badges and severities, and publishes datasets into tenants.',
        '', 1, true,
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
values ('ores.variability.service', 'Variability Service', '', 'Serves the typed system settings each tenant and party keeps, with their history.',
        '', 1, true,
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
values ('ores.assets.service', 'Assets Service', '', 'Serves images, their tags and the pictures attached to accounts and parties.',
        '', 1, true,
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
values ('ores.scheduler.service', 'Scheduler Service', '', 'Runs scheduled jobs on their cron expressions.',
        '', 1, true,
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
values ('ores.reporting.service', 'Reporting Service', '', 'Serves report definitions and risk report configurations, and tracks each report instance through its lifecycle.',
        '', 1, true,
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
values ('ores.telemetry.service', 'Telemetry Service', '', 'Stores logs, service heartbeats and message-bus samples, and serves them to the operations screens.',
        '', 1, true,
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
values ('ores.trading.service', 'Trading Service', '', 'Serves trades, their instruments, lifecycle events and party roles.',
        '', 1, true,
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
values ('ores.compute.service', 'Compute Service', '', 'Orchestrates the compute grid: hosts, apps, batches and the work units it hands to the wrapper nodes.',
        '', 1, true,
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
values ('ores.synthetic.service', 'Synthetic Data Service', '', 'Generates synthetic market data from its generation configs and publishes the ticks.',
        '', 1, true,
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
values ('ores.workflow.service', 'Workflow Service', '', 'Runs multi-step workflows such as tenant provisioning, step by step, with compensation when a step fails.',
        '', 1, true,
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
values ('ores.ore.service', 'ORE Service', '', 'Imports and exports ORE documents and market data, and plans imports into the domain model.',
        '', 1, true,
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
values ('ores.marketdata.service', 'Market Data Service', '', 'Serves market series, observations and fixings.',
        '', 1, true,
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
values ('ores.analytics.service', 'Analytics Service', '', 'Serves pricing configuration: pricing models, engine types and product parameter mappings.',
        '', 1, true,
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
values ('ores.http.server', 'HTTP Server', '', 'Serves the REST API, projecting the services'' operations onto HTTP routes.',
        '', 1, true,
        '', '',
        :'http_user',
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
values ('ores.test.provider', 'Test Identity Provider', '', 'Speaks OpenID Connect discovery, authorization, the token endpoint and the key set, and approves everyone who asks, so a suite proves a sign-in with no Google account and no network.',
        '', 1, false,
        '', '',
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
values ('ores.web.service', 'Web Service', '', 'Serves the web interface and its API, and reaches the services over the message bus on the browser''s behalf.',
        '', 1, true,
        '', '',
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
values ('ores.storage.service', 'Storage Service', '', 'Stores and serves files as objects over the message bus.',
        '', 1, true,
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
values ('ores.inbox.service', 'Inbox Service', '', 'Serves approval requests and notifications: what waits on a person''s decision, and what a person is told.',
        '', 1, true,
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
values ('ores.marketdata.official', 'Official Rates Adapter', '', 'Reads the daily rates central banks publish and sends them to the market data service as fixings.',
        '', 1, true,
        '', '',
        :'marketdata_official_user',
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
values ('ores.compute.wrapper', 'Compute Wrapper', '', 'Runs work units from the compute grid on one node and reports their results and logs.',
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
values ('ores.vault.service', 'Vault Service', '', 'Keeps the secrets ORE must present to another party, sealed under a key that lives outside the database, and seals each answer to the consumer that asked.',
        '', 1, true,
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
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.refdata.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.dq.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.dq.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.variability.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.variability.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.assets.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.assets.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.scheduler.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.scheduler.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.reporting.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.reporting.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.telemetry.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.telemetry.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.trading.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.trading.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.compute.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.compute.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.synthetic.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.synthetic.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.workflow.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.workflow.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.ore.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.ore.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.marketdata.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.marketdata.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.analytics.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.analytics.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.http.server', v.depends_on
from (values (''),(null)) as v(depends_on)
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
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.web.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.storage.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.storage.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.inbox.service', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.inbox.service'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.marketdata.official', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.marketdata.official'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.compute.wrapper', v.depends_on
from (values (''),(null)) as v(depends_on)
where v.depends_on is not null
  and v.depends_on <> 'ores.compute.wrapper'
on conflict do nothing;

insert into ores_telemetry_service_dependencies_tbl
    (service_name, depends_on_service_name)
select 'ores.vault.service', v.depends_on
from (values (''),(null)) as v(depends_on)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.iam.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.iam.service', 'execute', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'dml', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.refdata.service', 'execute', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.dq.service', 'dml', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.dq.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.scheduler.service', 'dml', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.reporting.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.reporting.service', 'execute', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.telemetry.service', 'dml', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.trading.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.synthetic.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.synthetic.service', 'execute', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.workflow.service', 'dml', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.workflow.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.marketdata.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.inbox.service', 'select', v.prefix, v.comment
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
where v.prefix is not null
on conflict (service_name, grant_kind, prefix) do update set comment = excluded.comment;

insert into ores_telemetry_service_grants_tbl
    (service_name, grant_kind, prefix, comment)
select 'ores.inbox.service', 'execute', v.prefix, v.comment
from (values ('', $comment$$comment$),('', $comment$$comment$),('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values ('', $comment$$comment$),(null, null)) as v(prefix, comment)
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
from (values (null)) as v(secret)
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
from (values (null)) as v(key)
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
