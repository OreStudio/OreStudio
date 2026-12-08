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
 * Dataset Bundle Member Population Script
 *
 * Seeds the database with dataset bundle membership definitions.
 * This script is idempotent.
 */

DO $$
BEGIN
    -- =============================================================================
    -- System Core Bundle Members
    -- =============================================================================

    -- --- System Core Bundle Members ---

    -- The datasets the installation itself is read from, published into the
    -- system tenant before any tenant is provisioned. A coding-scheme
    -- validator resolves its scheme against the system tenant, a template
    -- image is read from it across the tenant-isolation policy, and several
    -- reference reads treat its rows as a shared overlay on the tenant's own
    -- ("tenant_id in (p_tenant_id, system)"). None of these rides a profile,
    -- because a profile describes one tenant and these rows never belong to
    -- one.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'iso.coding_schemes', 1);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'fpml.coding_schemes', 2);
    -- Default administrator pictures; the attach step binds them by code.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'assets.system_avatars', 4);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'ore.asset_class', 9);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.market_data_providers', 10);

    -- The provider feeds: system collections, one for each provider that has feeds of a
    -- kind the platform simulates. They publish after the provider catalogue they name,
    -- into the system tenant under its system party, and run there once.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.lseg', 11);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.ice', 12);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.tradeweb', 13);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.bloomberg', 14);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.latent', 17);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'synthetic.feeds.uniform_demo', 16);

    -- The ORE parameter documentation. The parameters and their value domains
    -- belong to the platform, which defines them. The system tenant's rows are
    -- what the validators of the configuration parameters read, and its rows
    -- are what a tenant's screens read too: the read admits the system
    -- tenant's rows beside the caller's own, so no tenant holds a copy.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'ore.parameter_value_domains', 17);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'ore.parameters', 18);

    -- The adapter and supplier catalogues. Like the providers, they are
    -- installation data: the system tenant owns them, every tenant reads them,
    -- and nobody adds a row from a screen. A session configures one adapter at
    -- one supplier, so the two publish before anything that names them.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'marketdata.adapters', 19);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'marketdata.suppliers', 20);

    -- The instrument conventions, for the derived source of FX volatility quotes:
    -- it runs in the system tenant, where the feeds run, and reads the FX option
    -- convention of each pair it quotes from there. Each party of a tenant gets
    -- its own copy through party_essentials; this one is the system party's.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'refdata.conventions', 21);

    -- The FX volatility surface blueprints: one recipe for each pair the derived source
    -- quotes. Each names the pair's FX option convention, so it follows the conventions.
    -- Provisioning copies every one of them to each party.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'refdata.fx_vol_surface_blueprints', 22);

    -- The FX forward blueprints: one recipe for each pair that has a spot and a funding
    -- curve in each currency. Provisioning copies every one of them to each party.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'refdata.fx_forward_blueprints', 26);

    -- Housekeeping: the jobs the scheduler fires and the policies that bound
    -- each store. The platform authors both, so one copy lives in the system
    -- tenant and no tenant holds its own. A policy names a table and not a job,
    -- so neither depends on the other.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'scheduler.job_definitions', 23);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'scheduler.retention_policies', 24);

    -- The stores those policies name. The catalogue is what lets a person read a
    -- store's name instead of its table, and what every other screen, the sweep
    -- and the alerts agree on, so it travels with the policies it describes.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'system_core', 'scheduler.retained_stores', 25);

    -- =============================================================================
    -- World Bundle Members
    -- =============================================================================


    -- --- World Bundle Members ---

    -- The world catalogue is published into the system tenant and nowhere else.
    -- A tenant reads these rows where they lie, through the shared-reference
    -- read, and holds no copy of a fact that has one correct value.

    -- Visual assets: the flag of each country, drawn beside it.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'assets.country_flags', 1);

    -- Geolocation
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'geo.ip2country', 2);

    -- ISO Standards
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'iso.countries', 10);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'iso.currencies', 11);
    -- The currencies ISO 4217 does not code, such as CNH, which a feed quotes.
    -- Without them a feed publishes only while the currency table is still
    -- empty, which its check lets through.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.non_iso_currency', 114);
    -- The equity underlyings a population draws. A trade that named one no
    -- catalogue holds is refused when it is written, so the catalogue has to
    -- publish before the population runs.
    -- The commodity vocabulary the same population draws on, with the same
    -- reason for publishing it before a population runs.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.commodities', 12);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.equity_underlyings', 12);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_pairs', 12);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_pair_conventions', 13);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.calendar_types', 14);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.calendars', 15);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_calendars', 16);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_pair_convention_calendars', 17);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_countries', 18);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.tenor_schedules', 19);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.calendar_exceptions', 19);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.calendar_events', 20);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_groups', 21);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'refdata.currency_currency_groups', 22);

    -- FpML Standards
    -- NOTE: iso.coding_schemes/fpml.coding_schemes are deliberately NOT members
    -- of this bundle. They are the system tenant's, published by the
    -- system_core bundle before any tenant is provisioned, and every
    -- coding-scheme validator checks the system tenant's rows. Publishing them
    -- here as well produced dead, RLS-visible duplicate rows (every code
    -- appearing twice in tenant-scoped combos) with no validator ever
    -- consulting the tenant-owned copy.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.account_type', 101);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.asset_class', 102);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.asset_measure', 103);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.benchmark_rate', 104);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.business_center', 105);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.business_process', 106);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.cashflow_type', 107);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.cftc_entity_classification', 108);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.cftc_organization_type', 109);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.entity_type', 110);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.hkma_rewrite_party_relationship_type', 111);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.hkma_rewrite_regulatory_corporate_sector', 112);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.local_jurisdiction', 113);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.party_relationship_type', 115);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.party_role', 116);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.party_role_type', 117);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.person_role', 118);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.regulatory_corporate_sector', 119);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.reporting_regime', 120);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'fpml.supervisory_body', 121);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'world', 'ore.script_library', 122);

    -- =============================================================================
    -- Tenant Defaults Bundle Members
    -- =============================================================================

    -- The configuration a tenant starts with and may change. It is tenant-level
    -- and tenant-wide: it names no party, and no other tenant reads it. Every
    -- one of these has a live tenant write path, which is what distinguishes
    -- them from the world catalogue.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'tenant_defaults', 'ore.badge_severities', 10);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'tenant_defaults', 'ore.badge_definitions', 20);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'tenant_defaults', 'ore.code_domains', 30);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'tenant_defaults', 'ore.badge_mappings', 40);

    -- =============================================================================
    -- Crypto Bundle Members
    -- =============================================================================


    -- --- Crypto Bundle Members ---

    -- The cryptocurrency slice, and the one catalogue only it carries. Every
    -- other dataset a crypto installation needs is in the world catalogue,
    -- which publishes into the same tenant; listing it here again would be a
    -- second membership for a dataset that has one.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'crypto', 'assets.crypto_icons', 2);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'crypto', 'crypto.small', 20);

    -- =============================================================================
    -- Risk Management Bundle Members
    -- =============================================================================


    -- --- Risk Management Bundle Members ---
    -- Reports reference the book/portfolio tree, so both live together: a
    -- new party-scoped dataset in this bundle never requires a client code
    -- change, only a new row here. The risk report configs ride with them:
    -- a config resolves a report definition and scopes to the root
    -- portfolio, so it needs the definitions and the organisation data in
    -- the same publish.

    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'risk_management', 'testdata.business_units', 10);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'risk_management', 'testdata.portfolios', 20);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'risk_management', 'testdata.books', 30);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'risk_management', 'ore.report_definitions', 40);

    -- --- CRM Cross-Rates Matrix Topology Bundle Members ---

    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'crm_topology', 'refdata.crm_topology_bundles', 10);

    -- --- GLEIF LEI Hierarchy Import Bundle Members ---

    -- The run publishes the parties under the root LEI it is given, so that
    -- member is required. Every other member is a rung: the legal entity
    -- catalogue the parties are derived from, and the wider party slices. The
    -- GLEIF entity and relationship artefacts are read by
    -- ores_refdata_publish_lei_parties_from_dq_fn from the staging tables the
    -- dependency graph in lei_dataset_dependency_populate.sql orders; the
    -- relationship datasets carry no publish target, so they are members of no
    -- bundle. Same shape as acme_lei_import, which lists only
    -- acme.lei_parties.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_hierarchy', 'gleif.lei_parties.small', 10);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_hierarchy', 'gleif.lei_parties.tiny', 11, true);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_hierarchy', 'gleif.lei_parties.large', 12, true);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_hierarchy', 'gleif.lei_entities.tiny', 20, true);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_hierarchy', 'gleif.lei_entities.small', 21, true);

    -- --- GLEIF Counterparties Bundle Members ---

    -- The GLEIF records a tenant trades against. The LEI record is a world
    -- fact, but the counterparty and the alias that names it are the tenant's
    -- own rows, so both datasets are tenant datasets and neither belongs to
    -- the world catalogue. Every member is a rung, and a caller names the
    -- slice it wants: publishing the whole golden copy would force a
    -- thirteen-thousand-entity corpus on a tenant that wants a handful. Tiny
    -- covers every region and is what the demo tenants ask for; small and
    -- large are for work where the volume is the point.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_counterparties', 'gleif.lei_counterparties.tiny', 10, true);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_counterparties', 'gleif.lei_counterparties.small', 11, true);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_counterparties', 'gleif.lei_counterparties.large', 12, true);
    -- The ORE samples' counterparty names, as aliases of GLEIF counterparties.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'lei_counterparties', 'ore.counterparty_aliases', 20, true);

    -- --- Party Essentials Bundle Members ---

    -- The datasets every party gets: its instrument conventions
    -- (refdata.conventions), then its CRM topology (refdata.crm_topology_bundles,
    -- the crm_topology bundle's only member). Both are party-scoped: the CRM
    -- publish requires params.party_id.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'party_essentials', 'refdata.conventions', 5);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'party_essentials', 'refdata.crm_topology_bundles', 20);

    -- The generic report set, for a party with no report design of its own: its
    -- report definitions (ore.report_definitions). The report publish resolves the
    -- party from params.party_id (or the tenant root). It runs with the party
    -- stage, once the party is there, and after party_essentials, because it
    -- reads the conventions.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'party_reporting', 'ore.report_definitions', 10);

    -- The ORE samples, in publish order. Party-scoped like party_essentials.
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore_samples', 'ore.sample_netting_agreements', 10);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore_samples', 'ore.sample_netting_sets', 20);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore_samples', 'ore.sample_csas', 30);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore_samples', 'ore.netting_set_aliases', 40);
    PERFORM ores_dq_dataset_bundle_members_upsert_fn(ores_utility_system_tenant_id_fn(), 'ore_samples', 'ore.sample_portfolios', 50);
END $$;

