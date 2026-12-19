/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
 * Seed Profile Population Script
 *
 * Seeds the two starting points provisioning offers: Operational (the row
 * whose code is =empty_operational=) and the ACME demo. A seed profile is
 * registered data, so the first two live here and a new one is a row. The
 * cards' copy is the accepted prototype's.
 *
 * The step kinds come from the catalogue in code: publish_bundle,
 * import_lei_hierarchy, provision_party, load_staff, set_staff_passwords,
 * attach_photos, subscribe_market_data, generate_trades and schedule_reports.
 * ACME orders every one of them but the two kinds the runs append, because it
 * produces every kind of datum a demonstration needs. Operational orders the
 * three that create real data and no test data at all.
 *
 * The schedule_reports row names the parties and nothing else: which reports a
 * party runs is the catalogue it published, and what each report's schedule is
 * is the catalogue's own statement, so the row that scheduled them would be a
 * copy of the catalogue that goes stale.
 *
 * A step's arguments are the profile's, so a profile that wants one party on a
 * different feed states it in the step's row and not in code: ACME's market data
 * step names a provider and a source for each legal entity, because each
 * synthetic feeds collection quotes the markets its own feeds serve.
 *
 * Operational is offered first: it is the production starting point, and the
 * demonstration is the deliberate second choice.
 *
 * The insert trigger forces the system tenant on every row, so this script
 * states no tenant and the rows are readable by whoever provisions. The
 * script is idempotent: a profile that exists is left alone, and its steps
 * and parameters with it.
 */

\echo '--- Seed Profiles ---'

-- Operational: for real use, so the tenant it makes is a production one. It
-- publishes the tenant's own bundles and the counterparties it trades
-- against, imports the parties under a GLEIF root LEI the
-- administrator names, and creates no test data. It prefills no tenant detail,
-- because the administrator supplies the tenant and its own identity.
--
-- Neither card asks its administrator to change the password the person who
-- provisioned the tenant gave it: the choice is the profile's to make, and a
-- deployment that wants the change states it here.
--
-- ACME demo: for demos and testing, so its tenant is an evaluation one. Its
-- tenant type is the only tenant detail the form does not ask for, and the
-- starting point the person chose states it.
--
-- The card copy is the prototype's: the accepted starting-point design states
-- the tagline, the audience line and the three bullets, and a new profile
-- states its own in its row.
insert into ores_iam_seed_profiles_tbl (
    id, code, name, summary, audience, bullets_json,
    tenant_type, tenant_name, tenant_code, tenant_hostname, admin_username, admin_email,
    inherits_admin_password, force_password_change, display_order,
    version, modified_by, performed_by, change_reason_code, change_commentary
) values (
    gen_random_uuid(),
    'empty_operational',
    'Operational',
    'Production-ready setup',
    'For real use',
    '["Standard reference data and counterparties", "Your legal entities, from their LEI", "No test data"]'::jsonb,
    'production', '', '', null, '', '',
    false, false, 10,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
), (
    gen_random_uuid(),
    'acme_demo',
    'ACME demo',
    'Pre-configured sandbox',
    'For demos and testing',
    '["4 legal entities, books and desks", "45 staff to sign in as", "Live synthetic market data"]'::jsonb,
    'evaluation', 'Acme Corporation', 'acme_corporation', 'acme_corporation',
    'tenant_admin', 'admin@acme_corporation',
    true, false, 20,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
), (
    gen_random_uuid(),
    'acme_minimal',
    'ACME minimal',
    'Acme''s group entity and books, nothing else',
    'For development',
    '["The group entity, its books and the ORE sample counterparties", "No staff, market data, reports or trades", "Provisions in a fraction of the demo''s time"]'::jsonb,
    'evaluation', 'Acme Corporation', 'acme_corporation', 'acme_corporation',
    'tenant_admin', 'admin@acme_corporation',
    true, false, 22,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
), (
    gen_random_uuid(),
    'gleif_entity',
    'GLEIF entity',
    'A tenant built around a public registry hierarchy',
    'For demos and testing',
    '["A parent entity the deployment holds, from GLEIF", "Its hierarchy becomes the tenant''s parties", "The tenant is not that entity"]'::jsonb,
    'evaluation', '', '', null, 'tenant_admin', '',
    false, false, 15,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
)
on conflict (code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Northwind Traders: the second demonstration tenant, and the one whose party
-- is a fictional company rather than a public registry hierarchy. It prefills
-- its own identity because there is nothing for a person to choose: a fictional
-- company has no entry in the register, so its legal entity ships with the
-- dataset, on a checksum-valid synthetic LEI. It takes no parameter.
insert into ores_iam_seed_profiles_tbl (
    id, code, name, summary, audience, bullets_json,
    tenant_type, tenant_name, tenant_code, tenant_hostname, admin_username, admin_email,
    inherits_admin_password, force_password_change, display_order,
    version, modified_by, performed_by, change_reason_code, change_commentary
) values (
    gen_random_uuid(),
    'northwind',
    'Northwind Traders',
    'A fictional UK trading company',
    'For demos and testing',
    '["One legal entity and nine staff, from the Northwind Traders sample", "Six portfolios and thirteen books, one per asset class", "Its own pricing engine, curve and report documents"]'::jsonb,
    'evaluation', 'Northwind Traders', 'northwind', 'northwind',
    'tenant_admin', 'admin@northwind',
    false, false, 25,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
)
on conflict (code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;


-- Smokehouse: the smallest tenant that still exercises the publishing
-- lifecycle. One legal entity, one feed, and the four market-data steps, so a
-- check can prove that curves, forwards and surfaces publish, supersede and
-- announce without paying for a demonstration tenant. It is not a cut-down
-- ACME: it orders no staff, no photographs and no report documents. It books one
-- trade per book, each against the derived data that trade reads, because a
-- publish that nothing prices proves half the lifecycle.
insert into ores_iam_seed_profiles_tbl (
    id, code, name, summary, audience, bullets_json,
    tenant_type, tenant_name, tenant_code, tenant_hostname, admin_username, admin_email,
    inherits_admin_password, force_password_change, display_order,
    version, modified_by, performed_by, change_reason_code, change_commentary
) values (
    gen_random_uuid(),
    'smokehouse',
    'Smokehouse',
    'One legal entity, one feed, the publishing lifecycle end to end',
    'For gate checks and smoke tests',
    '["One legal entity and one synthetic feed", "Publishes its curves, forwards and surfaces", "Provisions in minutes rather than a quarter of an hour"]'::jsonb,
    'evaluation', 'Smokehouse', 'smokehouse', 'smokehouse',
    'tenant_admin', 'admin@smokehouse',
    false, false, 27,
    0, current_user, current_user, 'system.initial_load',
    'Initial population of seed profiles'
)
on conflict (code)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- The ordered step kinds. The arguments are the step kind's own: the kind
-- fixes their shape in code and the profile supplies the values. The bundles
-- differ between the two profiles, which is what makes them data.
--
-- A bundle publishes some of its members only when a starting point asks for
-- them, which is what "opted_in_datasets" names. The counterparty set is one of
-- those, and its size is the value of the profile's own "counterparty_size"
-- parameter: the row names the parameter in braces rather than one of its
-- values, so a person who chooses the large set gets the large set.
insert into ores_iam_seed_profile_steps_tbl (
    id, tenant_id, seed_profile_id, step_kind, arguments_json, display_order,
    version, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), p.id,
       v.step_kind, v.arguments_json, v.display_order,
       0, current_user, current_user, 'system.initial_load',
       'Initial population of seed profile steps'
from ores_iam_seed_profiles_tbl p
cross join (values
    ('empty_operational', 'system_provision', 5, '{}'::jsonb),
    ('empty_operational', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties"], "opted_in_datasets": ["gleif.lei_counterparties.{counterparty_size}"]}'::jsonb),
    ('empty_operational', 'build_calendars', 15, '{}'::jsonb),
    ('empty_operational', 'import_lei_hierarchy', 20, '{"bundles": ["lei_hierarchy"]}'::jsonb),
    ('empty_operational', 'provision_party', 30, '{"bundles": ["party_essentials", "party_reporting"]}'::jsonb),
    -- The party is the tenant's own, so the market data steps name no party: an
    -- empty list means every party the tenant holds, which is the one the step
    -- above minted from the tenant's code. The approval pair is around them
    -- because a publish waits for a decider, and the run is its own decider.
    ('empty_operational', 'start_auto_approval', 8, '{}'::jsonb),
    ('empty_operational', 'subscribe_market_data', 45, '{"provider": "orestudio", "source": "derived-fx-vol"}'::jsonb),
    -- The pair is one the synthetic feeds publish for a fresh tenant: the latent
    -- surface feeds quote NZDUSD, AUDUSD and USDZAR, and a step naming a pair no
    -- feed carries waits out its patience and gives up.
    ('empty_operational', 'give_party_surface_blueprints', 48, '{"parties": [
        "System Party"
    ], "pairs": ["NZDUSD"]}'::jsonb),
    ('empty_operational', 'publish_party_surfaces', 52, '{"parties": [
        "System Party"
    ]}'::jsonb),
    ('empty_operational', 'end_auto_approval', 70, '{}'::jsonb),
    ('gleif_entity', 'system_provision', 5, '{}'::jsonb),
    ('gleif_entity', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties"], "opted_in_datasets": ["gleif.lei_counterparties.{counterparty_size}"]}'::jsonb),
    ('gleif_entity', 'build_calendars', 15, '{}'::jsonb),
    ('gleif_entity', 'import_lei_hierarchy', 20, '{"bundles": ["lei_hierarchy"]}'::jsonb),
    ('gleif_entity', 'provision_party', 30, '{"bundles": ["party_essentials", "party_reporting"]}'::jsonb),
    -- The floor: the smallest tenant this build can make. Then the legal entity,
    -- its books and the one feed, and the four market-data steps in the order
    -- the lifecycle states them: subscribe, copy the blueprints, bootstrap the
    -- curves, build the forward sets, calibrate the surfaces. The trades come
    -- last because each one reads the data published above it.
    ('smokehouse', 'system_provision', 5, '{}'::jsonb),
    ('smokehouse', 'start_auto_approval', 8, '{}'::jsonb),
    ('smokehouse', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties"], "opted_in_datasets": ["gleif.lei_counterparties.tiny"]}'::jsonb),
    ('smokehouse', 'build_calendars', 15, '{}'::jsonb),
    -- The legal entity is the smokehouse dataset's own, on a synthetic LEI, so
    -- the party the books hang from is a company rather than the tenant's
    -- administrative System Party.
    ('smokehouse', 'import_lei_hierarchy', 20, '{"bundles": ["smokehouse_lei_import"], "root_lei": "9695SMOKEHOUSE000081"}'::jsonb),
    ('smokehouse', 'provision_party', 30, '{"bundles": ["party_essentials"]}'::jsonb),
    -- The step publishes a party's own bundles. No staff are involved: the
    -- smokehouse dataset carries no accounts, and the tenant administrator is
    -- the only person the run needs.
    ('smokehouse', 'load_staff', 40, '{"parties": [
        {"name": "Smokehouse Trading Ltd", "bundles": ["smokehouse"], "default": true}
    ]}'::jsonb),
    -- A curve blueprint names the provider whose quotes its pillars read, so the
    -- party takes that provider and no other for its curves. The derived source
    -- carries the volatility quotes a surface calibrates from.
    -- The swap's overnight coupon reads the fixing of its index for the day before
    -- the valuation date. Every fixing now sits under the administrator that sets
    -- it, and no source states the overnight indices whose administrator also has
    -- a public adapter: the Bank of England's is not installed. So the party takes
    -- no fixing source, and the run says so when the swap does not price.
    ('smokehouse', 'subscribe_market_data', 50, '{"provider": "bloomberg", "source": "bloomberg-a", "parties": [
        {"party": "Smokehouse Trading Ltd", "provider": "bloomberg", "source": "bloomberg-a"},
        {"party": "Smokehouse Trading Ltd", "provider": "ice", "source": "ice-a"},
        {"party": "Smokehouse Trading Ltd", "provider": "lseg", "source": "lseg-a"},
        {"party": "Smokehouse Trading Ltd", "provider": "orestudio", "source": "derived-fx-vol"},
        {"party": "Smokehouse Trading Ltd", "provider": "orestudio", "source": "derived-ir-vol"}
    ]}'::jsonb),
    -- The two curves and the one pair this tenant quotes, stated rather than
    -- inherited. Copying the whole catalogue costs every curve the installation
    -- holds, and a surface per pair the tenant never trades, each one waiting out
    -- its patience for quotes that never arrive. The pairs a trade may use follow
    -- from the curves: the population books only a pair whose two currencies it
    -- can price, so these two curves leave EUR/GBP and nothing else.
    ('smokehouse', 'give_party_surface_blueprints', 55, '{"parties": [
        "Smokehouse Trading Ltd"
    ], "pairs": ["EURGBP"]}'::jsonb),
    ('smokehouse', 'publish_party_curves', 60, '{"parties": [
        "Smokehouse Trading Ltd"
    ], "curves": ["EUR-ESTR", "GBP-SONIA", "GBP-LIBOR-3M"]}'::jsonb),
    ('smokehouse', 'publish_party_forwards', 65, '{"parties": [
        "Smokehouse Trading Ltd"
    ]}'::jsonb),
    ('smokehouse', 'publish_party_surfaces', 70, '{"parties": [
        "Smokehouse Trading Ltd"
    ]}'::jsonb),
    -- One trade per book, and each config states the one product its book is
    -- approved for, so the planner books exactly what the smokehouse watches.
    ('smokehouse', 'generate_trades', 80, '{"configs": [
        {"party": "Smokehouse Trading Ltd", "name": "Smokehouse FX forwards",
         "description": "The one forward the smokehouse books, against the forward set the party publishes.",
         "asset_class_code": "fx", "book": "GBP FX Book",
         "min_tenor_code": "3M", "max_tenor_code": "1Y",
         "min_notional": "1000000", "max_notional": "10000000", "seed": 31,
         "trades_per_book": 1, "structures_per_book": 0,
         "trade_type_codes": ["FxForward"]},
        {"party": "Smokehouse Trading Ltd", "name": "Smokehouse FX options",
         "description": "The one option the smokehouse books, against the surface the party calibrates.",
         "asset_class_code": "fx", "book": "GBP FX Options Book",
         "min_tenor_code": "3M", "max_tenor_code": "1Y",
         "min_notional": "1000000", "max_notional": "10000000", "seed": 32,
         "trades_per_book": 1, "structures_per_book": 0,
         "trade_type_codes": ["FxOption"]},
        {"party": "Smokehouse Trading Ltd", "name": "Smokehouse interest rate swaps",
         "description": "The one swap the smokehouse books, against the curve the party bootstraps.",
         "asset_class_code": "interest_rates", "book": "GBP Rates Book",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "1000000", "max_notional": "10000000", "seed": 33,
         "trades_per_book": 1, "structures_per_book": 0,
         "trade_type_codes": ["Swap"]}
    ]}'::jsonb),
    ('smokehouse', 'end_auto_approval', 9000, '{}'::jsonb),
    ('acme_demo', 'system_provision', 5, '{}'::jsonb),
    ('acme_demo', 'start_auto_approval', 8, '{}'::jsonb),
    ('acme_demo', 'end_auto_approval', 9000, '{}'::jsonb),
    ('acme_demo', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties", "marketdata.reference_vintage_2026_05_05"], "opted_in_datasets": ["gleif.lei_counterparties.{counterparty_size}", "ore.counterparty_aliases"]}'::jsonb),
    ('acme_demo', 'build_calendars', 15, '{}'::jsonb),
    ('acme_demo', 'import_lei_hierarchy', 20, '{"bundles": ["acme_lei_import"], "root_lei": "9695ACMEGROUP0000030"}'::jsonb),
    ('acme_demo', 'provision_party', 30, '{"bundles": ["party_essentials"]}'::jsonb),
    ('acme_demo', 'load_staff', 40, '{"parties": [
        {"name": "Acme Corporation Plc", "bundles": ["acme_group", "ore_samples"], "default": true},
        {"name": "ACME Corporation UK plc", "bundles": ["acme_uk", "ore_samples"]},
        {"name": "ACME Corporation US Inc", "bundles": ["acme_us", "ore_samples"]},
        {"name": "ACME Corporation HK Ltd", "bundles": ["acme_hk", "ore_samples"]}
    ]}'::jsonb),
    -- DEVELOPMENT DATA, NOT A PRODUCTION CREDENTIAL. The accounts the step
    -- above loads are published without a password; this row is the one place
    -- the Acme demonstration password is stated, and the step sets it through
    -- the server's own password API, which hashes it and gives each account
    -- its own salt. To change or remove it, edit this row alone.
    ('acme_demo', 'set_staff_passwords', 45, '{"password": "Secure-Password-123"}'::jsonb),
    ('acme_demo', 'attach_photos', 50, '{"party_logo": "acme_party_logo", "parties": [
        {"name": "Acme Corporation Plc", "dataset": "acme.acme_group.accounts"},
        {"name": "ACME Corporation UK plc", "dataset": "acme.acme_uk.accounts"},
        {"name": "ACME Corporation US Inc", "dataset": "acme.acme_us.accounts"},
        {"name": "ACME Corporation HK Ltd", "dataset": "acme.acme_hk.accounts"}
    ]}'::jsonb),
    -- Each synthetic feeds collection quotes the markets its own feeds serve: the group, London
    -- and Hong Kong read Bloomberg, and New York reads LSEG. Only Bloomberg quotes the IR ladders
    -- and USD spots of all 20 funding currencies, so New York takes it as well, for its own
    -- funding curves and forwards. No entity reads the uniform demo collection: it quotes the
    -- overnight swaps and USD spots Bloomberg quotes, from another law, and an export that took
    -- both would write two values for one key. ICE and Tradeweb quote
    -- the IBOR ladders Bloomberg leaves out, and a curve reads the quotes of its own party, so
    -- every entity takes both: without them its IBOR curves wait for series nobody delivered. The
    -- step's own provider is the one a party the row does not name takes, so a fifth entity lands
    -- on Bloomberg without this row changing -- and on no IBOR quotes. Every entity books trades
    -- that fix, and it reads a fixing only through a subscription to its publisher, so each one
    -- subscribes to every fixing publisher. The fixings are the system party's, acquired once, so
    -- the entities take no route to a publisher.
    ('acme_demo', 'subscribe_market_data', 60, '{"provider": "bloomberg", "source": "bloomberg-a", "parties": [
        {"party": "Acme Corporation Plc", "provider": "bloomberg", "source": "bloomberg-a"},
        {"party": "ACME Corporation UK plc", "provider": "bloomberg", "source": "bloomberg-a"},
        {"party": "ACME Corporation US Inc", "provider": "lseg", "source": "lseg-a"},
        {"party": "ACME Corporation US Inc", "provider": "bloomberg", "source": "bloomberg-a"},
        {"party": "ACME Corporation HK Ltd", "provider": "bloomberg", "source": "bloomberg-a"},
        {"party": "Acme Corporation Plc", "provider": "orestudio", "source": "derived-fx-vol"},
        {"party": "ACME Corporation UK plc", "provider": "orestudio", "source": "derived-fx-vol"},
        {"party": "ACME Corporation US Inc", "provider": "orestudio", "source": "derived-fx-vol"},
        {"party": "ACME Corporation HK Ltd", "provider": "orestudio", "source": "derived-fx-vol"},
        {"party": "Acme Corporation Plc", "provider": "orestudio", "source": "derived-ir-vol"},
        {"party": "ACME Corporation UK plc", "provider": "orestudio", "source": "derived-ir-vol"},
        {"party": "ACME Corporation US Inc", "provider": "orestudio", "source": "derived-ir-vol"},
        {"party": "ACME Corporation HK Ltd", "provider": "orestudio", "source": "derived-ir-vol"},
        {"party": "Acme Corporation Plc", "provider": "ice", "source": "ice-a"},
        {"party": "Acme Corporation Plc", "provider": "tradeweb", "source": "tradeweb-a"},
        {"party": "ACME Corporation UK plc", "provider": "ice", "source": "ice-a"},
        {"party": "ACME Corporation UK plc", "provider": "tradeweb", "source": "tradeweb-a"},
        {"party": "ACME Corporation US Inc", "provider": "ice", "source": "ice-a"},
        {"party": "ACME Corporation US Inc", "provider": "tradeweb", "source": "tradeweb-a"},
        {"party": "ACME Corporation HK Ltd", "provider": "ice", "source": "ice-a"},
        {"party": "ACME Corporation HK Ltd", "provider": "tradeweb", "source": "tradeweb-a"}
    ], "fixing_subscribers": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    -- A curve is derived data, so each legal entity bootstraps its own funding curves from the
    -- quotes its subscriptions deliver, and publishes them under the run's auto-approval. The
    -- curves are the system's blueprints, copied into each party.
    -- A surface is derived data too: each legal entity gets its own copy of the system's surface
    -- blueprints. An FX surface reads the volatility quotes its subscription to the derived source
    -- delivers; a swaption surface reads the first vendor the entity subscribes to, Bloomberg,
    -- ICE or Tradeweb, and the derived source only when it subscribes to none.
    ('acme_demo', 'give_party_surface_blueprints', 66, '{"parties": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    ('acme_demo', 'publish_party_curves', 65, '{"parties": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    -- A forward set is derived data as well: each legal entity publishes one for every pair
    -- convention it can build from its spot and its own published funding curves.
    ('acme_demo', 'publish_party_forwards', 67, '{"parties": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    -- Each legal entity calibrates its own surfaces from its volatility quotes and the forward
    -- sets it has just published, and publishes the ones that pass their checks.
    ('acme_demo', 'publish_party_surfaces', 68, '{"parties": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    -- the generator. The counterparties are the entity's own
    -- tradeable links, which is why the step resolves them rather than the
    -- row naming them. No anchor is stated: the population is meant to sit
    -- relative to the present, so it is anchored on the day the run makes it.
    -- The populations. Each class is sized to its weight of the population
    -- Trade Population Weights states -- interest rates 42%, FX 25%, equity 12%,
    -- credit 6%, commodity 5%, bonds 4%, inflation and scripted 3% each -- and
    -- every config still states at least one trade per code its planner cycles,
    -- because a planner draws its codes by the slot's position and a config
    -- shorter than the list never reaches the codes past that point.
    --
    -- The two rules fix the total. Eleven hundred trades is the smallest total
    -- where every class can hold both: bond cycles eleven codes, one more since
    -- the option on a bond future joined the catalogue, and four entities each
    -- book a bond config, so bonds need forty-four trades, which is four per
    -- cent of eleven hundred exactly.
    --
    -- Counts per config, and what each class comes to at a total of eleven
    -- hundred. The planner draws these from the shares, so they are what the
    -- weights come to, not what a config states. A class's share is divided
    -- equally among its configs, the remainder going to the first ones, so
    -- each of the six rates configs takes 77 of 462 whatever its stated count;
    -- a config's stated count applies only when the size is left empty:
    --   bonds           11 x 4 entities               44    4%
    --   interest rates  77 x 6 configs               462   42%
    --   FX              35 x 3 + 34 x 5 configs      275   25%
    --   equity          132                            132   12%
    --   credit          66                              66   6%
    --   commodity       55                              55    5%
    --   inflation       33                              33    3%
    --   scripted        33                              33    3%
    --                                               1100  100%
    --
    -- The configs themselves state one trade per code, so a run that states a
    -- size and no mix, or none at all, also books every code rather than a
    -- prefix of it.
    --
    -- The book count and the population size are the config's, so a tenant that
    -- wants a thinner book changes a row and not the generator, and gives up the
    -- codes past its slot count by doing so.
    --
    -- A config that states trade_type_codes books only those types. The holding
    -- company prices linear products only (the Acme dataset's ENTITY_PRODUCTS),
    -- so its bond config books plain bonds and its FX config books forwards; it
    -- keeps its counts, and the population keeps its total.
    -- The catalogue ticks nothing on its own: a run needs a scheduler job and a
    -- run grant, and only the reporting schedule operation creates the pair. So
    -- the run that builds the tenant also schedules what its parties publish,
    -- as the run's administrator. The row names the four parties and nothing
    -- else: the definitions come from the bundles the staff step published, and
    -- a report the catalogue states as on demand is left for a person to ask
    -- for. Re-provisioning schedules nothing twice.
    ('acme_demo', 'schedule_reports', 70, '{"parties": [
        "Acme Corporation Plc",
        "ACME Corporation UK plc",
        "ACME Corporation US Inc",
        "ACME Corporation HK Ltd"
    ]}'::jsonb),
    -- The UK entity's display configs book one trade of every type their class
    -- holds into the Instrument Display book, so a person can open each type's
    -- terms. The book's purpose is Test: no run values it, so its trades are
    -- drawn whatever market data the party expects, and it sits outside the
    -- Global Portfolio every report reads. Each config states its class's whole
    -- cycle, one trade per type, and keeps that count whatever population the
    -- run states, so they are the step's kept configs. They group no trades
    -- into structures of their own; a container
    -- type still writes the structure its legs need. A class that gains a type
    -- refuses the run until its count holds the new type.
    ('acme_demo', 'generate_trades', 80, '{"configs": [
        {"party": "Acme Corporation Plc", "name": "ACME ACMCOR bonds",
         "description": "The bonds the group books, in its intercompany book.",
         "asset_class_code": "bond", "book": "Group Intercompany Loans",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 42, "trades_per_book": 11, "structures_per_book": 2,
         "trade_type_codes": ["Bond"]},
                {"party": "Acme Corporation Plc", "name": "ACME ACMCOR FX",
         "description": "The foreign exchange trades the group books, in its hedge book.",
         "asset_class_code": "fx", "book": "Group FX Hedges",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 44, "trades_per_book": 63, "structures_per_book": 2,
         "trade_type_codes": ["FxForward"]},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK bonds",
         "description": "The bonds the UK entity books, in its own bonds book.",
         "asset_class_code": "bond", "book": "Liquidity Buffer Bonds",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 45, "trades_per_book": 11, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK rates",
         "description": "The interest rate trades the UK entity books, in its sterling swaps book.",
         "asset_class_code": "interest_rates", "book": "GBP Vanilla Swaps",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 46, "trades_per_book": 140, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK sterling rates options",
         "description": "The caps, swaptions and other interest rate options the UK entity books, in its sterling rates options book.",
         "asset_class_code": "interest_rates", "book": "GBP Rates Options",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 82, "trades_per_book": 44, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK dollar rates options",
         "description": "The caps, swaptions and other interest rate options the UK entity books, in its dollar rates options book.",
         "asset_class_code": "interest_rates", "book": "USD Rates Options",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 83, "trades_per_book": 44, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK euro exotic rates",
         "description": "The callable, flexi, knock-out and balance guaranteed swaps the UK entity books, in its euro exotic rates book.",
         "asset_class_code": "interest_rates", "book": "EUR Exotic Rates",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 84, "trades_per_book": 33, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK inflation",
         "description": "The inflation swaps the UK entity books, in its sterling inflation book.",
         "asset_class_code": "inflation", "book": "GBP Inflation Swaps",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 62, "trades_per_book": 30, "structures_per_book": 1},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK scripted",
         "description": "The scripted trades the UK entity books, in its cross asset solutions book.",
         "asset_class_code": "scripted", "book": "Cross Asset Solutions",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 63, "trades_per_book": 30, "structures_per_book": 1},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK equity",
         "description": "The equity trades the UK entity books, in its equity derivatives book.",
         "asset_class_code": "equity", "book": "GBP Equity Derivatives",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 53, "trades_per_book": 120, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK commodity",
         "description": "The commodity trades the UK entity books, in its energy derivatives book.",
         "asset_class_code": "commodity", "book": "USD Commodity Derivatives",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 59, "trades_per_book": 50, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK credit",
         "description": "The credit trades the UK entity books, in its investment grade CDS book.",
         "asset_class_code": "credit", "book": "IG CDS EMEA",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 61, "trades_per_book": 60, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK FX",
         "description": "The foreign exchange trades the UK entity books, in its cable forward book.",
         "asset_class_code": "fx", "book": "Cable Spot Forward",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 47, "trades_per_book": 63, "structures_per_book": 2},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK FX options",
         "description": "The FX options the UK entity books, in its G10 majors options book, on the pairs it builds a volatility surface for.",
         "asset_class_code": "fx", "book": "G10 Majors Options",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 78, "trades_per_book": 23, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK cable options",
         "description": "The FX options the UK entity books, in its cable options book, on the pairs it builds a volatility surface for.",
         "asset_class_code": "fx", "book": "Cable Options",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 79, "trades_per_book": 23, "structures_per_book": 0},
        {"party": "ACME Corporation US Inc", "name": "ACME ACCOUS bonds",
         "description": "The bonds the US entity books, in its own bonds book.",
         "asset_class_code": "bond", "book": "Liquidity Buffer Bonds",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 48, "trades_per_book": 11, "structures_per_book": 2},
        {"party": "ACME Corporation US Inc", "name": "ACME ACCOUS rates",
         "description": "The interest rate trades the US entity books, in its dollar swaps book.",
         "asset_class_code": "interest_rates", "book": "USD Vanilla Swaps",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 49, "trades_per_book": 140, "structures_per_book": 2},
        {"party": "ACME Corporation US Inc", "name": "ACME ACCOUS FX",
         "description": "The foreign exchange trades the US entity books, in its Americas forward book.",
         "asset_class_code": "fx", "book": "G10 Americas Spot Forward",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 50, "trades_per_book": 62, "structures_per_book": 2},
        {"party": "ACME Corporation US Inc", "name": "ACME ACCOUS FX options",
         "description": "The FX options the US entity books, in its Americas options book, on the pairs it builds a volatility surface for.",
         "asset_class_code": "fx", "book": "G10 Americas Options",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 80, "trades_per_book": 23, "structures_per_book": 0},
        {"party": "ACME Corporation HK Ltd", "name": "ACME ACCOHK bonds",
         "description": "The bonds the Hong Kong entity books, in its own bonds book.",
         "asset_class_code": "bond", "book": "Liquidity Buffer Bonds",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 51, "trades_per_book": 11, "structures_per_book": 2},
        {"party": "ACME Corporation HK Ltd", "name": "ACME ACCOHK rates",
         "description": "The interest rate trades the Hong Kong entity books, in its Hong Kong dollar swaps book.",
         "asset_class_code": "interest_rates", "book": "HKD Vanilla Swaps",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 52, "trades_per_book": 140, "structures_per_book": 2},
        {"party": "ACME Corporation HK Ltd", "name": "ACME ACCOHK FX",
         "description": "The foreign exchange trades the Hong Kong entity books, in its Asia forward book.",
         "asset_class_code": "fx", "book": "Asia EM Spot Forward",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 53, "trades_per_book": 62, "structures_per_book": 2},
        {"party": "ACME Corporation HK Ltd", "name": "ACME ACCOHK FX options",
         "description": "The FX options the Hong Kong entity books, in its APAC options book, on the pairs it builds a volatility surface for.",
         "asset_class_code": "fx", "book": "G10 APAC Options",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 81, "trades_per_book": 23, "structures_per_book": 0}
    ], "kept_configs": [
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display bonds",
         "description": "One trade of every bonds type, in the instrument display book, which no run values.",
         "asset_class_code": "bond", "book": "Instrument Display",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 70, "trades_per_book": 11, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display rates",
         "description": "One trade of every rates type, in the instrument display book, which no run values.",
         "asset_class_code": "interest_rates", "book": "Instrument Display",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 71, "trades_per_book": 11, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display inflation",
         "description": "One trade of every inflation type, in the instrument display book, which no run values.",
         "asset_class_code": "inflation", "book": "Instrument Display",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 72, "trades_per_book": 1, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display scripted",
         "description": "One trade of every scripted type, in the instrument display book, which no run values.",
         "asset_class_code": "scripted", "book": "Instrument Display",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 73, "trades_per_book": 5, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display equity",
         "description": "One trade of every equity type, in the instrument display book, which no run values.",
         "asset_class_code": "equity", "book": "Instrument Display",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 74, "trades_per_book": 33, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display commodity",
         "description": "One trade of every commodity type, in the instrument display book, which no run values.",
         "asset_class_code": "commodity", "book": "Instrument Display",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 75, "trades_per_book": 24, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display credit",
         "description": "One trade of every credit type, in the instrument display book, which no run values.",
         "asset_class_code": "credit", "book": "Instrument Display",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 76, "trades_per_book": 8, "structures_per_book": 0},
        {"party": "ACME Corporation UK plc", "name": "ACME ACCOUK display FX",
         "description": "One trade of every FX type, in the instrument display book, which no run values.",
         "asset_class_code": "fx", "book": "Instrument Display",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 77, "trades_per_book": 26, "structures_per_book": 0}
    ]}'::jsonb),
    -- Northwind Traders: the second demonstration tenant. Lighter than ACME --
    -- one legal entity, one party, nine staff and thirteen books -- and its party
    -- carries its own report documents, so its reports run. Every value the run
    -- needs is stated here: the root LEI of its synthetic entity, the bundle its
    -- party publishes, and the demonstration password. Its one parameter is the
    -- size of the population, and the mix it states is the same one ACME's does;
    -- a fictional company has no register to choose from, so the root entity is
    -- not a parameter.
    -- ACME minimal: the demo's tenant with only what an import into one of
    -- the group's books needs. The group party's bundle carries its books, and
    -- the ORE samples bundle the counterparties the ORE examples name.
    ('acme_minimal', 'system_provision', 5, '{}'::jsonb),
    ('acme_minimal', 'start_auto_approval', 8, '{}'::jsonb),
    ('acme_minimal', 'end_auto_approval', 9000, '{}'::jsonb),
    ('acme_minimal', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties"], "opted_in_datasets": ["gleif.lei_counterparties.tiny", "ore.counterparty_aliases"]}'::jsonb),
    ('acme_minimal', 'build_calendars', 15, '{}'::jsonb),
    ('acme_minimal', 'import_lei_hierarchy', 20, '{"bundles": ["acme_lei_import"], "root_lei": "9695ACMEGROUP0000030"}'::jsonb),
    ('acme_minimal', 'provision_party', 30, '{"bundles": ["party_essentials"]}'::jsonb),
    ('acme_minimal', 'load_staff', 40, '{"parties": [
        {"name": "Acme Corporation Plc", "bundles": ["acme_group", "ore_samples"], "default": true}
    ]}'::jsonb),
    ('northwind', 'system_provision', 5, '{}'::jsonb),
    ('northwind', 'publish_bundle', 10, '{"bundles": ["tenant_defaults", "lei_counterparties"], "opted_in_datasets": ["gleif.lei_counterparties.tiny"]}'::jsonb),
    ('northwind', 'build_calendars', 15, '{}'::jsonb),
    ('northwind', 'import_lei_hierarchy', 20, '{"bundles": ["northwind_lei_import"], "root_lei": "9695NORTHWIND0000065"}'::jsonb),
    ('northwind', 'provision_party', 30, '{"bundles": ["party_essentials"]}'::jsonb),
    ('northwind', 'load_staff', 40, '{"parties": [
        {"name": "Northwind Traders Ltd", "bundles": ["northwind_uk"], "default": true}
    ]}'::jsonb),
    -- DEVELOPMENT DATA, NOT A PRODUCTION CREDENTIAL. The demonstration password
    -- the nine staff accounts are given, set through the server's own password
    -- API. Change it here and nowhere else.
    ('northwind', 'set_staff_passwords', 50, '{"password": "Secure-Password-123"}'::jsonb),
    -- The nine faces come from the Acme demonstration dataset, already seeded
    -- in the system tenant, so the party's accounts are given pictures the same
    -- way Acme's are.
    ('northwind', 'attach_photos', 55, '{"parties": [
        {"name": "Northwind Traders Ltd", "dataset": "northwind.accounts"}
    ]}'::jsonb),
    -- One config per book, and one book per asset class the population writes,
    -- so a report run finds trades and the second tenant has work of its own to
    -- put on the grid. The counts are a demonstration's, not a size: the profile
    -- states a population size and a share per class, and the step turns those
    -- into the count each config books.
    ('northwind', 'generate_trades', 60, '{"configs": [
        {"party": "Northwind Traders Ltd", "name": "Northwind GBP bond population",
         "description": "The bonds Northwind Traders books in its London GBP book, generated from its own books, counterparties and staff.",
         "asset_class_code": "bond", "book": "GBP Bonds Book",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 42, "trades_per_book": 11},
        {"party": "Northwind Traders Ltd", "name": "Northwind USD bond population",
         "description": "The bonds Northwind Traders books in its London USD book, generated from its own books, counterparties and staff.",
         "asset_class_code": "bond", "book": "USD Bonds Book",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 42, "trades_per_book": 11},
        {"party": "Northwind Traders Ltd", "name": "Northwind EUR bond population",
         "description": "The bonds Northwind Traders books in its London EUR book, generated from its own books, counterparties and staff.",
         "asset_class_code": "bond", "book": "EUR Bonds Book",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "100000", "max_notional": "10000000", "seed": 43, "trades_per_book": 11},
        {"party": "Northwind Traders Ltd", "name": "Northwind USD rates population",
         "description": "The interest rate trades Northwind Traders books in its Seattle USD rates book.",
         "asset_class_code": "interest_rates", "book": "USD Rates Book",
         "min_tenor_code": "1Y", "max_tenor_code": "30Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 44, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind GBP treasury rates population",
         "description": "The interest rate trades Northwind Traders books in its London GBP treasury book.",
         "asset_class_code": "interest_rates", "book": "GBP Treasury Book",
         "min_tenor_code": "1Y", "max_tenor_code": "30Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 45, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind USD treasury rates population",
         "description": "The interest rate trades Northwind Traders books in its USD treasury book.",
         "asset_class_code": "interest_rates", "book": "USD Treasury Book",
         "min_tenor_code": "1Y", "max_tenor_code": "30Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 46, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind GBP FX population",
         "description": "The foreign exchange trades Northwind Traders books in its London GBP FX book.",
         "asset_class_code": "fx", "book": "GBP FX Book",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 47, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind USD FX population",
         "description": "The foreign exchange trades Northwind Traders books in its Seattle USD FX book.",
         "asset_class_code": "fx", "book": "USD FX Book",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "1000000", "max_notional": "50000000", "seed": 48, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind equity population",
         "description": "The equity trades Northwind Traders books in its London equity book.",
         "asset_class_code": "equity", "book": "GBP Equity Book",
         "min_tenor_code": "1M", "max_tenor_code": "5Y",
         "min_notional": "50000", "max_notional": "5000000", "seed": 49, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind credit population",
         "description": "The credit trades Northwind Traders books in its Seattle credit book.",
         "asset_class_code": "credit", "book": "USD Credit Book",
         "min_tenor_code": "1Y", "max_tenor_code": "10Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 50, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind commodity population",
         "description": "The commodity trades Northwind Traders books in its Seattle commodity book.",
         "asset_class_code": "commodity", "book": "USD Commodity Book",
         "min_tenor_code": "1M", "max_tenor_code": "2Y",
         "min_notional": "50000", "max_notional": "5000000", "seed": 51, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind inflation population",
         "description": "The inflation trades Northwind Traders books in its London inflation book.",
         "asset_class_code": "inflation", "book": "GBP Inflation Book",
         "min_tenor_code": "1Y", "max_tenor_code": "30Y",
         "min_notional": "1000000", "max_notional": "25000000", "seed": 52, "trades_per_book": 20},
        {"party": "Northwind Traders Ltd", "name": "Northwind scripted population",
         "description": "The scripted trades Northwind Traders books in its London scripted book.",
         "asset_class_code": "scripted", "book": "GBP Scripted Book",
         "min_tenor_code": "1Y", "max_tenor_code": "5Y",
         "min_notional": "50000", "max_notional": "5000000", "seed": 53, "trades_per_book": 20}
    ]}'::jsonb)
) as v(code, step_kind, display_order, arguments_json)
where p.code = v.code
  and p.valid_to = ores_utility_infinity_timestamp_fn()
on conflict (tenant_id, seed_profile_id, step_kind)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- The parameters the form declares. A parameter is what the administrator
-- supplies; the step kinds and the demonstration take nothing.
--
-- Operational's pair is the contract's: the root legal entity the tenant is
-- built around, chosen from the entities the deployment holds, and the size of
-- the counterparty set it publishes. The size is a declared choice rather than a
-- number, so a value the run cannot use is not typeable.
insert into ores_iam_seed_profile_parameters_tbl (
    id, tenant_id, seed_profile_id, name, label, data_type, choices_json,
    default_value, is_required, description, display_order,
    version, modified_by, performed_by, change_reason_code, change_commentary
)
select gen_random_uuid(), ores_utility_system_tenant_id_fn(), p.id,
       v.name, v.label, v.data_type, v.choices_json, v.default_value,
       v.is_required, v.description, v.display_order,
       0, current_user, current_user, 'system.initial_load',
       'Initial population of seed profile parameters'
from ores_iam_seed_profiles_tbl p
cross join (values
    ('empty_operational', 'root_lei', 'Root legal entity', 'legal_entity', null, '', false,
     'The top legal entity of the tenant, found by name or LEI among the entities '
     'the deployment holds. Its hierarchy becomes the tenant''s parties. A person '
     'who has none yet leaves it empty: the import then has nothing to read and '
     'says so, and the parties are added later.', 10),
    ('empty_operational', 'counterparty_size', 'Counterparty set', 'choice',
     '["tiny", "small", "large"]'::jsonb, 'small', true,
     'tiny is about 2.5k GLEIF counterparties and covers every region; small is '
     'about 13k; large is about 500k.', 20),
    ('gleif_entity', 'root_lei', 'Parent legal entity', 'legal_entity', null, '', true,
     'Search the legal entities this deployment holds, and the one you choose becomes '
     'the tenant''s hierarchy.', 10),
    ('gleif_entity', 'counterparty_size', 'Counterparty set', 'choice',
     '["tiny", "small", "large"]'::jsonb, 'small', true,
     'tiny is about 2.5k GLEIF counterparties and covers every region; small is '
     'about 13k; large is about 500k.', 20),
    ('acme_demo', 'population_size', 'Population size (trades)', 'integer', null, '1100', false,
     'The trades the demonstration writes, across every asset class. The seeded '
     'total is eleven hundred, the smallest where every class can be its weight of '
     'the population and still book one trade per code it routes: the bonds need '
     'forty-four, which is four per cent of eleven hundred. A class whose code '
     'cycle grows raises that total, and the planner refuses a total that cannot '
     'hold it, naming the smallest one that can. Leave it empty to take the seeded '
     'configs as they stand.', 20),
    ('acme_demo', 'population_interest_rates_percent', 'Interest rates share (%)', 'integer', null, '42', false,
     'The percentage of the population interest rate trades take.', 21),
    ('acme_demo', 'population_fx_percent', 'FX share (%)', 'integer', null, '25', false,
     'The percentage of the population foreign exchange trades take.', 22),
    ('acme_demo', 'population_equity_percent', 'Equity share (%)', 'integer', null, '12', false,
     'The percentage of the population equity trades take.', 23),
    ('acme_demo', 'population_credit_percent', 'Credit share (%)', 'integer', null, '6', false,
     'The percentage of the population credit trades take.', 24),
    ('acme_demo', 'population_commodity_percent', 'Commodity share (%)', 'integer', null, '5', false,
     'The percentage of the population commodity trades take.', 25),
    ('acme_demo', 'population_bond_percent', 'Bond share (%)', 'integer', null, '4', false,
     'The percentage of the population bond trades take.', 26),
    ('acme_demo', 'population_inflation_percent', 'Inflation share (%)', 'integer', null, '3', false,
     'The percentage of the population inflation trades take.', 27),
    ('acme_demo', 'population_scripted_percent', 'Scripted share (%)', 'integer', null, '3', false,
     'The percentage of the population scripted trades take. The eight shares must '
     'sum to a hundred when the size is stated.', 28),
    ('acme_demo', 'counterparty_size', 'Counterparty set', 'choice',
     '["tiny", "small", "large"]'::jsonb, 'tiny', true,
     'ACME demonstrates the whole system, so it carries the tiny set: every region '
     'is represented and provisioning stays quick. Pick a larger set to load it.', 15),
    ('northwind', 'population_size', 'Population size (trades)', 'integer', null, '1000', false,
     'The trades the demonstration writes, across every asset class. The seeded '
     'configs state a few hundred, which is what a demo needs to find work in every '
     'book; state a larger total to fill them. Leave it empty to take the seeded '
     'configs as they stand.', 20),
    ('northwind', 'population_interest_rates_percent', 'Interest rates share (%)', 'integer', null, '42', false,
     'The percentage of the population interest rate trades take.', 21),
    ('northwind', 'population_fx_percent', 'FX share (%)', 'integer', null, '25', false,
     'The percentage of the population foreign exchange trades take.', 22),
    ('northwind', 'population_equity_percent', 'Equity share (%)', 'integer', null, '12', false,
     'The percentage of the population equity trades take.', 23),
    ('northwind', 'population_credit_percent', 'Credit share (%)', 'integer', null, '6', false,
     'The percentage of the population credit trades take.', 24),
    ('northwind', 'population_commodity_percent', 'Commodity share (%)', 'integer', null, '5', false,
     'The percentage of the population commodity trades take.', 25),
    ('northwind', 'population_bond_percent', 'Bond share (%)', 'integer', null, '4', false,
     'The percentage of the population bond trades take.', 26),
    ('northwind', 'population_inflation_percent', 'Inflation share (%)', 'integer', null, '3', false,
     'The percentage of the population inflation trades take.', 27),
    ('northwind', 'population_scripted_percent', 'Scripted share (%)', 'integer', null, '3', false,
     'The percentage of the population scripted trades take. The eight shares must '
     'sum to a hundred when the size is stated.', 28)
) as v(code, name, label, data_type, choices_json, default_value, is_required, description, display_order)
where p.code = v.code
  and p.valid_to = ores_utility_infinity_timestamp_fn()
on conflict (tenant_id, seed_profile_id, name)
where valid_to = ores_utility_infinity_timestamp_fn()
do nothing;

-- Summary
select 'Seed Profiles' as entity, count(*) as count
from ores_iam_seed_profiles_tbl
where valid_to = ores_utility_infinity_timestamp_fn();

select 'Seed Profile Steps' as entity, count(*) as count
from ores_iam_seed_profile_steps_tbl
where valid_to = ores_utility_infinity_timestamp_fn();

select 'Seed Profile Parameters' as entity, count(*) as count
from ores_iam_seed_profile_parameters_tbl
where valid_to = ores_utility_infinity_timestamp_fn();
