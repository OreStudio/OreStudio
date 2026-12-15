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
 * Synthetic Feeds Dataset: Latent
 *
 * The latent FX volatility surfaces, in a dataset of their own, under the
 * latent provider: a system provider no tenant sees, because a latent surface
 * is no vendor's market. Each vendor quotes it with noise of its own. Nothing
 * here lists a pair or an expiry: the surfaces are the pairs the published FX
 * volatility surface blueprints calibrate and that the Bloomberg dataset's spot
 * feeds quote, at the expiries those blueprints' pillars name. A cross the
 * Bloomberg dataset quotes no spot for has no spot to strike a surface against,
 * so it is left for the task that quotes crosses consistently with their legs.
 *
 * A surface reads the Bloomberg spot of its pair, and the Bloomberg
 * discounting curves of its two currencies: each currency's curve with no
 * tenor. The publish stores these edges by name, so the surface reads the feeds
 * named here and no rule searches for them.
 *
 * Each surface starts at its pair's spot volatility: the primary component of
 * the pair's spot mixture has a per-tick stdev of the annual vol over the square
 * root of the ticks in a year, read from the spot feed's own ticks per hour, so
 * every expiry's starting ATM vol is that stdev times that root, and the surface
 * and the spot it is struck against start from one level.
 *
 * The blueprints are read across datasets, because they live in the refdata
 * dataset; there is one blueprint per pair, so a pair's expiries are its one
 * blueprint's pillars. The dynamics are the models' documented defaults.
 *
 * Four contributors observe each surface. Bloomberg, ICE and Tradeweb are the
 * vendors the curves are quoted by, each with noise of its own, so a party's
 * adapters receive three views of one market. The clean contributor is demo:
 * it has no noise, and the demo notation writes no id for a volatility point,
 * so no adapter is offered its points and no tenant subscribes to it. It
 * records the latent surface itself, as market ticks, for the tests to
 * compare against.
 *
 * Each currency of a published swaption volatility surface blueprint has one
 * latent swaption surface, at that blueprint's expiries and swap tenors. It
 * follows the Bloomberg discounting curve of its currency, the one with no
 * tenor, and starts where that curve's law puts it, so it states no level of its
 * own. The same four contributors quote it, their noise scaled into normal
 * volatility by the surface's noise scale.
 *
 * Each index the Headline Position's caps reference has one latent cap and
 * floor surface. It shares the state of its currency's swaption surface, so it
 * is staged after that surface, and it is projected on ICE's LIBOR curve of its
 * tenor or on Bloomberg's overnight curve, so it runs after those datasets; the
 * block refuses either missing.
 * The same four contributors quote it, with cap and floor noise profiles.
 *
 * Ids are derived from names, so the publish writes new versions of the same
 * rows on a second run. This runs after the refdata layer, which stages the
 * blueprints, and after the Bloomberg dataset. This script is idempotent.
 */

DO $$
BEGIN
    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        'synthetic.feeds.latent',
        'Synthetic Market Data',
        'Trading',
        'Reference Data',
        'NONE',
        'Primary',
        'Synthetic',
        'Raw',
        'OreStudio Code Generation Methodology',
        'Synthetic Feeds: Latent',
        'The latent FX and swaption volatility surfaces that the vendors quote with noise of their own: no vendor''s market, so the system provider latent publishes them.',
        'ORESTUDIO',
        'Latent feeds for the Synthetic data collections bundle',
        current_date,
        'Internal Use Only',
        'synthetic_feeds'
    );
END $$;

do $$
declare
    v_dataset_id uuid;
    v_spot_dataset_id uuid;
    v_tenant_id uuid := ores_utility_system_tenant_id_fn();
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'synthetic.feeds.latent'
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_spot_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'synthetic.feeds.bloomberg'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_spot_dataset_id is null then
        raise exception 'Dataset not found: synthetic.feeds.bloomberg';
    end if;

    if exists (
        select 1 from ores_dq_fx_vol_surface_feeds_artefact_tbl where dataset_id = v_dataset_id
    ) then
        raise debug 'Latent volatility surfaces already populated for dataset %', v_dataset_id;
        return;
    end if;

    create temporary table t_vol_pairs (
        base text, quote text, feed_id uuid, atm_vol double precision,
        base_curve_name text, quote_curve_name text
    ) on commit drop;

    insert into t_vol_pairs (base, quote, feed_id, atm_vol, base_curve_name, quote_curve_name)
    select distinct b.base_currency_code, b.quote_currency_code,
           md5('synthetic.feeds.latent|fx_vol_surface_feed|' || b.base_currency_code || b.quote_currency_code)::uuid,
           g.stdev * sqrt(f.ticks_per_hour * 24.0 * 365.0),
           ores_synthetic_yield_curve_name_fn(bc.provider_code, bc.index_family, bc.currency_code, bc.tenor),
           ores_synthetic_yield_curve_name_fn(qc.provider_code, qc.index_family, qc.currency_code, qc.tenor)
    from ores_dq_fx_vol_surface_blueprints_artefact_tbl b
    join ores_dq_fx_spot_generation_configs_artefact_tbl f
      on f.dataset_id = v_spot_dataset_id
     and f.base_currency_code = b.base_currency_code
     and f.quote_currency_code = b.quote_currency_code
    join ores_dq_gmm_components_artefact_tbl g
      on g.dataset_id = v_spot_dataset_id
     and g.base_currency_code = b.base_currency_code
     and g.quote_currency_code = b.quote_currency_code
     and g.component_index = 0
    join ores_dq_ir_curve_generation_configs_artefact_tbl bc
      on bc.dataset_id = v_spot_dataset_id
     and bc.currency_code = b.base_currency_code
     and bc.tenor = ''
    join ores_dq_ir_curve_generation_configs_artefact_tbl qc
      on qc.dataset_id = v_spot_dataset_id
     and qc.currency_code = b.quote_currency_code
     and qc.tenor = '';

    if not exists (select 1 from t_vol_pairs) then
        raise exception 'No blueprint pair has a Bloomberg spot feed and curves: the blueprints must be staged first.';
    end if;

    if (select count(*) from t_vol_pairs) <> (select count(distinct (base, quote)) from t_vol_pairs) then
        raise exception 'A currency has more than one Bloomberg curve with no tenor, so a surface has no single discounting curve.';
    end if;

    create temporary table t_vol_contributors (
        provider_code text, surface_kind text, contributor_id uuid, noise double precision,
        wing_widening double precision, expiry_widening double precision,
        quote_step double precision, missing_probability double precision,
        stale_probability double precision, outlier_probability double precision,
        outlier_size double precision, bias double precision
    ) on commit drop;

    insert into t_vol_contributors
    -- An FX row keeps the id it had before profiles were kept per kind.
    select c.provider_code, c.surface_kind,
           case c.surface_kind
               when 'fx' then md5('synthetic.feeds.latent|fx_vol_contributor|' || c.provider_code)
               else md5('synthetic.feeds.latent|vol_contributor|' || c.surface_kind || '|' || c.provider_code)
           end::uuid,
           c.noise, c.wing_widening, c.expiry_widening, c.quote_step,
           c.missing_probability, c.stale_probability, c.outlier_probability,
           c.outlier_size, c.bias
    from (values
        -- FX: lognormal volatility, widening with the expiry as long-dated options thin out.
        ('bloomberg', 'fx',       0.002,   1.0, 0.5,  0.0005,  0.02, 0.05, 0.001, 0.01,    0.0),
        ('ice',       'fx',       0.0025,  1.2, 0.6,  0.0005,  0.03, 0.06, 0.001, 0.01,    0.0005),
        ('tradeweb',  'fx',       0.003,   1.1, 0.4,  0.001,   0.03, 0.04, 0.002, 0.01,   -0.0005),
        ('demo',      'fx',       0.0,     0.0, 0.0,  0.0,     0.0,  0.0,  0.0,   0.0,     0.0),
        -- Swaptions: normal volatility, half a basis point or so at the money and wider on
        -- the wings, with no widening by expiry, since a swaption grid is quoted as densely at
        -- ten years as at one. The sizes are this project's assumption, not a published figure.
        ('bloomberg', 'swaption', 0.00005, 1.0, 0.0,  0.00001, 0.02, 0.05, 0.001, 0.0005,  0.0),
        ('ice',       'swaption', 0.00006, 1.2, 0.0,  0.00001, 0.03, 0.06, 0.001, 0.0005,  0.00002),
        ('tradeweb',  'swaption', 0.00007, 1.1, 0.0,  0.00001, 0.03, 0.04, 0.002, 0.0005, -0.00002),
        ('demo',      'swaption', 0.0,     0.0, 0.0,  0.0,     0.0,  0.0,  0.0,   0.0,     0.0),
        -- Caps and floors: normal volatility, as for swaptions, since both are quoted on one
        -- rate state. The sizes are this project's assumption, not a published figure.
        ('bloomberg', 'cap_floor', 0.00005, 1.0, 0.0, 0.00001, 0.02, 0.05, 0.001, 0.0005,  0.0),
        ('ice',       'cap_floor', 0.00006, 1.2, 0.0, 0.00001, 0.03, 0.06, 0.001, 0.0005,  0.00002),
        ('tradeweb',  'cap_floor', 0.00007, 1.1, 0.0, 0.00001, 0.03, 0.04, 0.002, 0.0005, -0.00002),
        ('demo',      'cap_floor', 0.0,     0.0, 0.0, 0.0,     0.0,  0.0,  0.0,   0.0,     0.0)
    ) as c(provider_code, surface_kind, noise, wing_widening, expiry_widening, quote_step,
           missing_probability, stale_probability, outlier_probability, outlier_size, bias);

    insert into ores_dq_vol_contributors_artefact_tbl (
        dataset_id, tenant_id, id, version, provider_code, surface_kind, noise, wing_widening,
        expiry_widening, quote_step, missing_probability, stale_probability,
        outlier_probability, outlier_size, bias
    )
    select v_dataset_id, v_tenant_id, c.contributor_id, 0, c.provider_code, c.surface_kind,
           c.noise, c.wing_widening, c.expiry_widening, c.quote_step,
           c.missing_probability, c.stale_probability, c.outlier_probability,
           c.outlier_size, c.bias
    from t_vol_contributors c;

    insert into ores_dq_fx_vol_surface_feeds_artefact_tbl (
        dataset_id, tenant_id, id, version, base_currency_code, quote_currency_code,
        provider_code, ticks_per_hour, enabled, auto_start, arrival_mode, branching_ratio,
        decay, sensitivity, skew_reversion, skew_volatility, curvature_reversion,
        curvature_volatility, spot_skew_correlation,
        segment_correlation, start_skew, start_curvature,
        spot_oresmd_uri, spot_provider_code, base_curve_name, quote_curve_name
    )
    select v_dataset_id, v_tenant_id, p.feed_id, 0, p.base, p.quote,
           'latent', 12, true, true, 'periodic', 0.0,
           1.0, 1.0, 3.0, 0.6, 3.0,
           0.4, -0.4,
           0.9, -0.1, 0.8,
           'oresmd://fx/' || p.base || '?type=quote&instrument=fx_spot&quote=rate&ccy=' || p.quote,
           'bloomberg', p.base_curve_name, p.quote_curve_name
    from t_vol_pairs p;

    insert into ores_dq_fx_vol_surface_feed_expiries_artefact_tbl (
        dataset_id, tenant_id, id, version, feed_id, tenor, atm_vol,
        variance_reversion, variance_volatility
    )
    select distinct v_dataset_id, v_tenant_id,
           md5('synthetic.feeds.latent|fx_vol_surface_feed_expiry|' || p.base || p.quote
               || '|' || x.expiry_code)::uuid,
           0, p.feed_id, x.expiry_code, p.atm_vol, 2.0, 0.08
    from t_vol_pairs p
    join ores_dq_fx_vol_surface_blueprints_artefact_tbl b
      on b.base_currency_code = p.base and b.quote_currency_code = p.quote
    join ores_dq_fx_vol_surface_pillars_artefact_tbl x
      on x.dataset_id = b.dataset_id and x.blueprint_id = b.id;

    insert into ores_dq_fx_vol_views_artefact_tbl (
        dataset_id, tenant_id, id, version, feed_id, contributor_id
    )
    select v_dataset_id, v_tenant_id,
           md5('synthetic.feeds.latent|fx_vol_view|' || p.base || p.quote
               || '|' || c.provider_code)::uuid,
           0, p.feed_id, c.contributor_id
    from t_vol_pairs p
    cross join t_vol_contributors c
    where c.surface_kind = 'fx';
end $$;

do $$
declare
    v_dataset_id uuid;
    v_spot_dataset_id uuid;
    v_tenant_id uuid := ores_utility_system_tenant_id_fn();
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'synthetic.feeds.latent'
      and valid_to = ores_utility_infinity_timestamp_fn();

    select id into v_spot_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'synthetic.feeds.bloomberg'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if exists (
        select 1 from ores_dq_swaption_vol_surface_feeds_artefact_tbl where dataset_id = v_dataset_id
    ) then
        raise debug 'Latent swaption surfaces already populated for dataset %', v_dataset_id;
        return;
    end if;

    create temporary table t_swaption_currencies (
        currency text, feed_id uuid, expiries text, terms text, curve_name text
    ) on commit drop;

    insert into t_swaption_currencies (currency, feed_id, expiries, terms, curve_name)
    select b.currency_code,
           md5('synthetic.feeds.latent|swaption_vol_surface_feed|' || b.currency_code)::uuid,
           b.output_expiries, b.output_terms,
           ores_synthetic_yield_curve_name_fn(c.provider_code, c.index_family, c.currency_code, c.tenor)
    from ores_refdata_ir_vol_surface_blueprints_tbl b
    join ores_dq_ir_curve_generation_configs_artefact_tbl c
      on c.dataset_id = v_spot_dataset_id
     and c.currency_code = b.currency_code
     and c.tenor = ''
    where b.tenant_id = v_tenant_id
      and b.valid_to = ores_utility_infinity_timestamp_fn()
      -- Only a swaption blueprint states a swaption grid; a pass_through one is a cap surface.
      and b.smile_model = 'normal_essvi';

    if not exists (select 1 from t_swaption_currencies) then
        raise exception 'No swaption blueprint currency has a Bloomberg curve: the blueprints must be published first.';
    end if;

    if (select count(*) from t_swaption_currencies) <> (select count(distinct currency) from t_swaption_currencies) then
        raise exception 'A currency has more than one swaption blueprint or untenored Bloomberg curve, so its surface has no single grid or curve.';
    end if;

    -- The volatility of variance moves a normal variance, in rate squared: a 90bp vol is a
    -- variance near 8e-5, so 0.01 moves it by about 1.1 of itself per square root of a year, a
    -- volatility of volatility near 55% a year. The FX surfaces' 0.08 moves a lognormal variance
    -- near 0.02, and on a normal one it would move about ten times too far: a cell would fall to
    -- its floor within a tick.
    insert into ores_dq_swaption_vol_surface_feeds_artefact_tbl (
        dataset_id, tenant_id, id, version, currency_code, provider_code,
        ticks_per_hour, enabled, auto_start, arrival_mode, branching_ratio, decay, sensitivity,
        skew_reversion, skew_volatility, curvature_reversion, curvature_volatility,
        rate_skew_correlation, segment_correlation,
        variance_reversion, variance_volatility,
        expiries, terms, curve_name
    )
    select v_dataset_id, v_tenant_id, c.feed_id, 0, c.currency, 'latent',
           12, true, true, 'periodic', 0.0, 1.0, 1.0,
           3.0, 0.6, 3.0, 0.4,
           -0.3, 0.9,
           2.0, 0.01,
           c.expiries, c.terms, c.curve_name
    from t_swaption_currencies c;

    -- A view applies its vendor's swaption noise profile, which the block above stages.
    if (select count(*) from ores_dq_vol_contributors_artefact_tbl
        where dataset_id = v_dataset_id and surface_kind = 'swaption') <> 4 then
        raise exception 'The four swaption volatility contributors a swaption view applies are not staged in dataset %.', v_dataset_id;
    end if;

    insert into ores_dq_swaption_vol_views_artefact_tbl (
        dataset_id, tenant_id, id, version, feed_id, contributor_id
    )
    select v_dataset_id, v_tenant_id,
           md5('synthetic.feeds.latent|swaption_vol_view|' || c.currency || '|' || x.provider_code)::uuid,
           0, c.feed_id,
           md5('synthetic.feeds.latent|vol_contributor|swaption|' || x.provider_code)::uuid
    from t_swaption_currencies c
    cross join (values ('bloomberg'), ('ice'), ('tradeweb'), ('demo')) as x(provider_code);
end $$;

do $$
declare
    v_dataset_id uuid;
    v_tenant_id uuid := ores_utility_system_tenant_id_fn();
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = 'synthetic.feeds.latent'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if exists (
        select 1 from ores_dq_cap_floor_vol_surface_feeds_artefact_tbl where dataset_id = v_dataset_id
    ) then
        raise debug 'Latent cap and floor surfaces already populated for dataset %', v_dataset_id;
        return;
    end if;

    -- Each index shares the swaption state of its currency, so it follows the curve the
    -- currency's swaption surface follows, and is projected on a vendor's curve of the
    -- index: ICE's for a LIBOR index, and Bloomberg's overnight curve for an overnight one.
    -- A LIBOR caplet's period is its index's tenor. An overnight index's tenor is 1D, which is
    -- what ORE keys its cap quotes by, and its caplets compound over three months.
    create temporary table t_cap_wanted (
        index_name text, currency text, family text, tenor text, period text,
        curve_provider text, curve_dataset text, curve_tenor text
    ) on commit drop;

    insert into t_cap_wanted values
        ('USD-LIBOR-1M', 'USD', 'libor', '1M', '1M', 'ice', 'synthetic.feeds.ice', '1M'),
        ('USD-LIBOR-6M', 'USD', 'libor', '6M', '6M', 'ice', 'synthetic.feeds.ice', '6M'),
        ('GBP-LIBOR-3M', 'GBP', 'libor', '3M', '3M', 'ice', 'synthetic.feeds.ice', '3M'),
        ('USD-SOFR', 'USD', 'sofr', '1D', '3M', 'bloomberg', 'synthetic.feeds.bloomberg', ''),
        ('GBP-SONIA', 'GBP', 'sonia', '1D', '3M', 'bloomberg', 'synthetic.feeds.bloomberg', ''),
        ('HKD-HONIA', 'HKD', 'honia', '1D', '3M', 'bloomberg', 'synthetic.feeds.bloomberg', '');

    create temporary table t_cap_indices (
        index_name text, currency text, family text, tenor text, period text, feed_id uuid,
        curve_name text, index_curve_name text
    ) on commit drop;

    insert into t_cap_indices
    select i.index_name, i.currency, i.family, i.tenor, i.period,
           md5('synthetic.feeds.latent|cap_floor_vol_surface_feed|' || i.index_name)::uuid,
           s.curve_name,
           ores_synthetic_yield_curve_name_fn(i.curve_provider, i.family, i.currency, i.curve_tenor)
    from t_cap_wanted i
    join ores_dq_swaption_vol_surface_feeds_artefact_tbl s
      on s.dataset_id = v_dataset_id and s.currency_code = i.currency;

    if (select count(*) from t_cap_indices) <> (select count(*) from t_cap_wanted) then
        raise exception 'A cap index has no swaption surface of its currency to share: the swaption surfaces must be staged first.';
    end if;

    if exists (
        select 1 from t_cap_wanted i
        where not exists (
            select 1 from ores_dq_ir_curve_generation_configs_artefact_tbl c
            join ores_dq_datasets_tbl d on d.id = c.dataset_id and d.code = i.curve_dataset
             and d.valid_to = ores_utility_infinity_timestamp_fn()
            where c.currency_code = i.currency and c.index_family = i.family
              and c.tenor = i.curve_tenor)
    ) then
        raise exception 'A cap index has no vendor curve to project it: the ICE and Bloomberg datasets must be staged first.';
    end if;

    -- The maturities and strikes of a broker's cap screen: caps to twenty years, and
    -- strikes either side of where the curves sit.
    insert into ores_dq_cap_floor_vol_surface_feeds_artefact_tbl (
        dataset_id, tenant_id, id, version, index_name, currency_code, provider_code,
        ticks_per_hour, enabled, auto_start, arrival_mode, branching_ratio, decay, sensitivity,
        index_tenor, rate_computation_period, maturities, strikes, curve_name, index_curve_name
    )
    select v_dataset_id, v_tenant_id, i.feed_id, 0, i.index_name, i.currency, 'latent',
           12, true, true, 'periodic', 0.0, 1.0, 1.0,
           i.tenor, i.period, '1Y,2Y,3Y,4Y,5Y,7Y,10Y,12Y,15Y,20Y',
           'ATM,0.01,0.02,0.03,0.04,0.05,0.06,0.07',
           i.curve_name, i.index_curve_name
    from t_cap_indices i;

    -- A view applies its vendor's cap and floor noise profile, which an earlier block stages.
    if exists (
        select 1 from (values ('bloomberg'), ('ice'), ('tradeweb'), ('demo')) as x(provider_code)
        where not exists (
            select 1 from ores_dq_vol_contributors_artefact_tbl c
            where c.dataset_id = v_dataset_id and c.surface_kind = 'cap_floor'
              and c.provider_code = x.provider_code)
    ) then
        raise exception 'A cap and floor volatility contributor a cap view applies is not staged in dataset %.', v_dataset_id;
    end if;

    insert into ores_dq_cap_floor_vol_views_artefact_tbl (
        dataset_id, tenant_id, id, version, feed_id, contributor_id
    )
    select v_dataset_id, v_tenant_id,
           md5('synthetic.feeds.latent|cap_floor_vol_view|' || i.index_name || '|' || x.provider_code)::uuid,
           0, i.feed_id,
           md5('synthetic.feeds.latent|vol_contributor|cap_floor|' || x.provider_code)::uuid
    from t_cap_indices i
    cross join (values ('bloomberg'), ('ice'), ('tradeweb'), ('demo')) as x(provider_code);
end $$;
