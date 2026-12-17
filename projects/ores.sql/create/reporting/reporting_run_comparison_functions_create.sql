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
 * Comparison of Two Report Runs
 *
 * Three functions compare the results of two runs, as "Group types of a
 * composite report: diff, partition and overlay" states the diff. They run as
 * the caller, so the row-level security of each result store scopes them to the
 * session's tenant and parties exactly as a read of one run is scoped.
 *
 * A full join in PostgreSQL needs a condition it can hash or merge, and "is not
 * distinct from" is neither. Each nullable key column is therefore joined as two
 * equalities, its value with null read as the empty string and whether it is
 * null, which matches exactly the rows "is not distinct from" would.
 */

-- Each function is granted to the reporting service, which serves the
-- comparison, and to the read-write role the test suites sign in under, so the
-- comparison can be tested; PostgreSQL's default grant to PUBLIC is revoked.

/**
 * The keys of two runs, joined store by store on each store's full key.
 *
 * A metric is keyed by its family, measure, subject, currency, scenario, factor
 * and qualifiers; a cashflow by its family, subject, scenario, cashflow number,
 * leg, part, measure and as-of instant, which is the store's own natural key
 * without the run; a text value by its family, subject and name. A key one run
 * does not hold has a null value on that run's side.
 */
create or replace function ores_reporting_compare_run_keys_fn(
    p_tenant_id    uuid,
    p_baseline_id  uuid,
    p_candidate_id uuid
)
returns table (
    store           text,
    family          text,
    measure         text,
    subject_type    text,
    subject_id      text,
    currency        text,
    scenario        text,
    factor          text,
    detail          text,
    baseline_value  double precision,
    candidate_value double precision,
    baseline_text   text,
    candidate_text  text
) as $$
    with
    bm as (
        select m.family, m.measure, m.subject_type, m.subject_id, m.currency,
               m.scenario, m.factor, m.qualifiers, m.value
        from ores_reporting_report_metrics_tbl m
        where m.tenant_id = p_tenant_id
          and m.report_instance_id = p_baseline_id
          and m.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    cm as (
        select m.family, m.measure, m.subject_type, m.subject_id, m.currency,
               m.scenario, m.factor, m.qualifiers, m.value
        from ores_reporting_report_metrics_tbl m
        where m.tenant_id = p_tenant_id
          and m.report_instance_id = p_candidate_id
          and m.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    bc as (
        select c.family, c.measure, c.subject_type, c.subject_id, c.scenario,
               c.cashflow_no, c.leg_no, c.part, c.as_of, c.currency, c.value
        from ores_reporting_report_cashflows_tbl c
        where c.tenant_id = p_tenant_id
          and c.report_instance_id = p_baseline_id
          and c.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    cc as (
        select c.family, c.measure, c.subject_type, c.subject_id, c.scenario,
               c.cashflow_no, c.leg_no, c.part, c.as_of, c.currency, c.value
        from ores_reporting_report_cashflows_tbl c
        where c.tenant_id = p_tenant_id
          and c.report_instance_id = p_candidate_id
          and c.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    bt as (
        select t.family, t.name, t.subject_type, t.subject_id, t.value, t.figure
        from ores_reporting_report_text_values_tbl t
        where t.tenant_id = p_tenant_id
          and t.report_instance_id = p_baseline_id
          and t.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    ct as (
        select t.family, t.name, t.subject_type, t.subject_id, t.value, t.figure
        from ores_reporting_report_text_values_tbl t
        where t.tenant_id = p_tenant_id
          and t.report_instance_id = p_candidate_id
          and t.valid_to = ores_utility_infinity_timestamp_fn()
    )
    select 'metric',
           coalesce(bm.family, cm.family),
           coalesce(bm.measure, cm.measure),
           coalesce(bm.subject_type, cm.subject_type),
           coalesce(bm.subject_id, cm.subject_id),
           coalesce(bm.currency, cm.currency),
           case when bm.family is not null then bm.scenario else cm.scenario end,
           case when bm.family is not null then bm.factor else cm.factor end,
           case when bm.family is not null then bm.qualifiers else cm.qualifiers end,
           bm.value, cm.value, null::text, null::text
    from bm
    full join cm
      on cm.family = bm.family
     and cm.measure = bm.measure
     and cm.subject_type = bm.subject_type
     and cm.subject_id = bm.subject_id
     and cm.currency = bm.currency
     and coalesce(cm.scenario, '') = coalesce(bm.scenario, '')
     and (cm.scenario is null) = (bm.scenario is null)
     and coalesce(cm.factor, '') = coalesce(bm.factor, '')
     and (cm.factor is null) = (bm.factor is null)
     and coalesce(cm.qualifiers, '') = coalesce(bm.qualifiers, '')
     and (cm.qualifiers is null) = (bm.qualifiers is null)
    union all
    select 'cashflow',
           coalesce(bc.family, cc.family),
           coalesce(bc.measure, cc.measure),
           coalesce(bc.subject_type, cc.subject_type),
           coalesce(bc.subject_id, cc.subject_id),
           coalesce(bc.currency, cc.currency),
           coalesce(bc.scenario, cc.scenario),
           null::text,
           concat_ws('/', coalesce(bc.cashflow_no, cc.cashflow_no),
                     coalesce(bc.leg_no, cc.leg_no), coalesce(bc.part, cc.part),
                     to_char(coalesce(bc.as_of, cc.as_of) at time zone 'UTC', 'YYYY-MM-DD')),
           bc.value, cc.value, null::text, null::text
    from bc
    full join cc
      on cc.family = bc.family
     and cc.measure = bc.measure
     and cc.subject_type = bc.subject_type
     and cc.subject_id = bc.subject_id
     and cc.scenario = bc.scenario
     and cc.cashflow_no = bc.cashflow_no
     and cc.leg_no = bc.leg_no
     and cc.part = bc.part
     and cc.as_of = bc.as_of
    union all
    select 'text',
           coalesce(bt.family, ct.family),
           coalesce(bt.name, ct.name),
           coalesce(bt.subject_type, ct.subject_type),
           coalesce(bt.subject_id, ct.subject_id),
           null::text, null::text, null::text, null::text,
           bt.figure, ct.figure, bt.value, ct.value
    from bt
    full join ct
      on ct.family = bt.family
     and ct.name = bt.name
     and ct.subject_type = bt.subject_type
     and ct.subject_id = bt.subject_id;
$$ language sql stable set search_path = public, pg_temp;

comment on function ores_reporting_compare_run_keys_fn(uuid, uuid, uuid) is
'Every result key of two runs, joined store by store on the store''s full key, with
each run''s value beside it; a key one run does not hold has a null value on that
side.';

revoke execute on function ores_reporting_compare_run_keys_fn(uuid, uuid, uuid) from public;
grant execute on function ores_reporting_compare_run_keys_fn(uuid, uuid, uuid)
    to :reporting_service_user;
grant execute on function ores_reporting_compare_run_keys_fn(uuid, uuid, uuid)
    to :rw_role;

/**
 * The comparison of two runs at one level.
 *
 * Each key is classified once: moved when both runs hold it and the values
 * differ by more than the tolerance, or the texts differ; unchanged when both
 * hold it otherwise; in one run only when one does not. The sections are:
 *
 * - result: the families that state what a run valued;
 * - execution: runtimes and pricing_stats, which state how a run executed and
 *   differ between any two runs;
 * - baseline_only and candidate_only: the keys one run holds, within the
 *   families both runs store;
 * - family_one_run_only: a family one run stores and the other does not, which
 *   is a difference of the definitions rather than of the engines;
 * - failed_baseline_only and failed_candidate_only: a trade one run failed or
 *   excluded and the other did not; a failure is an error recorded against the
 *   trade, an exclusion a trade whose readiness the run recorded incomplete.
 *
 * At the trade level a row is one key. At the book, counterparty and measure
 * levels a row is the sum of each run's values for the group, the measure, the
 * currency, the scenario and the factor, over every key the group holds, so a
 * group's figure is the run's figure for it; the counts say how many of its keys
 * moved, stood still or appear in one run only. The baseline_only and
 * candidate_only sections list those same keys one by one, keyed by their
 * subject at every level, so a group's counts and the listed keys describe the
 * same keys twice on purpose: the group says how many, the section says which.
 *
 * A trade's book is the one the candidate's readiness recorded, or the
 * baseline's when the candidate recorded none; its counterparty is the one its
 * npv_report row names, the candidate's first. Two runs of a diff read one
 * version of each trade, so the two agree; two runs of one report on two days
 * may not, and the candidate's is the current one. A subject that is not a
 * trade, or a trade neither run recorded a book or a counterparty for, falls
 * in the group with an empty key. A text has no sum, so at an aggregate level
 * its row carries the counts alone.
 */
create or replace function ores_reporting_compare_runs_fn(
    p_tenant_id    uuid,
    p_baseline_id  uuid,
    p_candidate_id uuid,
    p_level        text,
    p_tolerance    double precision,
    p_only_moved   boolean
)
returns table (
    section         text,
    group_key       text,
    store           text,
    family          text,
    measure         text,
    currency        text,
    scenario        text,
    factor          text,
    detail          text,
    baseline_value  double precision,
    candidate_value double precision,
    baseline_text   text,
    candidate_text  text,
    change          double precision,
    change_pct      double precision,
    moved           bigint,
    unchanged       bigint,
    baseline_only   bigint,
    candidate_only  bigint
) as $$
declare
    v_tolerance double precision := greatest(coalesce(p_tolerance, 0), 0);
begin
    if p_tolerance is not null and p_tolerance in ('NaN'::float8, 'Infinity'::float8, '-Infinity'::float8) then
        raise exception 'A tolerance is a finite number, and % is not.', p_tolerance
            using errcode = '22023';
    end if;
    if p_level not in ('trade', 'book', 'counterparty', 'measure') then
        raise exception 'A comparison has no level %: it answers at trade, book, counterparty or measure.', p_level
            using errcode = '22023';
    end if;

    return query
    with
    k as (
        select * from ores_reporting_compare_run_keys_fn(p_tenant_id, p_baseline_id, p_candidate_id)
    ),
    families as (
        select k.family,
               bool_or(k.baseline_value is not null or k.baseline_text is not null) as in_baseline,
               bool_or(k.candidate_value is not null or k.candidate_text is not null) as in_candidate
        from k group by k.family
    ),
    classified as (
        select k.*,
               case when k.family in ('runtimes', 'pricing_stats') then 'execution' else 'result' end as part,
               case
                   when k.store = 'text' and k.baseline_text is not null and k.candidate_text is not null then
                       case when k.baseline_text = k.candidate_text then 'unchanged' else 'moved' end
                   when k.store = 'text' then
                       case when k.baseline_text is null then 'candidate_only' else 'baseline_only' end
                   when k.baseline_value is not null and k.candidate_value is not null then
                       case when abs(k.candidate_value - k.baseline_value) > v_tolerance
                            then 'moved' else 'unchanged' end
                   when k.baseline_value is null then 'candidate_only'
                   else 'baseline_only'
               end as class
        from k
        join families f on f.family = k.family and f.in_baseline and f.in_candidate
    ),
    books as (
        select distinct on (r.trade_id) r.trade_id, r.book_id::text as book_id
        from ores_reporting_report_trade_market_readinesses_tbl r
        where r.tenant_id = p_tenant_id
          and r.report_instance_id in (p_baseline_id, p_candidate_id)
          and r.valid_to = ores_utility_infinity_timestamp_fn()
        order by r.trade_id, (r.report_instance_id = p_candidate_id) desc
    ),
    counterparties as (
        select distinct on (m.subject_id) m.subject_id,
               m.qualifiers::jsonb ->> 'CounterParty' as counterparty_id
        from ores_reporting_report_metrics_tbl m
        where m.tenant_id = p_tenant_id
          and m.report_instance_id in (p_baseline_id, p_candidate_id)
          and m.valid_to = ores_utility_infinity_timestamp_fn()
          and m.family = 'npv_report'
          and m.subject_type = 'trade'
          and m.qualifiers::jsonb ? 'CounterParty'
        order by m.subject_id, (m.report_instance_id = p_candidate_id) desc
    ),
    grouped as (
        select c.*,
               case p_level
                   when 'trade' then c.subject_id
                   when 'book' then coalesce(case when c.subject_type = 'trade' then b.book_id end, '')
                   when 'counterparty' then coalesce(case when c.subject_type = 'trade' then cp.counterparty_id end, '')
                   else ''
               end as gkey
        from classified c
        left join books b on b.trade_id = c.subject_id and c.subject_type = 'trade'
        left join counterparties cp on cp.subject_id = c.subject_id and c.subject_type = 'trade'
    ),
    by_key as (
        select g.part, g.gkey, g.store, g.family, g.measure, g.currency, g.scenario, g.factor,
               g.detail, g.baseline_value, g.candidate_value, g.baseline_text, g.candidate_text,
               g.candidate_value - g.baseline_value as change,
               case when g.baseline_value is null or g.baseline_value = 0 then null
                    else (g.candidate_value - g.baseline_value) / abs(g.baseline_value) * 100 end as change_pct,
               (g.class = 'moved')::int::bigint as moved,
               (g.class = 'unchanged')::int::bigint as unchanged,
               0::bigint as baseline_only,
               0::bigint as candidate_only
        from grouped g
        where p_level = 'trade'
          and g.class in ('moved', 'unchanged')
          and (not coalesce(p_only_moved, true) or g.class = 'moved')
    ),
    by_group as (
        select a.part, a.gkey, a.store, a.family, a.measure, a.currency, a.scenario, a.factor,
               null::text as detail, a.baseline_value, a.candidate_value,
               null::text as baseline_text, null::text as candidate_text,
               coalesce(a.candidate_value, 0) - coalesce(a.baseline_value, 0) as change,
               case when a.baseline_value is null or a.baseline_value = 0 then null
                    else (coalesce(a.candidate_value, 0) - a.baseline_value) / abs(a.baseline_value) * 100 end,
               a.moved, a.unchanged, a.baseline_only, a.candidate_only
        from (
            select g.part, g.gkey, g.store, g.family, g.measure, g.currency, g.scenario, g.factor,
                   sum(case when g.store <> 'text' then g.baseline_value end) as baseline_value,
                   sum(case when g.store <> 'text' then g.candidate_value end) as candidate_value,
                   count(*) filter (where g.class = 'moved') as moved,
                   count(*) filter (where g.class = 'unchanged') as unchanged,
                   count(*) filter (where g.class = 'baseline_only') as baseline_only,
                   count(*) filter (where g.class = 'candidate_only') as candidate_only
            from grouped g
            where p_level <> 'trade'
            group by g.part, g.gkey, g.store, g.family, g.measure, g.currency, g.scenario, g.factor
        ) a
        where not coalesce(p_only_moved, true)
           or a.moved > 0 or a.baseline_only > 0 or a.candidate_only > 0
           or abs(coalesce(a.candidate_value, 0) - coalesce(a.baseline_value, 0)) > v_tolerance
    ),
    one_run as (
        select g.class as part, g.subject_id as gkey, g.store, g.family, g.measure, g.currency,
               g.scenario, g.factor, g.detail, g.baseline_value, g.candidate_value,
               g.baseline_text, g.candidate_text,
               null::double precision as change, null::double precision as change_pct,
               0::bigint as moved, 0::bigint as unchanged,
               (g.class = 'baseline_only')::int::bigint as baseline_only,
               (g.class = 'candidate_only')::int::bigint as candidate_only
        from grouped g
        where g.class in ('baseline_only', 'candidate_only')
    ),
    one_family as (
        select 'family_one_run_only'::text, k.family, null::text, k.family, null::text, null::text,
               null::text, null::text, null::text, null::double precision, null::double precision,
               null::text, null::text, null::double precision, null::double precision,
               0::bigint, 0::bigint,
               count(*) filter (where k.baseline_value is not null or k.baseline_text is not null),
               count(*) filter (where k.candidate_value is not null or k.candidate_text is not null)
        from k
        join families f on f.family = k.family and not (f.in_baseline and f.in_candidate)
        group by k.family
    ),
    -- The error events are written once and never versioned, so they carry no
    -- valid_to to filter on; the readiness rows are temporal and are filtered.
    failures as (
        select f.report_instance_id, f.subject_id, min(f.message) as message
        from (
            select e.report_instance_id, e.subject_id, e.message
            from ores_reporting_report_error_events_tbl e
            where e.tenant_id = p_tenant_id
              and e.report_instance_id in (p_baseline_id, p_candidate_id)
              and e.subject = 'trade'
              and e.severity = 'error'
              and e.subject_id is not null
            union all
            select r.report_instance_id, r.trade_id,
                   'Excluded: the market did not answer every address the trade names.'
            from ores_reporting_report_trade_market_readinesses_tbl r
            where r.tenant_id = p_tenant_id
              and r.report_instance_id in (p_baseline_id, p_candidate_id)
              and r.valid_to = ores_utility_infinity_timestamp_fn()
              and not r.complete
        ) f
        group by f.report_instance_id, f.subject_id
    ),
    failed as (
        select case when b.subject_id is not null then 'failed_baseline_only' else 'failed_candidate_only' end,
               coalesce(b.subject_id, c.subject_id), null::text, null::text, null::text, null::text,
               null::text, null::text, coalesce(b.message, c.message),
               null::double precision, null::double precision, null::text, null::text,
               null::double precision, null::double precision,
               0::bigint, 0::bigint,
               (b.subject_id is not null)::int::bigint,
               (c.subject_id is not null)::int::bigint
        from (select * from failures where report_instance_id = p_baseline_id) b
        full join (select * from failures where report_instance_id = p_candidate_id) c
          on c.subject_id = b.subject_id
        where b.subject_id is null or c.subject_id is null
    )
    select * from (
        select * from by_key
        union all select * from by_group
        union all select * from one_run
        union all select * from one_family
        union all select * from failed
    ) answer
    order by 1, abs(answer.change) desc nulls last, 2, 4, 5, 6, 7, 8, 9;
end;
$$ language plpgsql stable set search_path = public, pg_temp;

comment on function ores_reporting_compare_runs_fn(uuid, uuid, uuid, text, double precision, boolean) is
'The comparison of two runs at the trade, book, counterparty or measure level: the
keys that moved and the count that did not, the keys in one run only, the families
one run stores alone and the trades that failed in one run only.';

revoke execute on function ores_reporting_compare_runs_fn(uuid, uuid, uuid, text, double precision, boolean) from public;
grant execute on function ores_reporting_compare_runs_fn(uuid, uuid, uuid, text, double precision, boolean)
    to :reporting_service_user;
grant execute on function ores_reporting_compare_runs_fn(uuid, uuid, uuid, text, double precision, boolean)
    to :rw_role;

/**
 * The inputs in which two runs differ.
 *
 * Two runs are comparable as a diff when they read one data body: an empty
 * answer means they did. The cuts are compared first: both runs priced from no
 * cut, or from cuts that share the references of their data parts, as a cut and
 * its retake under another engine do. The input bundles are compared next: each
 * trade must be read at one version by both runs, and each series read by both.
 * A run whose bundle did not record its series cannot show that it read the
 * same ones, so the answer says so rather than assume it.
 */
create or replace function ores_reporting_compare_run_inputs_fn(
    p_tenant_id    uuid,
    p_baseline_id  uuid,
    p_candidate_id uuid
)
returns table (
    input     text,
    subject   text,
    baseline  text,
    candidate text
) as $$
    with
    runs as (
        select
            (select i.cut_id from ores_reporting_report_instances_tbl i
             where i.tenant_id = p_tenant_id and i.id = p_baseline_id
               and i.valid_to = ores_utility_infinity_timestamp_fn()) as baseline_cut,
            (select i.cut_id from ores_reporting_report_instances_tbl i
             where i.tenant_id = p_tenant_id and i.id = p_candidate_id
               and i.valid_to = ores_utility_infinity_timestamp_fn()) as candidate_cut
    ),
    cut_parts as (
        select x.part, x.baseline, x.candidate
        from runs r
        left join ores_reporting_cuts_tbl b
          on b.tenant_id = p_tenant_id and b.id = r.baseline_cut
         and b.valid_to = ores_utility_infinity_timestamp_fn()
        left join ores_reporting_cuts_tbl c
          on c.tenant_id = p_tenant_id and c.id = r.candidate_cut
         and c.valid_to = ores_utility_infinity_timestamp_fn()
        cross join lateral (values
            ('market_data_snapshot', b.market_data_snapshot_id::text, c.market_data_snapshot_id::text),
            ('deal_population', b.deal_population_id::text, c.deal_population_id::text),
            ('reference_data_version', b.reference_data_version, c.reference_data_version)
        ) as x(part, baseline, candidate)
        where r.baseline_cut is not null and r.candidate_cut is not null
          and r.baseline_cut <> r.candidate_cut
          and x.baseline is distinct from x.candidate
    ),
    bundles as (
        select b.trade_versions as baseline_trades, c.trade_versions as candidate_trades,
               b.series_ids as baseline_series, c.series_ids as candidate_series,
               b.id is not null as baseline_bundle, c.id is not null as candidate_bundle
        from (select 1) one
        left join lateral (
            select u.id, u.trade_versions, u.series_ids
            from ores_reporting_report_input_bundles_tbl u
            where u.tenant_id = p_tenant_id and u.report_instance_id = p_baseline_id
            order by u.created_at desc limit 1
        ) b on true
        left join lateral (
            select u.id, u.trade_versions, u.series_ids
            from ores_reporting_report_input_bundles_tbl u
            where u.tenant_id = p_tenant_id and u.report_instance_id = p_candidate_id
            order by u.created_at desc limit 1
        ) c on true
    ),
    baseline_trades as (
        select t.key, t.value from bundles u, jsonb_each_text(coalesce(u.baseline_trades, '{}'::jsonb)) t
    ),
    candidate_trades as (
        select t.key, t.value from bundles u, jsonb_each_text(coalesce(u.candidate_trades, '{}'::jsonb)) t
    ),
    baseline_series as (
        select s.id from bundles u, jsonb_array_elements_text(coalesce(u.baseline_series, '[]'::jsonb)) as s(id)
    ),
    candidate_series as (
        select s.id from bundles u, jsonb_array_elements_text(coalesce(u.candidate_series, '[]'::jsonb)) as s(id)
    )
    select 'cut', 'cut', r.baseline_cut::text, r.candidate_cut::text
    from runs r
    where (r.baseline_cut is null) <> (r.candidate_cut is null)
    union all
    select 'cut', p.part, p.baseline, p.candidate from cut_parts p
    union all
    select 'bundle', 'input bundle',
           case when u.baseline_bundle then 'recorded' end,
           case when u.candidate_bundle then 'recorded' end
    from bundles u
    where not (u.baseline_bundle and u.candidate_bundle)
    union all
    select 'trade', coalesce(b.key, c.key), b.value, c.value
    from baseline_trades b
    full join candidate_trades c on c.key = b.key
    cross join bundles u
    where u.baseline_bundle and u.candidate_bundle
      and b.value is distinct from c.value
    union all
    select 'series', 'series identities',
           case when u.baseline_series is null then 'not recorded' else 'recorded' end,
           case when u.candidate_series is null then 'not recorded' else 'recorded' end
    from bundles u
    where u.baseline_bundle and u.candidate_bundle
      and (u.baseline_series is null or u.candidate_series is null)
    union all
    select 'series', coalesce(b.id, c.id),
           case when b.id is not null then 'read' end,
           case when c.id is not null then 'read' end
    from baseline_series b
    full join candidate_series c on c.id = b.id
    cross join bundles u
    where u.baseline_series is not null and u.candidate_series is not null
      and (b.id is null or c.id is null)
    order by 1, 2;
$$ language sql stable set search_path = public, pg_temp;

comment on function ores_reporting_compare_run_inputs_fn(uuid, uuid, uuid) is
'Each input in which two runs differ: the cut, a part of the cut''s data body, a trade
read at two versions or by one run only, a series read by one run only, or a bundle
that did not record what it read. An empty answer means the runs read one data body.';

revoke execute on function ores_reporting_compare_run_inputs_fn(uuid, uuid, uuid) from public;
grant execute on function ores_reporting_compare_run_inputs_fn(uuid, uuid, uuid)
    to :reporting_service_user;
grant execute on function ores_reporting_compare_run_inputs_fn(uuid, uuid, uuid)
    to :rw_role;

/**
 * Each difference two runs show at the trade level, sorted against the changes
 * the candidate's engine is expected to make, and each expected change the
 * comparison did not find.
 *
 * A difference is a key only the candidate holds (new), only the baseline holds
 * (removed), or both hold with a change above the tolerance (moved); a text that
 * changed is moved. The runtimes and the pricing statistics state how a run
 * executed and not what it computed, so they are not differences an engine is
 * expected to make. A key's trade type is the one its trade's npv_report row
 * names, the candidate's first. The expected changes arrive as a JSON array the
 * caller read from the candidate's app version, so this function reads no
 * table of another component. An expected change explains a difference of its
 * kind whose family, measure and trade type it names or leaves empty. An expected
 * move that states a tolerance explains only a move no larger than it, so a move
 * beyond the release's statement is unexpected; the tolerance bounds moves only.
 * Of the changes that explain one difference, the one naming the most selectors
 * is reported. An expected change that explains no difference is reported as
 * expected but missing.
 */
create or replace function ores_reporting_classify_run_differences_fn(
    p_tenant_id uuid,
    p_baseline_id uuid,
    p_candidate_id uuid,
    p_tolerance double precision,
    p_expected jsonb
)
returns table (
    class_code text,
    expected_change_id text,
    difference text,
    family text,
    measure text,
    trade_type text,
    subject_id text,
    currency text,
    scenario text,
    factor text,
    detail text,
    baseline_value double precision,
    candidate_value double precision,
    change double precision,
    description text
)
as $$
    with k as (
        select * from ores_reporting_compare_run_keys_fn(p_tenant_id, p_baseline_id, p_candidate_id)
    ),
    trade_types as (
        select distinct on (m.subject_id) m.subject_id,
               m.qualifiers::jsonb ->> 'TradeType' as trade_type
        from ores_reporting_report_metrics_tbl m
        where m.tenant_id = p_tenant_id
          and m.report_instance_id in (p_baseline_id, p_candidate_id)
          and m.valid_to = ores_utility_infinity_timestamp_fn()
          and m.family = 'npv_report'
          and m.subject_type = 'trade'
          and m.qualifiers::jsonb ? 'TradeType'
        order by m.subject_id, (m.report_instance_id = p_candidate_id) desc
    ),
    diffs as (
        select d.* from (
            select case
                       when k.baseline_value is null and k.baseline_text is null then 'new'
                       when k.candidate_value is null and k.candidate_text is null then 'removed'
                       when k.baseline_value is not null and k.candidate_value is not null then
                           case when abs(k.candidate_value - k.baseline_value)
                                     > greatest(coalesce(p_tolerance, 0), 0)
                                then 'moved' end
                       when k.baseline_text is distinct from k.candidate_text then 'moved'
                   end as difference,
                   k.family, k.measure, coalesce(t.trade_type, '') as trade_type,
                   k.subject_id, coalesce(k.currency, '') as currency,
                   coalesce(k.scenario, '') as scenario, coalesce(k.factor, '') as factor,
                   coalesce(k.detail, '') as detail,
                   k.baseline_value, k.candidate_value,
                   k.candidate_value - k.baseline_value as change
            from k
            left join trade_types t
                on k.subject_type = 'trade' and t.subject_id = k.subject_id
            where k.family not in ('runtimes', 'pricing_stats')
        ) d
        where d.difference is not null
    ),
    expected as (
        select e ->> 'id' as id,
               nullif(e ->> 'family', '') as family,
               nullif(e ->> 'measure', '') as measure,
               nullif(e ->> 'trade_type', '') as trade_type,
               e ->> 'change_kind' as change_kind,
               (e ->> 'tolerance')::double precision as tolerance,
               coalesce(e ->> 'description', '') as description
        from jsonb_array_elements(coalesce(p_expected, '[]'::jsonb)) e
    ),
    matched as (
        select d.*, x.id as expected_id, x.description as expected_description
        from diffs d
        left join lateral (
            select x.id, x.description
            from expected x
            where x.change_kind = d.difference
              and (x.family is null or x.family = d.family)
              and (x.measure is null or x.measure = d.measure)
              and (x.trade_type is null or x.trade_type = d.trade_type)
              and (x.tolerance is null or d.difference <> 'moved' or d.change is null
                   or abs(d.change) <= x.tolerance)
            order by (x.family is not null)::int + (x.measure is not null)::int
                     + (x.trade_type is not null)::int desc, x.id
            limit 1
        ) x on true
    )
    select case when m.expected_id is null then 'unexpected' else 'expected' end,
           m.expected_id, m.difference, m.family, m.measure, m.trade_type, m.subject_id,
           m.currency, m.scenario, m.factor, m.detail, m.baseline_value, m.candidate_value,
           m.change, coalesce(m.expected_description, '')
    from matched m
    union all
    select 'expected_missing', x.id, x.change_kind, coalesce(x.family, ''),
           coalesce(x.measure, ''), coalesce(x.trade_type, ''), '', '', '', '', '',
           null::double precision, null::double precision, null::double precision,
           x.description
    from expected x
    where not exists (
        select 1 from diffs d
        where x.change_kind = d.difference
          and (x.family is null or x.family = d.family)
          and (x.measure is null or x.measure = d.measure)
          and (x.trade_type is null or x.trade_type = d.trade_type)
          and (x.tolerance is null or d.difference <> 'moved' or d.change is null
               or abs(d.change) <= x.tolerance)
    )
    order by 1, 3, 4, 5, 7;
$$ language sql stable set search_path = public, pg_temp;

comment on function ores_reporting_classify_run_differences_fn(uuid, uuid, uuid, double precision, jsonb) is
'Each trade-level difference of two runs, sorted into expected or unexpected against the
expected changes the caller passes as JSON, and each expected change found by no
difference, as expected_missing.';

revoke execute on function ores_reporting_classify_run_differences_fn(uuid, uuid, uuid, double precision, jsonb) from public;
grant execute on function ores_reporting_classify_run_differences_fn(uuid, uuid, uuid, double precision, jsonb)
    to :reporting_service_user;
grant execute on function ores_reporting_classify_run_differences_fn(uuid, uuid, uuid, double precision, jsonb)
    to :rw_role;
