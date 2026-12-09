-- psql -v tenant=<acme tenant id> -f inv28.sql
with recent as (
  select i.id, s.name from ores_reporting_report_instances_tbl i
  left join ores_dq_fsm_states_tbl s on s.id = i.fsm_state_id
  where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
    and i.id in ('9efe7ff7-f601-4cf5-9ecb-855ef8225fc0','f56ab553-bb51-4c7c-be1a-9c4e4477a33c','b55d1d10-1004-43a5-90a6-55bd1070db57','40618608-339f-400f-9f58-f7b8195e1470','5e729f71-1dfd-41a4-93db-06396f418b22','3d4108e6-2e66-4b7c-8044-2dc791e0c7ad','99b3ee97-64d1-4f50-ae7f-135f08148386','e77e83c9-57d2-4e4a-b919-ec5d7e0e27a4','a51eb95b-0df0-412b-b150-d79cccc8fd2c','35f2ff65-74db-4aea-8ad8-37973afced06','d0714cfc-eb97-4a9b-bc57-eeec44eef7b6','78b2ab80-31f0-4a78-b2c6-c7a2bdcd7562','55f8433b-9ef8-41f7-a488-285175abaaff','5333e923-3241-4dad-92d4-7a25c4a9926e','9a370fa5-64df-415f-a078-a05b65a709c3','32711f16-4efa-4082-9f28-e0ea774f904f','8c46dc72-34ee-4cd6-8697-a7801043d9cc','154150c4-e01a-4cc5-a2b3-078e3a1dc74f','709e05f6-be25-4b28-b6d5-cb4a5bf29047','567fff9d-0148-49d1-a441-211a544cf6c4','3d741f7c-fc29-41a3-8a30-af4300ec3b34','1d965674-26aa-4dc0-a598-a38d1347a4a6','630b3030-6b7e-4769-8d59-5806b44773b2','efa582af-84a9-412e-a8f3-97b5e0349c81','a40247d5-4bda-48cb-a666-bf0a1c73a80c','292d4b06-f9a1-41ab-9e6e-7fb2b7712795','cd59829b-c5ba-4511-aa50-cdba0ee546e1')
)
select 'state', name, count(*) from recent group by 2;
with recent as (
  select i.id from ores_reporting_report_instances_tbl i
  where i.tenant_id = :'tenant' and i.valid_to = ores_utility_infinity_timestamp_fn()
    and i.id in ('9efe7ff7-f601-4cf5-9ecb-855ef8225fc0','f56ab553-bb51-4c7c-be1a-9c4e4477a33c','b55d1d10-1004-43a5-90a6-55bd1070db57','40618608-339f-400f-9f58-f7b8195e1470','5e729f71-1dfd-41a4-93db-06396f418b22','3d4108e6-2e66-4b7c-8044-2dc791e0c7ad','99b3ee97-64d1-4f50-ae7f-135f08148386','e77e83c9-57d2-4e4a-b919-ec5d7e0e27a4','a51eb95b-0df0-412b-b150-d79cccc8fd2c','35f2ff65-74db-4aea-8ad8-37973afced06','d0714cfc-eb97-4a9b-bc57-eeec44eef7b6','78b2ab80-31f0-4a78-b2c6-c7a2bdcd7562','55f8433b-9ef8-41f7-a488-285175abaaff','5333e923-3241-4dad-92d4-7a25c4a9926e','9a370fa5-64df-415f-a078-a05b65a709c3','32711f16-4efa-4082-9f28-e0ea774f904f','8c46dc72-34ee-4cd6-8697-a7801043d9cc','154150c4-e01a-4cc5-a2b3-078e3a1dc74f','709e05f6-be25-4b28-b6d5-cb4a5bf29047','567fff9d-0148-49d1-a441-211a544cf6c4','3d741f7c-fc29-41a3-8a30-af4300ec3b34','1d965674-26aa-4dc0-a598-a38d1347a4a6','630b3030-6b7e-4769-8d59-5806b44773b2','efa582af-84a9-412e-a8f3-97b5e0349c81','a40247d5-4bda-48cb-a666-bf0a1c73a80c','292d4b06-f9a1-41ab-9e6e-7fb2b7712795','cd59829b-c5ba-4511-aa50-cdba0ee546e1')
), tr as (
  select id, trade_type from ores_trading_trades_tbl
  where tenant_id = :'tenant' and valid_to = ores_utility_infinity_timestamp_fn()
    and trade_type in ('Swap', 'CrossCurrencySwap', 'ForwardRateAgreement', 'CapFloor', 'Swaption', 'FxForward', 'FxSwap', 'FxAverageForward')
), bad as (
  select distinct e.subject_id from ores_reporting_report_error_events_tbl e
  where e.tenant_id = :'tenant' and e.subject = 'trade' and e.severity = 'error'
    and e.report_instance_id in (select id from recent)
)
select tr.trade_type, count(*), count(bad.subject_id) from tr left join bad on bad.subject_id = tr.id::text
group by 1 order by 1;
