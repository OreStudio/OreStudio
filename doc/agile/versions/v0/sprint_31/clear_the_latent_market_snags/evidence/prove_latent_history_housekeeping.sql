-- Proves the housekeeping sweep bounds the latent history, and leaves the
-- database as it found it: everything runs in one transaction that rolls back.
-- The sweep applies every due policy, not only this one. Its two actions, a
-- chunk drop and a row delete, are both transactional, so the rollback undoes
-- what it did to every store; an object prefix is expired by another action,
-- which the sweep does not run.
--
-- Run: ./compass.sh sql -- -At -f <this file>
\set ON_ERROR_STOP on
begin;

insert into ores_synthetic_latent_samples_tbl
    (sampled_at, object_name, kind, health, observed_at)
select now() - interval '3 days' + make_interval(mins => i), 'proof.old', 'fx_spot', 'green',
       now() - interval '3 days'
from generate_series(0, 9) as i;

insert into ores_synthetic_latent_samples_tbl
    (sampled_at, object_name, kind, health, observed_at)
select now() - make_interval(mins => i), 'proof.fresh', 'fx_spot', 'green', now()
from generate_series(1, 5) as i;

select 'before', object_name, count(*)
from ores_synthetic_latent_samples_tbl
where object_name like 'proof.%'
group by object_name order by object_name;

select 'old chunks before', count(*)
from timescaledb_information.chunks
where hypertable_name = 'ores_synthetic_latent_samples_tbl'
  and range_end < now() - interval '2 days';

select 'sweep', policy_code, "action", target, removed, outcome
from ores_scheduler_apply_retention_policies_fn()
where policy_code = 'latent_samples_2d';

select 'after', object_name, count(*)
from ores_synthetic_latent_samples_tbl
where object_name like 'proof.%'
group by object_name order by object_name;

select 'old chunks after', count(*)
from timescaledb_information.chunks
where hypertable_name = 'ores_synthetic_latent_samples_tbl'
  and range_end < now() - interval '2 days';

select 'ledger', policy_code, "action", removed, outcome, detail
from ores_scheduler_retention_runs_tbl
where policy_code = 'latent_samples_2d'
  and tenant_id = ores_utility_system_tenant_id_fn()
order by ran_at desc limit 1;

rollback;
