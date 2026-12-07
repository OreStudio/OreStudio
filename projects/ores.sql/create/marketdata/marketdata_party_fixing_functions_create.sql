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

-- =============================================================================
-- A party's fixings, each with the state it stands in
-- =============================================================================

-- Every fixing a party stated, with what became of it. This is the one place
-- that says which statement a day reads, and the day's read below asks it, so
-- a list and a day never disagree.
--
-- The state of a row is:
--
--   waiting, held   its request waits on a decider, and the fixing is not in
--                   force;
--   in_force        its request is approved, no approved withdrawal names it,
--                   and it is the statement of its day approved last;
--   overridden      its request is approved and a later statement of the same
--                   day replaced it;
--   out_of_force    its request is approved and an approved withdrawal names
--                   it;
--   any other       the state its request closed in, which the inbox names. A
--                   request its maker took back reads withdrawn, which is why
--                   a fixing a withdrawal ended reads another word.
--
-- "Approved last" is read from the approval's own decision and not from the
-- request's row, because any later write to an approved request moves the
-- row's instant and must not change which statement the day reads.
--
-- A withdrawal that waits changes nothing, and is stated beside the row so a
-- reader sees that one was asked for. An overridden row comes back into force
-- when the statement that replaced it is withdrawn, because the rank is taken
-- over the statements that still stand.
--
-- The fixings table is tenant-scoped, because the person who authorises a
-- fixing holds a tenant function and must read the subject. This read is not:
-- a session that works in parties is answered for those parties alone, so one
-- party's operations do not read another party's value by naming its id. A
-- session bound to no party, a tenant function or a service, reads any party
-- of its tenant.
--
-- The address and the day narrow the list when given, and are how the day's
-- read asks for one subject.
--
-- The body is plpgsql so that it is read when it is called: the inbox's tables
-- are created after this file, and a body read at creation would refuse them.
create or replace function ores_marketdata_party_fixings_fn(
    p_tenant_id   uuid,
    p_party_id    uuid,
    p_oresmd_uri  text default null,
    p_fixing_date date default null
)
returns table (
    request_id            uuid,
    party_id              uuid,
    oresmd_uri            text,
    fixing_date           date,
    value                 text,
    reason_code           text,
    explanation           text,
    stated_by             text,
    stated_at             timestamp with time zone,
    state                 text,
    authorised_at         timestamp with time zone,
    withdrawal_request_id uuid,
    withdrawal_state      text
) as $$
#variable_conflict use_column
begin
    return query
    with stated as (
        select pf.request_id,
               pf.party_id,
               pf.oresmd_uri,
               pf.fixing_date,
               pf.value,
               pf.reason_code,
               pf.explanation,
               pf.modified_by as stated_by,
               r.requested_at as stated_at,
               r.state_code as request_state,
               r.valid_from as request_valid_from,
               (select max(d.decided_at)
                  from ores_inbox_approval_decisions_tbl d
                 where d.tenant_id = r.tenant_id
                   and d.request_id = r.id
                   and d.decision_code = 'approve'
                   and d.valid_to = ores_utility_infinity_timestamp_fn()) as approved_at,
               w.request_id as withdrawal_request_id,
               w.state_code as withdrawal_state
        from ores_marketdata_party_fixings_tbl pf
        join ores_inbox_approval_requests_tbl r
          on r.tenant_id = pf.tenant_id
         and r.id = pf.request_id
         and r.kind_code = 'marketdata.party_fixing'
         and r.valid_to = ores_utility_infinity_timestamp_fn()
        left join lateral (
            select pw.request_id, wr.state_code
            from ores_marketdata_party_fixing_withdrawals_tbl pw
            join ores_inbox_approval_requests_tbl wr
              on wr.tenant_id = pw.tenant_id
             and wr.id = pw.request_id
             and wr.kind_code = 'marketdata.party_fixing_withdrawal'
             and wr.state_code in ('approved', 'waiting', 'held')
             and wr.valid_to = ores_utility_infinity_timestamp_fn()
            where pw.tenant_id = pf.tenant_id
              and pw.fixing_request_id = pf.request_id
              and pw.valid_to = ores_utility_infinity_timestamp_fn()
            order by (wr.state_code = 'approved') desc, wr.requested_at desc, pw.request_id
            limit 1) w on true
        where pf.tenant_id = p_tenant_id
          and pf.party_id = p_party_id
          and (ores_iam_visible_party_ids_fn() is null
               or pf.party_id = any(ores_iam_visible_party_ids_fn()))
          and (p_oresmd_uri is null or pf.oresmd_uri = p_oresmd_uri)
          and (p_fixing_date is null or pf.fixing_date = p_fixing_date)
          and pf.valid_to = ores_utility_infinity_timestamp_fn()
    ),
    ranked as (
        select s.*,
               (s.request_state = 'approved'
                and s.withdrawal_state is distinct from 'approved') as stands,
               row_number() over (
                   partition by s.oresmd_uri, s.fixing_date,
                                (s.request_state = 'approved'
                                 and s.withdrawal_state is distinct from 'approved')
                   order by s.approved_at desc nulls last,
                            s.request_valid_from desc,
                            s.request_id) as standing
        from stated s
    )
    select k.request_id,
           k.party_id,
           k.oresmd_uri,
           k.fixing_date,
           k.value,
           k.reason_code,
           k.explanation,
           k.stated_by,
           k.stated_at,
           case
               when k.request_state <> 'approved' then k.request_state
               when not k.stands then 'out_of_force'
               when k.standing = 1 then 'in_force'
               else 'overridden'
           end,
           k.approved_at,
           k.withdrawal_request_id,
           k.withdrawal_state
    from ranked k
    order by k.fixing_date desc, k.oresmd_uri, k.stated_at desc, k.request_id;
end;
$$ language plpgsql stable;

-- =============================================================================
-- The fixing a party reads for a day: its own where one is in force
-- =============================================================================

-- A day's fixing has two possible answers. The platform's is what a publisher
-- stated, held in the fixings of the series the address names. The party's is
-- what its own operations stated and a second person authorised, held as the
-- detail row of a marketdata.party_fixing approval request.
--
-- The party's answer is the statement the list above calls in force: its
-- request is approved, no approved withdrawal names it, and no later statement
-- of the day replaced it. Nothing is copied on approval, so there is no second
-- row to fall out of step with the request. A fixing that leaves force leaves
-- the day reading what it read before: the party's earlier fixing in force,
-- the platform's value, or nothing.
--
-- Where the party has none, the platform's answer is returned, found as the
-- fixing-days function finds it: the series by plain equality on the address,
-- the installation's series before any other, and row-level security deciding
-- which series the session sees.
--
-- No row is returned when neither holds the day. The platform's fixing is read
-- and never written here.
create or replace function ores_marketdata_party_fixing_fn(
    p_tenant_id   uuid,
    p_party_id    uuid,
    p_oresmd_uri  text,
    p_fixing_date date
)
returns table (
    value      text,
    source     text,
    request_id uuid,
    series_id  uuid
) as $$
begin
    return query
    select l.value, 'party'::text, l.request_id, null::uuid
    from ores_marketdata_party_fixings_fn(p_tenant_id, p_party_id, p_oresmd_uri,
                                          p_fixing_date) l
    where l.state = 'in_force'
    limit 1;

    if found then
        return;
    end if;

    return query
    select f.value, 'platform'::text, null::uuid, s.id
    from ores_marketdata_market_series_tbl s
    join ores_marketdata_market_fixings_tbl f
      on f.tenant_id = s.tenant_id
     and f.party_id = s.party_id
     and f.series_id = s.id
     and f.fixing_date = p_fixing_date
     and f.valid_to = ores_utility_infinity_timestamp_fn()
    where s.oresmd_uri = p_oresmd_uri
      and s.valid_to = ores_utility_infinity_timestamp_fn()
    order by (s.tenant_id = ores_utility_system_tenant_id_fn()) desc,
             s.valid_from desc,
             s.id
    limit 1;
end;
$$ language plpgsql stable;
