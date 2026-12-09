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
-- The platform's fixing of a day
-- =============================================================================

-- What a publisher stated for an address and a day, found as the fixing-days
-- function finds it: the series by plain equality on the address, the
-- installation's series before any other, and row-level security deciding
-- which fixings the session reads. A fixing of the installation is read only
-- where a party the session sees subscribes to the provider of its series. No
-- row is returned when no fixing the session reads holds the day. The value is
-- read and never written.
create or replace function ores_marketdata_platform_fixing_fn(
    p_oresmd_uri  text,
    p_fixing_date date
)
returns table (
    value     text,
    series_id uuid
) as $$
begin
    return query
    select f.value, s.id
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
-- Each row names the rule that approved its request without a person, or
-- nothing when a person decided it. A fixing a tenant's policy approved is in
-- force and no second person read it, and a reader must be able to tell.
--
-- Each row states the platform's value of its day beside the party's, or null
-- where no fixing the session reads holds the day, so a reader sees whether the
-- party fixed a day the platform did not or stated another value for one it did.
-- Where the value is null because no party the session sees subscribes to a
-- source of the address, platform_reason says not_subscribed; where the source
-- refuses the values from before the subscription started, and the day is one
-- of them, it says before_subscription. The party subscribes or states the day.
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
    withdrawal_state      text,
    platform_value        text,
    auto_approval_code    text,
    platform_reason       text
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
               r.auto_approval_code,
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
           k.withdrawal_state,
           platform.value,
           k.auto_approval_code,
           case when platform.value is null
                then ores_marketdata_fixing_unread_reason_fn(k.oresmd_uri, k.fixing_date)
           end
    from ranked k
    left join lateral (
        select p.value
        from ores_marketdata_platform_fixing_fn(k.oresmd_uri, k.fixing_date) p) platform
      on true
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
-- Where the party has none, the platform's answer is returned, as the function
-- above finds it.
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
    select p.value, 'platform'::text, null::uuid, p.series_id
    from ores_marketdata_platform_fixing_fn(p_oresmd_uri, p_fixing_date) p;
end;
$$ language plpgsql stable;

-- =============================================================================
-- The fixing an approval request is about
-- =============================================================================

-- What a decider reads before answering a request of either party fixing kind.
-- A statement's request is about the fixing it states. A withdrawal's request
-- is about the fixing it asks to take out of force, and carries its own reason
-- and explanation beside that fixing's.
--
-- Each row names the request that was asked about, and then states the fixing
-- as the list states it, column for column and under the list's own names, so
-- request_id is the request that states the fixing. It also states what the
-- day reads for the party now: the value, and whether it is the party's or the
-- platform's. A decider therefore sees what an approval would replace, or what
-- a withdrawal would leave.
--
-- The fixing is read through the list, so its scope is the list's: a session
-- that works in parties is answered for those parties alone, and a request
-- about another party's fixing returns no row.
create or replace function ores_marketdata_party_fixing_subjects_fn(
    p_tenant_id   uuid,
    p_request_ids uuid[]
)
returns table (
    asked_request_id       uuid,
    kind_code              text,
    request_id             uuid,
    party_id               uuid,
    party_name             text,
    oresmd_uri             text,
    fixing_date            date,
    value                  text,
    reason_code            text,
    explanation            text,
    stated_by              text,
    stated_at              timestamp with time zone,
    state                  text,
    authorised_at          timestamp with time zone,
    withdrawal_request_id  uuid,
    withdrawal_state       text,
    platform_value         text,
    auto_approval_code     text,
    platform_reason        text,
    reads_value            text,
    reads_source           text,
    withdrawal_reason_code text,
    withdrawal_explanation text
) as $$
#variable_conflict use_column
begin
    return query
    with asked as (
        select pf.request_id as asked_id,
               'marketdata.party_fixing'::text as kind_code,
               pf.request_id as fixing_request_id,
               pf.party_id, pf.oresmd_uri, pf.fixing_date,
               null::text as withdrawal_reason_code,
               null::text as withdrawal_explanation
        from ores_marketdata_party_fixings_tbl pf
        where pf.tenant_id = p_tenant_id
          and pf.request_id = any(p_request_ids)
          and pf.valid_to = ores_utility_infinity_timestamp_fn()
        union all
        select pw.request_id,
               'marketdata.party_fixing_withdrawal'::text,
               pf.request_id,
               pf.party_id, pf.oresmd_uri, pf.fixing_date,
               pw.reason_code,
               pw.explanation
        from ores_marketdata_party_fixing_withdrawals_tbl pw
        join ores_marketdata_party_fixings_tbl pf
          on pf.tenant_id = pw.tenant_id
         and pf.request_id = pw.fixing_request_id
         and pf.valid_to = ores_utility_infinity_timestamp_fn()
        where pw.tenant_id = p_tenant_id
          and pw.request_id = any(p_request_ids)
          and pw.valid_to = ores_utility_infinity_timestamp_fn()
    )
    select a.asked_id,
           a.kind_code,
           a.fixing_request_id,
           a.party_id,
           coalesce((select pt.full_name
                       from ores_refdata_parties_tbl pt
                      where pt.tenant_id = p_tenant_id
                        and pt.id = a.party_id
                        and pt.valid_to = ores_utility_infinity_timestamp_fn()), ''),
           a.oresmd_uri,
           a.fixing_date,
           l.value,
           l.reason_code,
           l.explanation,
           l.stated_by,
           l.stated_at,
           l.state,
           l.authorised_at,
           l.withdrawal_request_id,
           l.withdrawal_state,
           l.platform_value,
           l.auto_approval_code,
           l.platform_reason,
           now_reads.value,
           now_reads.source,
           a.withdrawal_reason_code,
           a.withdrawal_explanation
    from asked a
    join lateral ores_marketdata_party_fixings_fn(p_tenant_id, a.party_id, a.oresmd_uri,
                                                  a.fixing_date) l
      on l.request_id = a.fixing_request_id
    left join lateral ores_marketdata_party_fixing_fn(p_tenant_id, a.party_id, a.oresmd_uri,
                                                      a.fixing_date) now_reads
      on true
    order by a.asked_id;
end;
$$ language plpgsql stable;
