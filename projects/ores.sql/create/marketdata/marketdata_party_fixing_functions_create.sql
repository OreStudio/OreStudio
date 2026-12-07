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
-- The fixing a party reads for a day: its own where one is in force
-- =============================================================================

-- A day's fixing has two possible answers. The platform's is what a publisher
-- stated, held in the fixings of the series the address names. The party's is
-- what its own operations stated and a second person authorised, held as the
-- detail row of a marketdata.party_fixing approval request.
--
-- The party's answer is in force while its request is approved, and only then.
-- A request that waits, is held, or was withdrawn, refused or expired answers
-- nothing, and so does one whose approval was reversed, because the request
-- then no longer reads approved. Nothing is copied on approval, so there is no
-- second row to fall out of step with the request.
--
-- Where the party has an answer in force it is the one returned, and the source
-- says so. Where a party stated the same day twice, the answer is the request
-- approved last: the later statement overrides the earlier one and both stay
-- readable as requests. "Approved last" is read from the approval's own
-- decision and not from the request's row, because any later write to an
-- approved request moves the row's instant and must not change which statement
-- the day reads.
--
-- An authorised fixing leaves force through a withdrawal of its own kind. A
-- fixing an approved withdrawal names is not answered, and the day then reads
-- what it read before: the party's earlier fixing in force, the platform's
-- value, or nothing.
--
-- The fixings table is tenant-scoped, because the person who authorises a
-- fixing holds a tenant function and must read the subject. The read is not:
-- a session that works in parties is answered for those parties alone, so one
-- party's operations do not read another party's value by naming its id. A
-- session bound to no party, a tenant function or a service, reads any party
-- of its tenant. Where the party has none, the platform's answer is
-- returned, found as the fixing-days function finds it: the series by plain
-- equality on the address, the installation's series before any other, and
-- row-level security deciding which series the session sees.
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
    select pf.value, 'party'::text, pf.request_id, null::uuid
    from ores_marketdata_party_fixings_tbl pf
    join ores_inbox_approval_requests_tbl r
      on r.tenant_id = pf.tenant_id
     and r.id = pf.request_id
     and r.kind_code = 'marketdata.party_fixing'
     and r.state_code = 'approved'
     and r.valid_to = ores_utility_infinity_timestamp_fn()
    where pf.tenant_id = p_tenant_id
      and pf.party_id = p_party_id
      and (ores_iam_visible_party_ids_fn() is null
           or pf.party_id = any(ores_iam_visible_party_ids_fn()))
      and pf.oresmd_uri = p_oresmd_uri
      and pf.fixing_date = p_fixing_date
      and pf.valid_to = ores_utility_infinity_timestamp_fn()
      and not exists (
          select 1
          from ores_marketdata_party_fixing_withdrawals_tbl w
          join ores_inbox_approval_requests_tbl wr
            on wr.tenant_id = w.tenant_id
           and wr.id = w.request_id
           and wr.kind_code = 'marketdata.party_fixing_withdrawal'
           and wr.state_code = 'approved'
           and wr.valid_to = ores_utility_infinity_timestamp_fn()
          where w.tenant_id = pf.tenant_id
            and w.fixing_request_id = pf.request_id
            and w.valid_to = ores_utility_infinity_timestamp_fn())
    order by (select max(d.decided_at)
                from ores_inbox_approval_decisions_tbl d
               where d.tenant_id = r.tenant_id
                 and d.request_id = r.id
                 and d.decision_code = 'approve'
                 and d.valid_to = ores_utility_infinity_timestamp_fn()) desc nulls last,
             r.valid_from desc,
             pf.request_id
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
