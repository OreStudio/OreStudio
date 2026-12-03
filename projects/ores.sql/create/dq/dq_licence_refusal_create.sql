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
 * Refusal of an install whose licences are not accepted.
 *
 * A dataset names the licences its values come under, and a licence names the
 * authority whose record decides whether it is accepted. This function reads
 * that record and raises before a row is written, naming the licence, its terms
 * page and the code to accept.
 *
 * It holds no acceptance of its own: the authority's record is the only copy,
 * so the two cannot disagree. The authority is dispatched on, so a second
 * subsystem that records acceptance is a case arm here and not a second table.
 */

create or replace function ores_dq_refuse_unaccepted_licences_fn(
    p_dataset_code text
) returns void as $$
declare
    r record;
    v_accepted boolean;
begin
    for r in
        select l.code, l.name, l.terms_url, l.acceptance_authority, l.acceptance_code
        from ores_dq_dataset_licences_tbl dl
        join ores_dq_licences_tbl l
          on l.code = dl.licence_code
         and l.valid_to = ores_utility_infinity_timestamp_fn()
        where dl.dataset_code = p_dataset_code
          and dl.valid_to = ores_utility_infinity_timestamp_fn()
        order by l.code
    loop
        if r.acceptance_authority = 'marketdata' then
            select exists (
                select 1
                from ores_marketdata_providers_tbl p
                where p.tenant_id = ores_utility_system_tenant_id_fn()
                  and p.code = r.acceptance_code
                  and p.valid_to = ores_utility_infinity_timestamp_fn()
                  and p.terms_accepted_digest <> ''
            ) into v_accepted;

            if not v_accepted then
                raise exception
                    'Dataset % carries values under the licence % (%), whose terms are published at % and have not been accepted. Accept them with marketdata::providers:accept_terms for provider %.',
                    p_dataset_code, r.name, r.code, r.terms_url, r.acceptance_code
                    using errcode = 'P0001';
            end if;
        else
            raise exception
                'The licence % names an acceptance authority this build cannot read: %.',
                r.code, r.acceptance_authority
                using errcode = 'P0001';
        end if;
    end loop;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;
