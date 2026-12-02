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
 * An acceptance is agreement to the terms as they stood.
 *
 * The digest a provider stores is a hash of the terms URL, the credit and the
 * storage flag, and the service carries the acceptance columns across an edit
 * so an ordinary write does not lose them. That leaves a row holding an
 * acceptance after its publisher changed the terms, which a reader can only
 * detect by recomputing the hash.
 *
 * This trigger clears the acceptance when any of the three fields changes, so
 * "accepted" is a stored fact and every reader tests for the digest being
 * present rather than recomputing it. The comparison in the C++ reader stays as
 * the second line of defence.
 */

create or replace function ores_marketdata_provider_terms_clear_fn()
returns trigger as $$
declare
    v_terms_url text;
    v_terms_credit text;
    v_allows_storage boolean;
begin
    select p.terms_url, p.terms_credit, p.allows_storage
    into v_terms_url, v_terms_credit, v_allows_storage
    from "ores_marketdata_providers_tbl" p
    where p.tenant_id = new.tenant_id
      and p.code = new.code
      and p.valid_to = ores_utility_infinity_timestamp_fn();

    if found
       and (v_terms_url is distinct from new.terms_url
            or v_terms_credit is distinct from new.terms_credit
            or v_allows_storage is distinct from new.allows_storage) then
        new.terms_accepted_digest := '';
        new.terms_accepted_by := null;
        new.terms_accepted_at := null;
    end if;

    return new;
end;
$$ language plpgsql security definer set search_path = public, pg_temp;

create or replace trigger ores_marketdata_provider_terms_clear_trg
before insert on "ores_marketdata_providers_tbl"
for each row execute function ores_marketdata_provider_terms_clear_fn();
