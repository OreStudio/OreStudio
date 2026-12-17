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
 * oresmd URI validation
 *
 * A column that holds an oresmd URI names a market datum by the address the
 * codec writes for it. The grammar is the codec's, not a lookup: an address is
 * well formed when the writer could have produced it, whatever the store holds,
 * so one function serves every column that carries one.
 *
 * What is checked is the shape the writer produces and the reader refuses to
 * depart from: the scheme, an asset class the platform knows, one non-empty
 * path segment naming the subject, a query whose every key carries a value and
 * whose keys do not repeat, a type of quote, series or fixing, and the two keys
 * that type cannot do without. A quote or a series needs its instrument and its
 * quote; a fixing is an index, and needs its index family.
 *
 * A key is a name the codec writes, which is lower case with underscores and
 * may end in a digit: the schema names the two sides of a spread index1 and
 * index2, and the two IMM dates imm1 and imm2, so a rule that refused a digit
 * would refuse four addresses the writer produces.
 *
 * An empty value is admitted, because a column may state a default of empty
 * where no address is known yet, and the checks that refuse an empty address
 * are the columns' own.
 *
 * The per-field requirements a family adds -- a swap's tenor, a surface's
 * expiry and strike -- are the codec's schema and not this function's: they are
 * tested where a row is read, and repeating them here would put a second copy
 * of that schema in the store.
 *
 * The tenant is not consulted, because a grammar is not a lookup. It is taken
 * because a generated insert trigger passes it for every table that holds one,
 * and the tick stream's coordinate table holds no tenant at all: its trigger
 * calls the one-argument form, which is the same grammar.
 */
create or replace function ores_marketdata_validate_oresmd_uri_fn(
    p_tenant_id uuid,
    p_value text
) returns text as $$
declare
    v_assets text[] := array['ir', 'fx', 'credit', 'equity', 'commodity',
                             'inflation', 'security', 'correlation', 'rating',
                             'shape_profile', 'generic'];
    v_asset text;
    v_subject text;
    v_query text;
    v_pair text;
    v_equals int;
    v_key text;
    v_val text;
    v_type text;
    v_keys text[] := '{}';
begin
    if p_value is null or p_value = '' then
        return p_value;
    end if;

    if p_value !~ '^oresmd://[a-z_]+/[^?]+[?]' then
        raise exception 'Invalid oresmd URI: %. An oresmd URI reads oresmd://<asset>/<subject>?<key>=<value> and so on, with the asset one of %.', p_value, array_to_string(v_assets, ', ')
            using errcode = '23514';
    end if;

    v_asset := substring(p_value from '^oresmd://([a-z_]+)/');
    if not (v_asset = any(v_assets)) then
        raise exception 'Invalid oresmd URI: %. The asset class % is not one the codec writes.', p_value, v_asset
            using errcode = '23514';
    end if;

    v_subject := substring(p_value from '^oresmd://[a-z_]+/([^?]+)[?]');
    if v_subject is null or v_subject = '' or position('/' in v_subject) > 0 then
        raise exception 'Invalid oresmd URI: %. The path names one subject, such as the currency, and no more.', p_value
            using errcode = '23514';
    end if;

    v_query := substring(p_value from '[?](.*)$');
    if v_query is null or v_query = '' then
        raise exception 'Invalid oresmd URI: %. The query names the type and the fields of the datum.', p_value
            using errcode = '23514';
    end if;

    foreach v_pair in array string_to_array(v_query, '&') loop
        v_equals := position('=' in v_pair);
        if v_equals < 2 or v_equals = length(v_pair) then
            raise exception 'Invalid oresmd URI: %. The query pair % carries a key and a value.', p_value, v_pair
                using errcode = '23514';
        end if;
        v_key := left(v_pair, v_equals - 1);
        v_val := substr(v_pair, v_equals + 1);
        if v_key !~ '^[a-z_][a-z_0-9]*$' then
            raise exception 'Invalid oresmd URI: %. The key % is not shaped like a field the codec writes: a key is lower case letters and underscores, may carry digits after its first character, and never starts with one.', p_value, v_key
                using errcode = '23514';
        end if;
        if v_val = '' then
            raise exception 'Invalid oresmd URI: %. The key % carries no value.', p_value, v_key
                using errcode = '23514';
        end if;
        if v_key = any(v_keys) then
            raise exception 'Invalid oresmd URI: %. The query repeats %.', p_value, v_key
                using errcode = '23514';
        end if;
        v_keys := v_keys || v_key;
        if v_key = 'type' then
            v_type := v_val;
        end if;
    end loop;

    if v_type is null then
        raise exception 'Invalid oresmd URI: %. The query needs a type.', p_value
            using errcode = '23514';
    end if;

    if v_type = 'fixing' then
        if not ('index' = any(v_keys)) then
            raise exception 'Invalid oresmd URI: %. A fixing is an index, and needs its index family.', p_value
                using errcode = '23514';
        end if;
    elsif v_type = 'quote' or v_type = 'series' then
        if not ('instrument' = any(v_keys)) or not ('quote' = any(v_keys)) then
            raise exception 'Invalid oresmd URI: %. A % needs its instrument and its quote.', p_value, v_type
                using errcode = '23514';
        end if;
    else
        raise exception 'Invalid oresmd URI: %. The type % is not one the codec writes.', p_value, v_type
            using errcode = '23514';
    end if;

    return p_value;
end;
$$ language plpgsql;

create or replace function ores_marketdata_validate_oresmd_uri_fn(
    p_value text
) returns text as $$
begin
    return ores_marketdata_validate_oresmd_uri_fn(null::uuid, p_value);
end;
$$ language plpgsql;
