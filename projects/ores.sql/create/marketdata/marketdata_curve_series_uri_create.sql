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
 * @brief The address of an interest rate curve series.
 *
 * The one statement of a curve series address in SQL: every writer of a curve
 * series, the seeds and the curve publish, names its series through it, so a
 * field a curve's identity gains is stated here and not in each writer. The
 * address names the curve and nothing about its use; a curve's role, funding
 * basis and projected index are read from its blueprint. The datum schema's
 * zero and discount rows are the grammar this spells, and the oresmd codec
 * writes the same address from the same inputs.
 *
 * @param p_currency    the curve's currency.
 * @param p_instrument  discount, or zero.
 * @param p_curve_id    the curve's name.
 * @param p_day_counter the day counter of a zero curve; null for a discount curve.
 */
create or replace function ores_marketdata_curve_series_uri_fn(
    p_currency text,
    p_instrument text,
    p_curve_id text,
    p_day_counter text default null
)
returns text
language plpgsql immutable as $$
declare
    v_uri text;
begin
    if coalesce(p_currency, '') = '' or coalesce(p_curve_id, '') = '' then
        raise exception 'A curve series address needs a currency and a curve id, not % and %.',
            coalesce(p_currency, 'none'), coalesce(p_curve_id, 'none')
            using errcode = '22023';
    end if;
    if p_instrument = 'discount' and p_day_counter is null then
        v_uri := format('oresmd://ir/%s?type=series&instrument=discount&quote=rate&curve_id=%s',
                        p_currency, p_curve_id);
    elsif p_instrument = 'zero' and coalesce(p_day_counter, '') <> '' then
        v_uri := format(
            'oresmd://ir/%s?type=series&instrument=zero&quote=rate&curve_id=%s&day_counter=%s',
            p_currency, p_curve_id, p_day_counter);
    end if;
    -- A value holding a delimiter of the address would write one the
    -- recogniser refuses, so the builder refuses it here instead.
    if v_uri is not null then
        if not ores_marketdata_is_curve_series_uri_fn(v_uri) then
            raise exception 'A curve series address holds an ISO currency and values without &, not %.', v_uri
                using errcode = '22023';
        end if;
        return v_uri;
    end if;
    raise exception 'A curve series is a discount curve without a day counter or a zero curve with one, not % with %.',
        coalesce(p_instrument, 'none'), coalesce(p_day_counter, 'no day counter')
        using errcode = '22023';
end;
$$;

/**
 * @brief Whether an address is one ores_marketdata_curve_series_uri_fn writes.
 *
 * The one test of a curve series address in SQL, so a reader that looks for
 * curve series does not repeat the grammar as a pattern of its own.
 */
create or replace function ores_marketdata_is_curve_series_uri_fn(p_uri text)
returns boolean
language sql immutable as $$
    select coalesce(p_uri ~ ('^oresmd://ir/[A-Z]{3}[?]type=series'
                             '&instrument=(discount&quote=rate&curve_id=[^&]+'
                             '|zero&quote=rate&curve_id=[^&]+&day_counter=[^&]+)$'), false)
$$;
