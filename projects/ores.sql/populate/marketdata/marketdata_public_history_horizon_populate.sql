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
 * Public History Cache: the horizon each cache states, read from the rows it
 * holds.
 *
 * The horizon is what an adapter trusts when it decides which days it still
 * has to fetch: it asks the publisher only for the days after it. A horizon is
 * therefore a claim that the database can honour the history up to that date,
 * and a claim nothing checks is how an environment came to state a horizon
 * with the staging rows behind it empty. The values below come from the rows
 * themselves, so the two cannot disagree, and a cache with no rows raises
 * rather than states a horizon it cannot honour.
 *
 * This runs after the publishers' artefact files, so it reads the rows they
 * have just written rather than the state of an earlier load.
 */

DO $$
DECLARE
    v_code text;
    v_rows bigint;
    v_first date;
    v_last date;
BEGIN
    -- The cache holds one dataset per publisher, and the horizon of each is
    -- the last day its own rows reach.
    FOREACH v_code IN ARRAY ARRAY[
        'marketdata.public_history_ecb',
        'marketdata.public_history_imf',
        'marketdata.public_history_boc',
        'marketdata.public_history_tcmb'
    ]
    LOOP
        SELECT count(*), min(a.fixing_date), max(a.fixing_date)
        INTO v_rows, v_first, v_last
        FROM ores_dq_market_fixings_artefact_tbl a
        JOIN ores_dq_datasets_tbl d ON d.id = a.dataset_id
        WHERE d.code = v_code
          AND d.valid_to = ores_utility_infinity_timestamp_fn();

        -- A dataset that names the artefact type but holds no row cannot state
        -- a horizon: an adapter would read it, shorten its window to the day
        -- after it, and the store would be short by the whole history the
        -- cache exists to spare. The load stops here instead, where the cause
        -- is the file that failed to write its rows.
        IF coalesce(v_rows, 0) = 0 THEN
            RAISE EXCEPTION
                'The cache dataset ''%'' holds no fixings row, so it states no horizon. '
                'Load its artefact file before this one: a horizon with no rows behind it '
                'shortens an adapter''s window to the days after it.', v_code;
        END IF;

        UPDATE ores_dq_datasets_tbl
        SET as_of_date = v_last
        WHERE code = v_code
          AND valid_to = ores_utility_infinity_timestamp_fn();

        RAISE NOTICE 'cache horizon: % holds % row(s) from % to %, so it states % as of',
            v_code, v_rows, v_first, v_last, v_last;
    END LOOP;
END $$;
