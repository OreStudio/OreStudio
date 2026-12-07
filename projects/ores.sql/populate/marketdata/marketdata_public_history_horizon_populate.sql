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
 * Public History Cache: the horizon each cache states, read from the answers it
 * holds.
 *
 * The horizon divides a cache from its publisher: the official adapter replays
 * the cache's answers for the days up to it and asks the publisher for the days
 * after it. Where the adapter's history starts comes from the store, never from
 * the horizon, so a horizon claims only what the answers cover. It is read from
 * the answers themselves, so the two cannot disagree, and a cache with no answer
 * raises rather than states a horizon nothing behind it serves.
 *
 * This runs after the publishers' answer files, so it reads the rows they have
 * just written rather than the state of an earlier load.
 */

DO $$
DECLARE
    v_code text;
    v_answers bigint;
    v_first date;
    v_last date;
BEGIN
    FOREACH v_code IN ARRAY ARRAY[
        'marketdata.public_history_ecb',
        'marketdata.public_history_imf',
        'marketdata.public_history_boc',
        'marketdata.public_history_tcmb',
        'marketdata.public_history_ustreasury'
    ]
    LOOP
        SELECT count(*), min(a.first_date), max(a.last_date)
        INTO v_answers, v_first, v_last
        FROM ores_dq_cached_answers_artefact_tbl a
        JOIN ores_dq_datasets_tbl d ON d.id = a.dataset_id
        WHERE d.code = v_code
          AND d.valid_to = ores_utility_infinity_timestamp_fn();

        IF coalesce(v_answers, 0) = 0 THEN
            RAISE EXCEPTION
                'The cache dataset ''%'' holds no answer, so it states no horizon. '
                'Load its answer file before this one.', v_code;
        END IF;

        UPDATE ores_dq_datasets_tbl
        SET as_of_date = v_last
        WHERE code = v_code
          AND valid_to = ores_utility_infinity_timestamp_fn();

        RAISE NOTICE 'cache horizon: % holds % answer(s) from % to %, so it states % as of',
            v_code, v_answers, v_first, v_last, v_last;
    END LOOP;
END $$;
