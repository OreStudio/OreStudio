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

-- The read of a system fixing through the session's subscriptions.
drop policy if exists market_fixings_tbl_subscribed_read_policy
    on ores_marketdata_market_fixings_tbl;
drop function if exists ores_marketdata_fixing_unread_reason_fn(text, date);
drop function if exists ores_marketdata_fixing_unread_reason_fn(text);
drop function if exists ores_marketdata_readable_series_starts_fn();
drop function if exists ores_marketdata_subscribed_providers_fn();
drop function if exists ores_marketdata_fixing_reads_fn();
drop function if exists ores_marketdata_provider_grants_history_fn(text);
