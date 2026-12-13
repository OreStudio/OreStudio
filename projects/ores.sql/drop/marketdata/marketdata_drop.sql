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

\ir ./marketdata_requirement_coverage_functions_drop.sql
\ir ./marketdata_market_fixings_subscribed_read_drop.sql

-- Drop observations, fixings and the asset-class junction before series
-- (they reference it).
\ir ./marketdata_subscription_intervals_notify_trigger_drop.sql
\ir ./marketdata_subscription_intervals_drop.sql
\ir ./marketdata_demand_intervals_notify_trigger_drop.sql
\ir ./marketdata_demand_intervals_drop.sql
\ir ./marketdata_delivery_counts_notify_trigger_drop.sql
\ir ./marketdata_delivery_counts_drop.sql
\ir ./marketdata_rate_card_components_notify_trigger_drop.sql
\ir ./marketdata_rate_card_components_drop.sql
\ir ./marketdata_composites_notify_trigger_drop.sql
\ir ./marketdata_composites_drop.sql
\ir ./marketdata_composite_inputs_notify_trigger_drop.sql
\ir ./marketdata_composite_inputs_drop.sql
\ir ./marketdata_routes_notify_trigger_drop.sql
\ir ./marketdata_routes_drop.sql
\ir ./marketdata_subscriptions_notify_trigger_drop.sql
\ir ./marketdata_subscriptions_drop.sql
\ir ./marketdata_market_data_mappings_notify_trigger_drop.sql
\ir ./marketdata_market_data_mappings_drop.sql
\ir ./marketdata_market_data_vendor_instruments_notify_trigger_drop.sql
\ir ./marketdata_market_data_vendor_instruments_drop.sql
\ir ./marketdata_feed_scopes_invariants_trigger_drop.sql
\ir ./marketdata_feed_scopes_notify_trigger_drop.sql
\ir ./marketdata_feed_scopes_drop.sql
\ir ./marketdata_feeds_references_validate_trigger_drop.sql
\ir ./marketdata_feeds_notify_trigger_drop.sql
\ir ./marketdata_sessions_settings_validate_trigger_drop.sql
\ir ./marketdata_sessions_notify_trigger_drop.sql
\ir ./marketdata_sessions_drop.sql
\ir ./marketdata_feeds_drop.sql
\ir ./marketdata_providers_notify_trigger_drop.sql
\ir ./marketdata_providers_drop.sql
\ir ./marketdata_suppliers_notify_trigger_drop.sql
\ir ./marketdata_suppliers_drop.sql
\ir ./marketdata_adapters_notify_trigger_drop.sql
\ir ./marketdata_adapters_drop.sql
\ir ./marketdata_surface_resolutions_notify_trigger_drop.sql
\ir ./marketdata_surface_resolutions_drop.sql
\ir ./marketdata_party_fixing_withdrawals_notify_trigger_drop.sql
\ir ./marketdata_party_fixing_withdrawals_drop.sql
\ir ./marketdata_party_fixings_notify_trigger_drop.sql
\ir ./marketdata_party_fixings_drop.sql
\ir ./marketdata_market_fixings_notify_trigger_drop.sql
\ir ./marketdata_market_fixings_drop.sql
\ir ./marketdata_fx_vol_surface_publishes_notify_trigger_drop.sql
\ir ./marketdata_fx_vol_surface_publishes_drop.sql
\ir ./marketdata_ir_curve_candidates_notify_trigger_drop.sql
\ir ./marketdata_ir_curve_candidates_drop.sql
\ir ./marketdata_fx_vol_surface_calibrations_notify_trigger_drop.sql
\ir ./marketdata_fx_vol_surface_calibrations_drop.sql
\ir ./marketdata_ir_vol_surface_calibrations_notify_trigger_drop.sql
\ir ./marketdata_ir_vol_surface_calibrations_drop.sql
\ir ./marketdata_ir_vol_surface_publishes_notify_trigger_drop.sql
\ir ./marketdata_ir_vol_surface_publishes_drop.sql
\ir ./marketdata_fx_forward_publish_spots_notify_trigger_drop.sql
\ir ./marketdata_fx_forward_publish_spots_drop.sql
\ir ./marketdata_fx_forward_publish_points_notify_trigger_drop.sql
\ir ./marketdata_fx_forward_publish_points_drop.sql
\ir ./marketdata_fx_forward_publishes_notify_trigger_drop.sql
\ir ./marketdata_fx_forward_publishes_drop.sql
\ir ./marketdata_curve_publishes_notify_trigger_drop.sql
\ir ./marketdata_curve_publishes_drop.sql
\ir ./marketdata_build_messages_notify_trigger_drop.sql
\ir ./marketdata_build_messages_drop.sql
-- The act every publish row names, dropped after the rows that name it.
\ir ./marketdata_publications_notify_trigger_drop.sql
\ir ./marketdata_publications_drop.sql
\ir ./marketdata_observation_lineages_notify_trigger_drop.sql
\ir ./marketdata_observation_lineages_drop.sql
\ir ./marketdata_tick_coords_drop.sql
\ir ./marketdata_market_input_values_notify_trigger_drop.sql
\ir ./marketdata_market_input_values_drop.sql
\ir ./marketdata_market_calibration_values_notify_trigger_drop.sql
\ir ./marketdata_market_calibration_values_drop.sql
\ir ./marketdata_market_scenario_values_notify_trigger_drop.sql
\ir ./marketdata_market_scenario_values_drop.sql
\ir ./marketdata_ticks_drop.sql
\ir ./marketdata_market_observations_drop.sql
\ir ./marketdata_series_identity_views_drop.sql
\ir ./marketdata_market_series_identity_drop.sql
\ir ./marketdata_series_axis_values_drop.sql
\ir ./marketdata_series_axes_drop.sql
\ir ./marketdata_market_series_asset_class_drop.sql
\ir ./marketdata_market_series_notify_trigger_drop.sql
\ir ./marketdata_market_series_drop.sql
\ir ./marketdata_validate_curve_series_fn_drop.sql
\ir ./marketdata_curve_series_drop.sql
\ir ./marketdata_curve_series_uri_drop.sql
\ir ./marketdata_curve_quote_coverage_drop.sql
\ir ./marketdata_surface_series_drop.sql
\ir ./marketdata_series_classification_rules_notify_trigger_drop.sql
\ir ./marketdata_series_identity_shape_entries_notify_trigger_drop.sql
\ir ./marketdata_series_identity_shapes_notify_trigger_drop.sql
\ir ./marketdata_series_classification_rules_drop.sql
\ir ./marketdata_series_identity_shape_entries_drop.sql
\ir ./marketdata_series_identity_shapes_drop.sql

\ir ./marketdata_claim_bootstrap_output_fn_drop.sql
