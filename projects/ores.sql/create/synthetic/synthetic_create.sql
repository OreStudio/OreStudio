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

-- The provider catalogue before the collections that name a provider.
\ir ./synthetic_market_data_providers_create.sql
\ir ./synthetic_market_data_providers_notify_trigger_create.sql
\ir ./synthetic_folders_create.sql
\ir ./synthetic_folders_notify_trigger_create.sql
\ir ./synthetic_market_data_generation_configs_create.sql
\ir ./synthetic_market_data_generation_configs_notify_trigger_create.sql
\ir ./synthetic_fx_spot_generation_configs_create.sql
\ir ./synthetic_fx_spot_generation_configs_notify_trigger_create.sql
\ir ./synthetic_gmm_components_create.sql
\ir ./synthetic_gmm_components_notify_trigger_create.sql
\ir ./synthetic_fx_spot_fixing_items_create.sql
\ir ./synthetic_fx_spot_fixing_items_notify_trigger_create.sql
\ir ./synthetic_calibration_fallbacks_create.sql
\ir ./synthetic_calibration_fallbacks_notify_trigger_create.sql
\ir ./synthetic_calibration_policies_create.sql
\ir ./synthetic_calibration_policies_notify_trigger_create.sql
\ir ./synthetic_calibration_provider_orders_create.sql
\ir ./synthetic_calibration_provider_orders_notify_trigger_create.sql
\ir ./synthetic_variance_calibration_inputs_create.sql
\ir ./synthetic_variance_calibration_inputs_notify_trigger_create.sql
\ir ./synthetic_variance_calibration_input_points_create.sql
\ir ./synthetic_variance_calibration_input_points_notify_trigger_create.sql
\ir ./synthetic_variance_calibrations_create.sql
\ir ./synthetic_variance_calibrations_notify_trigger_create.sql
\ir ./synthetic_vol_contributors_create.sql
\ir ./synthetic_vol_contributors_notify_trigger_create.sql
\ir ./synthetic_fx_vol_surface_feeds_create.sql
\ir ./synthetic_fx_vol_surface_feeds_notify_trigger_create.sql
\ir ./synthetic_fx_vol_surface_feed_expiries_create.sql
\ir ./synthetic_fx_vol_surface_feed_expiries_notify_trigger_create.sql
\ir ./synthetic_fx_vol_views_create.sql
\ir ./synthetic_fx_vol_views_notify_trigger_create.sql
\ir ./synthetic_cap_floor_vol_surface_feeds_create.sql
\ir ./synthetic_cap_floor_vol_surface_feeds_notify_trigger_create.sql
\ir ./synthetic_cap_floor_vol_views_create.sql
\ir ./synthetic_cap_floor_vol_views_notify_trigger_create.sql
\ir ./synthetic_swaption_vol_surface_feeds_create.sql
\ir ./synthetic_swaption_vol_surface_feeds_notify_trigger_create.sql
\ir ./synthetic_swaption_vol_views_create.sql
\ir ./synthetic_swaption_vol_views_notify_trigger_create.sql
\ir ./synthetic_stopped_feed_nodes_create.sql
\ir ./synthetic_stopped_feed_nodes_notify_trigger_create.sql

-- IR curve generation: yield_curve_process_types and ir_curve_index_families
-- before the config that validates against them; parameter definitions after the process types
-- they belong to; config before the parameter values that reference it
-- (and before the template entries); the hand-written process-type
-- cross-check trigger after both the definitions and the configs it joins.
\ir ./synthetic_yield_curve_process_types_create.sql
\ir ./synthetic_yield_curve_process_types_notify_trigger_create.sql
\ir ./synthetic_ir_curve_index_families_create.sql
\ir ./synthetic_ir_curve_index_families_notify_trigger_create.sql
\ir ./synthetic_ir_curve_index_family_tenor_validate_fn_create.sql
\ir ./synthetic_yield_curve_process_parameter_definitions_create.sql
\ir ./synthetic_yield_curve_process_parameter_definitions_notify_trigger_create.sql
\ir ./synthetic_ir_curve_generation_configs_create.sql
\ir ./synthetic_ir_curve_generation_configs_notify_trigger_create.sql
\ir ./synthetic_ir_curve_generation_config_process_parameter_values_create.sql
\ir ./synthetic_ir_curve_generation_config_process_parameter_values_notify_trigger_create.sql
\ir ./synthetic_ir_curve_generation_config_process_parameter_values_process_type_validate_trg_create.sql
\ir ./synthetic_ir_curve_template_entries_create.sql
\ir ./synthetic_ir_curve_template_entries_notify_trigger_create.sql

-- Trade generation: the config before the scope lists that reference it.
\ir ./synthetic_trade_generation_configs_create.sql
\ir ./synthetic_trade_generation_configs_notify_trigger_create.sql
\ir ./synthetic_trade_generation_books_create.sql
\ir ./synthetic_trade_generation_books_notify_trigger_create.sql
\ir ./synthetic_trade_generation_counterparties_create.sql
\ir ./synthetic_trade_generation_counterparties_notify_trigger_create.sql
\ir ./synthetic_trade_generation_trade_types_create.sql
\ir ./synthetic_trade_generation_trade_types_notify_trigger_create.sql

-- Feed placement
\ir ./synthetic_feed_placement_create.sql

-- Publish-from-DQ
\ir ./synthetic_feed_names_create.sql
\ir ./synthetic_publish_from_dq_create.sql

-- The latent market as time series, and the names and coordinates their rows use
\ir ./synthetic_latent_names_create.sql
\ir ./synthetic_latent_coords_create.sql
\ir ./synthetic_latent_values_create.sql
\ir ./synthetic_latent_grades_create.sql
\ir ./synthetic_latent_faults_create.sql
\ir ./synthetic_latent_views_create.sql
