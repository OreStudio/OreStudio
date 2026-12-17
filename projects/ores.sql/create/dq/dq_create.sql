/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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

-- Change reasons (must be created first - other tables reference these)
\ir ./dq_change_reason_categories_create.sql
\ir ./dq_change_reason_categories_notify_trigger_create.sql
\ir ./dq_change_reasons_create.sql
\ir ./dq_change_reasons_notify_trigger_create.sql
\ir ./dq_change_reason_functions_create.sql

-- Catalogs and dataset dependencies
\ir ./dq_catalogs_create.sql
\ir ./dq_catalogs_notify_trigger_create.sql
\ir ./dq_dataset_dependency_create.sql

-- Dataset bundles
\ir ./dq_dataset_bundles_create.sql
\ir ./dq_dataset_bundles_notify_trigger_create.sql
\ir ./dq_dataset_bundle_member_create.sql
\ir ./dq_dataset_bundle_members_notify_trigger_create.sql

-- Data domains and subject areas
\ir ./dq_data_domains_create.sql
\ir ./dq_data_domains_notify_trigger_create.sql
\ir ./dq_subject_areas_create.sql
\ir ./dq_subject_areas_notify_trigger_create.sql

-- Coding schemes
\ir ./dq_coding_scheme_authority_types_create.sql
\ir ./dq_coding_scheme_authority_types_notify_trigger_create.sql
\ir ./dq_coding_schemes_create.sql
\ir ./dq_coding_schemes_notify_trigger_create.sql
\ir ./dq_coding_schemes_artefact_create.sql
\ir ./dq_coding_scheme_functions_create.sql

-- Badge system (severities and code domains before definitions, mappings last)
\ir ./dq_badge_severities_create.sql
\ir ./dq_badge_severities_notify_trigger_create.sql
\ir ./dq_badge_severities_artefact_create.sql
\ir ./dq_code_domains_create.sql
\ir ./dq_code_domains_notify_trigger_create.sql
\ir ./dq_code_domains_artefact_create.sql
\ir ./dq_badge_definitions_create.sql
\ir ./dq_badge_definitions_notify_trigger_create.sql
\ir ./dq_badge_definitions_artefact_create.sql
\ir ./dq_badge_mapping_create.sql
\ir ./dq_badge_mappings_notify_trigger_create.sql
\ir ./dq_badge_mappings_artefact_create.sql

-- Dimensions
\ir ./dq_origin_dimensions_create.sql
\ir ./dq_origin_dimensions_notify_trigger_create.sql
\ir ./dq_nature_dimensions_create.sql
\ir ./dq_nature_dimensions_notify_trigger_create.sql
\ir ./dq_treatment_dimensions_create.sql
\ir ./dq_treatment_dimensions_notify_trigger_create.sql

-- Methodologies
\ir ./dq_methodologies_create.sql
\ir ./dq_methodologies_notify_trigger_create.sql

-- Artefact Types (must precede datasets for FK validation)
\ir ./dq_artefact_types_create.sql
\ir ./dq_artefact_types_notify_trigger_create.sql

-- Datasets
\ir ./dq_datasets_create.sql
\ir ./dq_datasets_notify_trigger_create.sql

-- Licences, and the licences each dataset's values come under
\ir ./dq_licences_create.sql
\ir ./dq_licences_notify_trigger_create.sql
\ir ./dq_dataset_licence_create.sql
\ir ./dq_dataset_licences_notify_trigger_create.sql

-- Refusal of an install whose licences are not accepted
\ir ./dq_licence_refusal_create.sql

-- The credits a bundle's values require
\ir ./dq_bundle_credits_create.sql

-- Moving a cache's horizon to a release date

-- Core artefact tables
\ir ./dq_calendar_types_artefact_create.sql
\ir ./dq_payment_frequencies_artefact_create.sql
\ir ./dq_calendars_artefact_create.sql
\ir ./dq_commodities_artefact_create.sql
\ir ./dq_legal_entities_artefact_create.sql
\ir ./dq_equity_underlyings_artefact_create.sql
\ir ./dq_calendar_exceptions_artefact_create.sql
\ir ./dq_calendar_events_artefact_create.sql
\ir ./dq_tenor_schedules_artefact_create.sql
\ir ./dq_currency_calendars_artefact_create.sql
\ir ./dq_currency_countries_artefact_create.sql
\ir ./dq_currency_groups_artefact_create.sql
\ir ./dq_currency_currency_groups_artefact_create.sql
\ir ./dq_currency_pair_convention_calendars_artefact_create.sql
\ir ./dq_countries_artefact_create.sql
\ir ./dq_currencies_artefact_create.sql
\ir ./dq_currency_pairs_artefact_create.sql
\ir ./dq_currency_pair_conventions_artefact_create.sql

-- Instrument convention artefact tables. One per live party-scoped or
-- world-data convention table. They all belong to the single
-- refdata.conventions dataset, so the DQ create order here is arbitrary.
--
-- The atomised convention is the one exception to one-artefact-per-kind: its
-- live shape is the central convention row plus the mutually exclusive parts,
-- and each live table gets its own artefact table. The parts name the central
-- row rather than referencing it, so the order here is arbitrary too.
\ir ./dq_conventions_artefact_create.sql
\ir ./dq_tenor_basis_swap_pay_receives_artefact_create.sql
\ir ./dq_tenor_basis_swap_long_shorts_artefact_create.sql
\ir ./dq_average_ois_conventions_artefact_create.sql
\ir ./dq_bma_basis_swap_conventions_artefact_create.sql
\ir ./dq_bond_yield_conventions_artefact_create.sql
\ir ./dq_cds_conventions_artefact_create.sql
\ir ./dq_cms_spread_option_conventions_artefact_create.sql
\ir ./dq_commodity_forward_conventions_artefact_create.sql
\ir ./dq_commodity_future_averaging_terms_artefact_create.sql
\ir ./dq_commodity_future_contract_terms_artefact_create.sql
\ir ./dq_commodity_future_expiry_anchors_artefact_create.sql
\ir ./dq_commodity_future_off_peak_indexes_artefact_create.sql
\ir ./dq_commodity_future_option_expiries_artefact_create.sql
\ir ./dq_cross_currency_basis_flat_legs_artefact_create.sql
\ir ./dq_cross_currency_basis_spread_legs_artefact_create.sql
\ir ./dq_cross_currency_basis_swap_terms_artefact_create.sql
\ir ./dq_cross_currency_basis_calendars_artefact_create.sql
\ir ./dq_cross_currency_fix_float_fixed_legs_artefact_create.sql
\ir ./dq_cross_currency_fix_float_float_legs_artefact_create.sql
\ir ./dq_cross_currency_fix_float_swap_terms_artefact_create.sql
\ir ./dq_cross_currency_fix_float_calendars_artefact_create.sql
\ir ./dq_deposit_conventions_artefact_create.sql
\ir ./dq_fra_conventions_artefact_create.sql
\ir ./dq_future_conventions_artefact_create.sql
\ir ./dq_fx_option_conventions_artefact_create.sql
\ir ./dq_ibor_index_conventions_artefact_create.sql
\ir ./dq_ibor_index_convention_fixing_calendars_artefact_create.sql
\ir ./dq_inflation_swap_conventions_artefact_create.sql
\ir ./dq_intraday_power_load_conventions_artefact_create.sql
\ir ./dq_ois_conventions_artefact_create.sql
\ir ./dq_overnight_index_conventions_artefact_create.sql
\ir ./dq_swap_conventions_artefact_create.sql
\ir ./dq_swap_convention_fixed_calendars_artefact_create.sql
\ir ./dq_swap_index_conventions_artefact_create.sql
\ir ./dq_tenor_basis_two_swap_conventions_artefact_create.sql
\ir ./dq_zero_conventions_artefact_create.sql
\ir ./dq_zero_inflation_index_conventions_artefact_create.sql
\ir ./dq_images_artefact_create.sql
\ir ./dq_tags_artefact_create.sql
\ir ./dq_image_tags_artefact_create.sql
\ir ./dq_ip2country_artefact_create.sql

-- FPML artefact tables
\ir ./dq_trading_account_types_artefact_create.sql
\ir ./dq_asset_classes_artefact_create.sql
\ir ./dq_asset_measures_artefact_create.sql
\ir ./dq_benchmark_rates_artefact_create.sql
\ir ./dq_business_centres_artefact_create.sql
\ir ./dq_business_processes_artefact_create.sql
\ir ./dq_cashflow_types_artefact_create.sql
\ir ./dq_entity_classifications_artefact_create.sql
\ir ./dq_local_jurisdictions_artefact_create.sql
\ir ./dq_party_relationships_artefact_create.sql
\ir ./dq_party_roles_artefact_create.sql
\ir ./dq_person_roles_artefact_create.sql
\ir ./dq_regulatory_corporate_sectors_artefact_create.sql
\ir ./dq_reporting_regimes_artefact_create.sql
\ir ./dq_supervisory_bodies_artefact_create.sql

-- Test data artefact tables
\ir ./dq_business_units_artefact_create.sql
\ir ./dq_portfolios_artefact_create.sql
\ir ./dq_books_artefact_create.sql
\ir ./dq_book_product_types_artefact_create.sql

-- Generated staff account artefact tables (e.g. Acme Corporation)
\ir ./dq_accounts_artefact_create.sql
\ir ./dq_account_contact_informations_artefact_create.sql

-- Analytics artefact tables
\ir ./dq_report_definitions_artefact_create.sql
\ir ./dq_risk_report_configs_artefact_create.sql
\ir ./dq_engine_settings_artefact_create.sql
\ir ./dq_engine_settings_fixings_artefact_create.sql
\ir ./dq_engine_settings_building_artefact_create.sql
\ir ./dq_engine_settings_execution_artefact_create.sql
\ir ./dq_ore_parameter_value_domains_artefact_create.sql
\ir ./dq_ore_parameters_artefact_create.sql
\ir ./dq_configuration_analytics_artefact_create.sql
\ir ./dq_configuration_analytic_parameters_artefact_create.sql
\ir ./dq_configuration_market_bindings_artefact_create.sql

-- Synthetic market data artefact tables
\ir ./dq_fx_spot_generation_configs_artefact_create.sql
\ir ./dq_market_data_providers_artefact_create.sql
\ir ./dq_gmm_components_artefact_create.sql
\ir ./dq_fx_spot_fixing_items_artefact_create.sql
\ir ./dq_ir_curve_generation_configs_artefact_create.sql
\ir ./dq_fx_vol_surface_feeds_artefact_create.sql
\ir ./dq_fx_vol_surface_feed_expiries_artefact_create.sql
\ir ./dq_vol_contributors_artefact_create.sql
\ir ./dq_fx_vol_views_artefact_create.sql
\ir ./dq_cap_floor_vol_surface_feeds_artefact_create.sql
\ir ./dq_cap_floor_vol_views_artefact_create.sql
\ir ./dq_swaption_vol_surface_feeds_artefact_create.sql
\ir ./dq_swaption_vol_views_artefact_create.sql
\ir ./dq_ir_curve_template_entries_artefact_create.sql

-- Market data artefact tables
\ir ./dq_adapters_artefact_create.sql
\ir ./dq_suppliers_artefact_create.sql
\ir ./dq_market_observations_artefact_create.sql
\ir ./dq_cached_answers_artefact_create.sql
\ir ./dq_crm_topology_configs_artefact_create.sql

-- GLEIF LEI artefact tables
\ir ./dq_lei_entities_artefact_create.sql
\ir ./dq_lei_relationships_artefact_create.sql
\ir ./dq_counterparty_identifiers_artefact_create.sql

-- ORE sample netting artefact tables
\ir ./dq_netting_agreements_artefact_create.sql
\ir ./dq_netting_sets_artefact_create.sql
\ir ./dq_csas_artefact_create.sql
\ir ./dq_netting_set_identifiers_artefact_create.sql

-- Party child artefact tables (an office, the countries and currencies a party works in, the counterparties it may trade with)
\ir ./dq_party_contact_informations_artefact_create.sql
\ir ./dq_party_countries_artefact_create.sql
\ir ./dq_party_currencies_artefact_create.sql
\ir ./dq_party_counterparties_artefact_create.sql

\ir ./dq_lei_bic_artefact_create.sql
\ir ./dq_lei_entities_query_functions_create.sql

-- DQ functions
\ir ./dq_functions_create.sql
\ir ./dq_population_functions_create.sql

-- FPML entity population functions
\ir ./dq_coding_schemes_population_functions_create.sql
\ir ./dq_badge_severities_population_functions_create.sql
\ir ./dq_badge_definitions_population_functions_create.sql
\ir ./dq_code_domains_population_functions_create.sql
\ir ./dq_badge_mappings_population_functions_create.sql

-- Publication
\ir ./dq_publications_create.sql
\ir ./dq_publications_notify_trigger_create.sql
\ir ./dq_bundle_publication_create.sql
\ir ./dq_bootstrap_publish_create.sql
\ir ./dq_publish_configuration_document_create.sql

-- FSM Framework (finite state machine infrastructure, part of DQ metadata layer)
\ir ./dq_fsm_create.sql

-- Script library: staging tables
\ir ./dq_scripts_artefact_create.sql
\ir ./dq_script_variants_artefact_create.sql
\ir ./dq_script_results_artefact_create.sql
\ir ./dq_script_calibrations_artefact_create.sql
\ir ./dq_script_calibration_strikes_artefact_create.sql
\ir ./dq_script_coarsenings_artefact_create.sql
\ir ./dq_script_inputs_artefact_create.sql
\ir ./dq_script_input_codes_artefact_create.sql

-- Report configuration documents: staging tables
\ir ./dq_pricing_model_configs_artefact_create.sql
\ir ./dq_pricing_model_products_artefact_create.sql
\ir ./dq_pricing_model_product_parameters_artefact_create.sql
\ir ./dq_curve_configurations_artefact_create.sql
\ir ./dq_curve_configuration_sections_artefact_create.sql
\ir ./dq_curve_global_reports_artefact_create.sql
\ir ./dq_curve_definitions_artefact_create.sql
\ir ./dq_yield_curve_configs_artefact_create.sql
\ir ./dq_equity_curve_configs_artefact_create.sql
\ir ./dq_default_curve_configs_artefact_create.sql
\ir ./dq_default_curve_configurations_artefact_create.sql
\ir ./dq_default_curve_market_terms_artefact_create.sql
\ir ./dq_default_curve_cds_terms_artefact_create.sql
\ir ./dq_default_curve_benchmarks_artefact_create.sql
\ir ./dq_default_curve_transition_matrices_artefact_create.sql
\ir ./dq_default_curve_yield_reinterpretations_artefact_create.sql
\ir ./dq_inflation_curve_configs_artefact_create.sql
\ir ./dq_inflation_seasonalities_artefact_create.sql
\ir ./dq_inflation_seasonality_factors_artefact_create.sql
\ir ./dq_curve_security_configs_artefact_create.sql
\ir ./dq_intraday_power_curve_configs_artefact_create.sql
\ir ./dq_fx_volatility_configs_artefact_create.sql
\ir ./dq_fx_volatility_smiles_artefact_create.sql
\ir ./dq_fx_vol_surface_blueprints_artefact_create.sql
\ir ./dq_fx_vol_surface_pillars_artefact_create.sql
\ir ./dq_fx_vol_surface_pillar_sources_artefact_create.sql
\ir ./dq_fx_forward_blueprints_artefact_create.sql
\ir ./dq_base_correlation_configs_artefact_create.sql
\ir ./dq_curve_correlation_configs_artefact_create.sql
\ir ./dq_curve_report_configurations_artefact_create.sql
\ir ./dq_cds_volatility_configs_artefact_create.sql
\ir ./dq_cds_volatility_terms_artefact_create.sql
\ir ./dq_curve_volatility_configs_artefact_create.sql
\ir ./dq_inflation_cap_floor_volatility_configs_artefact_create.sql
\ir ./dq_swaption_volatility_configs_artefact_create.sql
\ir ./dq_swaption_volatility_smiles_artefact_create.sql
\ir ./dq_cap_floor_volatility_configs_artefact_create.sql
\ir ./dq_curve_parametric_smiles_artefact_create.sql
\ir ./dq_curve_parametric_smile_parameters_artefact_create.sql
\ir ./dq_equity_volatility_configs_artefact_create.sql
\ir ./dq_commodity_volatility_configs_artefact_create.sql
\ir ./dq_bond_future_volatility_configs_artefact_create.sql
\ir ./dq_curve_bootstrap_configs_artefact_create.sql
\ir ./dq_curve_segments_artefact_create.sql
\ir ./dq_curve_segment_curves_artefact_create.sql
\ir ./dq_curve_segment_conventions_artefact_create.sql
\ir ./dq_curve_segment_pillar_rules_artefact_create.sql
\ir ./dq_curve_segment_projections_artefact_create.sql
\ir ./dq_curve_segment_tenor_basis_curves_artefact_create.sql
\ir ./dq_curve_segment_cross_currency_terms_artefact_create.sql
\ir ./dq_curve_segment_references_artefact_create.sql
\ir ./dq_curve_segment_weighted_averages_artefact_create.sql
\ir ./dq_curve_segment_discount_ratios_artefact_create.sql
\ir ./dq_curve_segment_extrapolations_artefact_create.sql
\ir ./dq_curve_segment_ibor_fallbacks_artefact_create.sql
\ir ./dq_curve_quotes_artefact_create.sql
\ir ./dq_todays_market_configs_artefact_create.sql
\ir ./dq_todays_market_collections_artefact_create.sql
\ir ./dq_todays_market_entries_artefact_create.sql
\ir ./dq_todays_market_configurations_artefact_create.sql
\ir ./dq_todays_market_configuration_bindings_artefact_create.sql
\ir ./dq_report_configurations_artefact_create.sql
\ir ./dq_job_definitions_artefact_create.sql
\ir ./dq_retention_policies_artefact_create.sql
\ir ./dq_retained_stores_artefact_create.sql
