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

-- Convention term validation, before the tables it guards
\ir ./refdata_convention_terms_validate_drop.sql

-- Curve value guard, before the tables it guards
\ir ./refdata_curve_configuration_columns_validate_drop.sql

-- Instrument leg reference data, moved from ores.trading: drop first,
-- ores.trading.swap_leg (which soft-FKs these by code) already dropped
-- before refdata in the top-level drop order.
\ir ./refdata_leg_types_validate_fn_drop.sql
\ir ./refdata_leg_types_notify_trigger_drop.sql
\ir ./refdata_leg_types_drop.sql
\ir ./refdata_floating_index_types_validate_fn_drop.sql
\ir ./refdata_floating_index_types_notify_trigger_drop.sql
\ir ./refdata_floating_index_types_drop.sql

-- Payment frequency: no dependents yet, drop first.
\ir ./refdata_payment_frequencies_notify_trigger_drop.sql
\ir ./refdata_payment_frequencies_drop.sql

-- Tenor reference data: resolution junction before conventions/tenors it
-- references; tenors and conventions before the code lookups they reference.
\ir ./refdata_tenor_convention_resolutions_notify_trigger_drop.sql
\ir ./refdata_tenor_convention_resolution_drop.sql
\ir ./refdata_tenor_conventions_notify_trigger_drop.sql
\ir ./refdata_tenor_conventions_drop.sql
\ir ./refdata_tenors_notify_trigger_drop.sql
\ir ./refdata_tenors_drop.sql
\ir ./refdata_tenor_resolution_algorithms_notify_trigger_drop.sql
\ir ./refdata_tenor_resolution_algorithms_drop.sql
\ir ./refdata_tenor_schedules_notify_trigger_drop.sql
\ir ./refdata_tenor_schedules_drop.sql
\ir ./refdata_tenor_anchors_notify_trigger_drop.sql
\ir ./refdata_tenor_anchors_drop.sql
\ir ./refdata_tenor_units_notify_trigger_drop.sql
\ir ./refdata_tenor_units_drop.sql
\ir ./refdata_tenor_kinds_notify_trigger_drop.sql
\ir ./refdata_tenor_kinds_drop.sql

-- CRM topology (driver/derived pairs depend on crm_topology_configs; drop first)
\ir ./refdata_crm_driver_pairs_notify_trigger_drop.sql
\ir ./refdata_crm_driver_pairs_drop.sql
\ir ./refdata_crm_enabled_derived_pairs_notify_trigger_drop.sql
\ir ./refdata_crm_enabled_derived_pairs_drop.sql
\ir ./refdata_crm_topology_configs_notify_trigger_drop.sql
\ir ./refdata_crm_topology_configs_drop.sql

-- ORE curve configuration (children first, then the curve, then the
-- sections it references)
\ir ./refdata_curve_quotes_notify_trigger_drop.sql
\ir ./refdata_curve_quotes_drop.sql
\ir ./refdata_curve_segment_conventions_notify_trigger_drop.sql
\ir ./refdata_curve_segment_conventions_drop.sql
\ir ./refdata_curve_segment_pillar_rules_notify_trigger_drop.sql
\ir ./refdata_curve_segment_pillar_rules_drop.sql
\ir ./refdata_curve_segment_projections_notify_trigger_drop.sql
\ir ./refdata_curve_segment_projections_drop.sql
\ir ./refdata_curve_segment_tenor_basis_curves_notify_trigger_drop.sql
\ir ./refdata_curve_segment_tenor_basis_curves_drop.sql
\ir ./refdata_curve_segment_cross_currency_terms_notify_trigger_drop.sql
\ir ./refdata_curve_segment_cross_currency_terms_drop.sql
\ir ./refdata_curve_segment_references_notify_trigger_drop.sql
\ir ./refdata_curve_segment_references_drop.sql
\ir ./refdata_curve_segment_weighted_averages_notify_trigger_drop.sql
\ir ./refdata_curve_segment_weighted_averages_drop.sql
\ir ./refdata_curve_segment_discount_ratios_notify_trigger_drop.sql
\ir ./refdata_curve_segment_discount_ratios_drop.sql
\ir ./refdata_curve_segment_extrapolations_notify_trigger_drop.sql
\ir ./refdata_curve_segment_extrapolations_drop.sql
\ir ./refdata_curve_segment_ibor_fallbacks_notify_trigger_drop.sql
\ir ./refdata_curve_segment_ibor_fallbacks_drop.sql
\ir ./refdata_curve_segment_curves_notify_trigger_drop.sql
\ir ./refdata_curve_segment_curves_drop.sql
\ir ./refdata_curve_segments_notify_trigger_drop.sql
\ir ./refdata_curve_segments_drop.sql
\ir ./refdata_curve_global_reports_notify_trigger_drop.sql
\ir ./refdata_curve_global_reports_drop.sql
\ir ./refdata_bond_future_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_bond_future_volatility_configs_drop.sql
\ir ./refdata_commodity_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_commodity_volatility_configs_drop.sql
\ir ./refdata_equity_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_equity_volatility_configs_drop.sql
\ir ./refdata_cap_floor_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_cap_floor_proxy_configs_notify_trigger_drop.sql
\ir ./refdata_cap_floor_proxy_configs_drop.sql
\ir ./refdata_cap_floor_volatility_configs_drop.sql
\ir ./refdata_swaption_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_swaption_volatility_smiles_notify_trigger_drop.sql
\ir ./refdata_swaption_volatility_smiles_drop.sql
\ir ./refdata_swaption_proxy_configs_notify_trigger_drop.sql
\ir ./refdata_swaption_proxy_configs_drop.sql
\ir ./refdata_swaption_volatility_configs_drop.sql
\ir ./refdata_curve_parametric_smile_parameters_notify_trigger_drop.sql
\ir ./refdata_curve_parametric_smile_parameters_drop.sql
\ir ./refdata_curve_parametric_smiles_notify_trigger_drop.sql
\ir ./refdata_curve_parametric_smiles_drop.sql
\ir ./refdata_inflation_cap_floor_volatility_strikes_notify_trigger_drop.sql
\ir ./refdata_inflation_cap_floor_volatility_strikes_drop.sql
\ir ./refdata_inflation_cap_floor_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_inflation_cap_floor_volatility_configs_drop.sql
\ir ./refdata_curve_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_strike_surfaces_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_strike_surfaces_drop.sql
\ir ./refdata_curve_volatility_proxy_surfaces_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_proxy_surfaces_drop.sql
\ir ./refdata_curve_volatility_moneyness_surfaces_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_moneyness_surfaces_drop.sql
\ir ./refdata_curve_volatility_delta_surfaces_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_delta_surfaces_drop.sql
\ir ./refdata_curve_volatility_curves_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_curves_drop.sql
\ir ./refdata_curve_volatility_constants_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_constants_drop.sql
\ir ./refdata_curve_volatility_smile_parameters_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_smile_parameters_drop.sql
\ir ./refdata_curve_volatility_smiles_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_smiles_drop.sql
\ir ./refdata_curve_volatility_kinds_notify_trigger_drop.sql
\ir ./refdata_curve_volatility_kinds_drop.sql
\ir ./refdata_curve_volatility_configs_drop.sql
\ir ./refdata_cds_volatility_terms_notify_trigger_drop.sql
\ir ./refdata_cds_volatility_terms_drop.sql
\ir ./refdata_cds_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_cds_volatility_configs_drop.sql
\ir ./refdata_curve_correlation_configs_notify_trigger_drop.sql
\ir ./refdata_curve_correlation_configs_drop.sql
\ir ./refdata_base_correlation_configs_notify_trigger_drop.sql
\ir ./refdata_base_correlation_configs_drop.sql
\ir ./refdata_yield_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_yield_volatility_configs_drop.sql
\ir ./refdata_fx_volatility_smiles_notify_trigger_drop.sql
\ir ./refdata_fx_volatility_smiles_drop.sql
\ir ./refdata_fx_volatility_configs_notify_trigger_drop.sql
\ir ./refdata_fx_volatility_configs_drop.sql
\ir ./refdata_curve_report_configurations_notify_trigger_drop.sql
\ir ./refdata_curve_report_configurations_drop.sql
\ir ./refdata_commodity_price_segments_notify_trigger_drop.sql
\ir ./refdata_commodity_price_segments_drop.sql
\ir ./refdata_commodity_curve_interpolations_notify_trigger_drop.sql
\ir ./refdata_commodity_curve_interpolations_drop.sql
\ir ./refdata_commodity_curve_directs_notify_trigger_drop.sql
\ir ./refdata_commodity_curve_directs_drop.sql
\ir ./refdata_commodity_curve_cross_currencies_notify_trigger_drop.sql
\ir ./refdata_commodity_curve_cross_currencies_drop.sql
\ir ./refdata_commodity_curve_bases_notify_trigger_drop.sql
\ir ./refdata_commodity_curve_bases_drop.sql
\ir ./refdata_commodity_curve_configs_notify_trigger_drop.sql
\ir ./refdata_commodity_curve_configs_drop.sql
\ir ./refdata_default_curve_market_terms_notify_trigger_drop.sql
\ir ./refdata_default_curve_market_terms_drop.sql
\ir ./refdata_default_curve_cds_terms_notify_trigger_drop.sql
\ir ./refdata_default_curve_cds_terms_drop.sql
\ir ./refdata_default_curve_benchmarks_notify_trigger_drop.sql
\ir ./refdata_default_curve_benchmarks_drop.sql
\ir ./refdata_default_curve_transition_matrices_notify_trigger_drop.sql
\ir ./refdata_default_curve_transition_matrices_drop.sql
\ir ./refdata_default_curve_yield_reinterpretations_notify_trigger_drop.sql
\ir ./refdata_default_curve_yield_reinterpretations_drop.sql
\ir ./refdata_default_curve_configurations_notify_trigger_drop.sql
\ir ./refdata_default_curve_configurations_drop.sql
\ir ./refdata_default_curve_configs_notify_trigger_drop.sql
\ir ./refdata_default_curve_configs_drop.sql
\ir ./refdata_inflation_seasonality_factors_notify_trigger_drop.sql
\ir ./refdata_inflation_seasonality_factors_drop.sql
\ir ./refdata_inflation_seasonalities_notify_trigger_drop.sql
\ir ./refdata_inflation_seasonalities_drop.sql
\ir ./refdata_inflation_curve_configs_notify_trigger_drop.sql
\ir ./refdata_inflation_curve_configs_drop.sql
\ir ./refdata_equity_curve_configs_notify_trigger_drop.sql
\ir ./refdata_equity_curve_configs_drop.sql
\ir ./refdata_intraday_power_curve_configs_notify_trigger_drop.sql
\ir ./refdata_intraday_power_curve_configs_drop.sql
\ir ./refdata_curve_security_configs_notify_trigger_drop.sql
\ir ./refdata_curve_security_configs_drop.sql
\ir ./refdata_curve_bootstrap_configs_notify_trigger_drop.sql
\ir ./refdata_curve_bootstrap_configs_drop.sql
\ir ./refdata_yield_curve_configs_notify_trigger_drop.sql
\ir ./refdata_yield_curve_configs_drop.sql
\ir ./refdata_curve_definitions_notify_trigger_drop.sql
\ir ./refdata_curve_configuration_columns_notify_trigger_drop.sql
\ir ./refdata_curve_configuration_columns_drop.sql
\ir ./refdata_curve_definitions_drop.sql
\ir ./refdata_curve_configuration_sections_notify_trigger_drop.sql
\ir ./refdata_curve_configuration_sections_drop.sql
\ir ./refdata_curve_configurations_notify_trigger_drop.sql
\ir ./refdata_curve_configurations_drop.sql
\ir ./refdata_curve_configuration_parts_validate_fn_drop.sql
\ir ./refdata_conventions_validate_fn_drop.sql
\ir ./refdata_calendar_names_validate_fn_drop.sql
\ir ./refdata_calendar_code_exists_fn_drop.sql
\ir ./refdata_calendar_names_notify_trigger_drop.sql
\ir ./refdata_calendar_names_drop.sql
\ir ./refdata_day_counters_notify_trigger_drop.sql
\ir ./refdata_day_counters_drop.sql
\ir ./refdata_curve_segment_types_notify_trigger_drop.sql
\ir ./refdata_curve_segment_types_drop.sql
\ir ./refdata_curve_sections_notify_trigger_drop.sql
\ir ./refdata_curve_sections_drop.sql

-- ORE conventions (no dependants, drop first)
\ir ./refdata_cds_conventions_notify_trigger_drop.sql
\ir ./refdata_cds_conventions_drop.sql
\ir ./refdata_overnight_index_conventions_notify_trigger_drop.sql
\ir ./refdata_overnight_index_conventions_drop.sql
\ir ./refdata_ibor_index_convention_fixing_calendars_notify_trigger_drop.sql
\ir ./refdata_ibor_index_convention_fixing_calendars_drop.sql
\ir ./refdata_ibor_index_conventions_notify_trigger_drop.sql
\ir ./refdata_ibor_index_conventions_drop.sql
\ir ./refdata_zero_inflation_index_conventions_notify_trigger_drop.sql
\ir ./refdata_zero_inflation_index_conventions_drop.sql
\ir ./refdata_bma_basis_swap_conventions_notify_trigger_drop.sql
\ir ./refdata_bma_basis_swap_conventions_drop.sql
\ir ./refdata_inflation_swap_conventions_notify_trigger_drop.sql
\ir ./refdata_inflation_swap_conventions_drop.sql
\ir ./refdata_cross_currency_fix_float_fixed_legs_notify_trigger_drop.sql
\ir ./refdata_cross_currency_fix_float_fixed_legs_drop.sql
\ir ./refdata_cross_currency_fix_float_float_legs_notify_trigger_drop.sql
\ir ./refdata_cross_currency_fix_float_float_legs_drop.sql
\ir ./refdata_cross_currency_fix_float_calendars_notify_trigger_drop.sql
\ir ./refdata_cross_currency_fix_float_calendars_drop.sql
\ir ./refdata_cross_currency_fix_float_swap_terms_notify_trigger_drop.sql
\ir ./refdata_cross_currency_fix_float_swap_terms_drop.sql
\ir ./refdata_cms_spread_option_conventions_notify_trigger_drop.sql
\ir ./refdata_cms_spread_option_conventions_drop.sql
\ir ./refdata_commodity_future_averaging_terms_notify_trigger_drop.sql
\ir ./refdata_commodity_future_averaging_terms_drop.sql
\ir ./refdata_commodity_future_contract_terms_notify_trigger_drop.sql
\ir ./refdata_commodity_future_contract_terms_drop.sql
\ir ./refdata_commodity_future_expiry_anchors_notify_trigger_drop.sql
\ir ./refdata_commodity_future_expiry_anchors_drop.sql
\ir ./refdata_commodity_future_off_peak_indexes_notify_trigger_drop.sql
\ir ./refdata_commodity_future_off_peak_indexes_drop.sql
\ir ./refdata_commodity_future_option_expiries_notify_trigger_drop.sql
\ir ./refdata_commodity_future_option_expiries_drop.sql
\ir ./refdata_commodity_forward_conventions_notify_trigger_drop.sql
\ir ./refdata_commodity_forward_conventions_drop.sql
\ir ./refdata_bond_yield_conventions_notify_trigger_drop.sql
\ir ./refdata_bond_yield_conventions_drop.sql
\ir ./refdata_intraday_power_load_conventions_notify_trigger_drop.sql
\ir ./refdata_intraday_power_load_conventions_drop.sql
\ir ./refdata_fra_conventions_notify_trigger_drop.sql
\ir ./refdata_fra_conventions_drop.sql
\ir ./refdata_ois_conventions_notify_trigger_drop.sql
\ir ./refdata_ois_conventions_drop.sql
\ir ./refdata_swap_convention_fixed_calendars_notify_trigger_drop.sql
\ir ./refdata_swap_convention_fixed_calendars_drop.sql
\ir ./refdata_swap_conventions_notify_trigger_drop.sql
\ir ./refdata_swap_conventions_drop.sql
\ir ./refdata_swap_index_conventions_notify_trigger_drop.sql
\ir ./refdata_swap_index_conventions_drop.sql
\ir ./refdata_future_conventions_notify_trigger_drop.sql
\ir ./refdata_future_conventions_drop.sql
\ir ./refdata_fx_option_conventions_notify_trigger_drop.sql
\ir ./refdata_fx_option_conventions_drop.sql
\ir ./refdata_average_ois_conventions_notify_trigger_drop.sql
\ir ./refdata_average_ois_conventions_drop.sql
\ir ./refdata_cross_currency_basis_flat_legs_notify_trigger_drop.sql
\ir ./refdata_cross_currency_basis_flat_legs_drop.sql
\ir ./refdata_cross_currency_basis_spread_legs_notify_trigger_drop.sql
\ir ./refdata_cross_currency_basis_spread_legs_drop.sql
\ir ./refdata_cross_currency_basis_calendars_notify_trigger_drop.sql
\ir ./refdata_cross_currency_basis_calendars_drop.sql
\ir ./refdata_cross_currency_basis_swap_terms_notify_trigger_drop.sql
\ir ./refdata_cross_currency_basis_swap_terms_drop.sql
\ir ./refdata_tenor_basis_two_swap_conventions_notify_trigger_drop.sql
\ir ./refdata_tenor_basis_two_swap_conventions_drop.sql
\ir ./refdata_tenor_basis_swap_pay_receives_notify_trigger_drop.sql
\ir ./refdata_tenor_basis_swap_pay_receives_drop.sql
\ir ./refdata_tenor_basis_swap_long_shorts_notify_trigger_drop.sql
\ir ./refdata_tenor_basis_swap_long_shorts_drop.sql
\ir ./refdata_conventions_notify_trigger_drop.sql
\ir ./refdata_conventions_drop.sql
\ir ./refdata_zero_conventions_notify_trigger_drop.sql
\ir ./refdata_zero_conventions_drop.sql
\ir ./refdata_deposit_conventions_notify_trigger_drop.sql
\ir ./refdata_deposit_conventions_drop.sql

-- Books, portfolios, and business units (drop first, depend on parties and lookup tables)
\ir ./refdata_book_changes_notify_trigger_drop.sql
\ir ./refdata_portfolio_changes_notify_trigger_drop.sql
\ir ./refdata_book_changes_drop.sql
\ir ./refdata_portfolio_changes_drop.sql
\ir ./refdata_counterparty_changes_notify_trigger_drop.sql
\ir ./refdata_counterparty_changes_drop.sql
\ir ./refdata_counterparty_identifier_changes_notify_trigger_drop.sql
\ir ./refdata_counterparty_identifier_changes_drop.sql
\ir ./refdata_party_counterparty_changes_notify_trigger_drop.sql
\ir ./refdata_party_counterparty_changes_drop.sql
\ir ./refdata_books_notify_trigger_drop.sql
\ir ./refdata_books_drop.sql
-- Sandbox members, then sandboxes (before portfolios)
\ir ./refdata_sandbox_members_notify_trigger_drop.sql
\ir ./refdata_sandbox_members_drop.sql
\ir ./refdata_sandboxes_notify_trigger_drop.sql
\ir ./refdata_sandboxes_drop.sql

-- Rights at portfolio nodes (before portfolios)
\ir ./refdata_portfolio_rights_notify_trigger_drop.sql
\ir ./refdata_portfolio_rights_drop.sql
\ir ./refdata_portfolios_notify_trigger_drop.sql
\ir ./refdata_portfolios_drop.sql
\ir ./refdata_business_units_notify_trigger_drop.sql
\ir ./refdata_business_units_drop.sql
\ir ./refdata_business_unit_types_notify_trigger_drop.sql
\ir ./refdata_business_unit_types_drop.sql

-- Eligible collateral, then the CSAs it belongs to (before netting sets)
\ir ./refdata_csa_eligible_currencies_notify_trigger_drop.sql
\ir ./refdata_csa_eligible_currencies_drop.sql
\ir ./refdata_csas_notify_trigger_drop.sql
\ir ./refdata_csas_drop.sql

-- Netting sets, then the agreements they reference (before parties/counterparties)
\ir ./refdata_netting_set_identifiers_notify_trigger_drop.sql
\ir ./refdata_netting_set_identifiers_drop.sql
\ir ./refdata_netting_sets_notify_trigger_drop.sql
\ir ./refdata_netting_sets_drop.sql
\ir ./refdata_credit_limits_notify_trigger_drop.sql
\ir ./refdata_credit_limits_drop.sql
\ir ./refdata_netting_agreements_notify_trigger_drop.sql
\ir ./refdata_netting_agreements_drop.sql

-- Party and counterparty contact information (drop first, depends on parties/counterparties)
\ir ./refdata_counterparty_contact_informations_notify_trigger_drop.sql
\ir ./refdata_counterparty_contact_informations_drop.sql
\ir ./refdata_party_contact_informations_notify_trigger_drop.sql
\ir ./refdata_party_contact_informations_drop.sql

-- Party and counterparty identifiers
\ir ./refdata_counterparty_identifiers_notify_trigger_drop.sql
\ir ./refdata_counterparty_identifiers_drop.sql
\ir ./refdata_party_identifiers_notify_trigger_drop.sql
\ir ./refdata_party_product_type_deal_classes_notify_trigger_drop.sql
\ir ./refdata_party_product_type_deal_classes_drop.sql
\ir ./refdata_party_identifiers_drop.sql

-- Party-currency and party-country visibility junctions (drop before parties)
\ir ./refdata_party_currencies_notify_trigger_drop.sql
\ir ./refdata_party_currencies_drop.sql
\ir ./refdata_party_countries_notify_trigger_drop.sql
\ir ./refdata_party_countries_drop.sql

-- Party-counterparty junction (drop before parties and counterparties)
\ir ./refdata_party_counterparties_notify_trigger_drop.sql
\ir ./refdata_party_counterparties_drop.sql

-- Counterparty business centre junction (drop before counterparties and business centres)
\ir ./refdata_counterparty_business_centres_notify_trigger_drop.sql
\ir ./refdata_counterparty_business_centre_drop.sql

-- Party and counterparty tables
\ir ./refdata_counterparties_notify_trigger_drop.sql
\ir ./refdata_counterparties_drop.sql
\ir ./refdata_parties_notify_trigger_drop.sql
\ir ./refdata_parties_drop.sql

-- Party reference data tables
\ir ./refdata_contact_types_notify_trigger_drop.sql
\ir ./refdata_contact_types_drop.sql
\ir ./refdata_cut_codes_notify_trigger_drop.sql
\ir ./refdata_cut_codes_drop.sql
\ir ./refdata_fixing_sources_notify_trigger_drop.sql
\ir ./refdata_fixing_sources_drop.sql
\ir ./refdata_fixing_source_statuses_notify_trigger_drop.sql
\ir ./refdata_fixing_source_statuses_drop.sql
\ir ./refdata_fixing_source_kinds_notify_trigger_drop.sql
\ir ./refdata_fixing_source_kinds_drop.sql
\ir ./refdata_book_statuses_notify_trigger_drop.sql
\ir ./refdata_book_statuses_drop.sql
\ir ./refdata_regulatory_book_types_notify_trigger_drop.sql
\ir ./refdata_regulatory_book_types_drop.sql
\ir ./refdata_book_purpose_types_notify_trigger_drop.sql
\ir ./refdata_book_purpose_types_drop.sql
\ir ./refdata_valuation_routes_notify_trigger_drop.sql
\ir ./refdata_valuation_routes_drop.sql
\ir ./refdata_ledger_feed_types_notify_trigger_drop.sql
\ir ./refdata_ledger_feed_types_drop.sql
\ir ./refdata_sub_periods_coupon_types_notify_trigger_drop.sql
\ir ./refdata_sub_periods_coupon_types_drop.sql
-- Product family codes: no dependants, so they drop with the lookup set.
\ir ./refdata_product_family_codes_notify_trigger_drop.sql
\ir ./refdata_product_family_codes_drop.sql
-- The approval triggers read the junctions below, so they go first.
\ir ./refdata_product_approvals_drop.sql
\ir ./refdata_business_unit_product_types_notify_trigger_drop.sql
\ir ./refdata_business_unit_product_types_drop.sql

-- A book states the product types it allows, so the junction goes before the book.
\ir ./refdata_book_product_types_notify_trigger_drop.sql
\ir ./refdata_book_product_types_drop.sql
-- A party states the product types it permits, so its junction goes before the
-- party, and before the books that narrow it.
\ir ./refdata_party_product_types_notify_trigger_drop.sql
\ir ./refdata_party_product_types_drop.sql


-- Product catalogue: instrument_codes before the asset_class_codes and
-- curve_roles it references.
\ir ./refdata_instrument_codes_notify_trigger_drop.sql
\ir ./refdata_instrument_codes_drop.sql
\ir ./refdata_curve_roles_notify_trigger_drop.sql
\ir ./refdata_curve_roles_drop.sql
\ir ./refdata_asset_class_codes_notify_trigger_drop.sql
\ir ./refdata_asset_class_codes_drop.sql

-- Derivation kinds, producer kinds and series subclass codes: after
-- marketdata's market_series (which references them via validation
-- function).
\ir ./refdata_series_subclass_codes_notify_trigger_drop.sql
\ir ./refdata_series_subclass_codes_drop.sql
\ir ./refdata_probability_measure_codes_notify_trigger_drop.sql
\ir ./refdata_probability_measure_codes_drop.sql
\ir ./refdata_derivation_method_note_validate_fn_drop.sql
\ir ./refdata_derivation_method_notes_notify_trigger_drop.sql
\ir ./refdata_derivation_method_notes_drop.sql
\ir ./refdata_derivation_kinds_notify_trigger_drop.sql
\ir ./refdata_derivation_kinds_drop.sql
\ir ./refdata_producer_kinds_notify_trigger_drop.sql
\ir ./refdata_source_kinds_notify_trigger_drop.sql
\ir ./refdata_producer_kinds_drop.sql
\ir ./refdata_source_kinds_drop.sql

-- Interest rate volatility surface recipe: the blueprint alone.
\ir ./refdata_ir_vol_surface_blueprints_notify_trigger_drop.sql
\ir ./refdata_ir_vol_surface_blueprints_drop.sql

-- FX volatility surface recipe: sources, then pillars, then the blueprint they FK to.
\ir ./refdata_fx_vol_surface_pillar_sources_notify_trigger_drop.sql
\ir ./refdata_fx_vol_surface_pillar_sources_drop.sql
\ir ./refdata_fx_vol_surface_pillars_notify_trigger_drop.sql
\ir ./refdata_fx_vol_surface_pillars_drop.sql
\ir ./refdata_fx_vol_surface_blueprints_notify_trigger_drop.sql
\ir ./refdata_fx_vol_surface_blueprints_drop.sql
\ir ./refdata_fx_forward_blueprints_notify_trigger_drop.sql
\ir ./refdata_fx_forward_blueprints_drop.sql

-- IR curve bootstrap recipe: pillars before config (which they FK to).
\ir ./refdata_ir_curve_bootstrap_pillars_notify_trigger_drop.sql
\ir ./refdata_ir_curve_bootstrap_pillars_drop.sql
\ir ./refdata_ir_curve_bootstrap_configs_retire_guard_drop.sql
\ir ./refdata_ir_curve_bootstrap_configs_notify_trigger_drop.sql
\ir ./refdata_ir_curve_bootstrap_configs_drop.sql
\ir ./refdata_purpose_types_notify_trigger_drop.sql
\ir ./refdata_purpose_types_drop.sql
\ir ./refdata_party_id_schemes_notify_trigger_drop.sql
\ir ./refdata_party_id_schemes_drop.sql
\ir ./refdata_party_statuses_notify_trigger_drop.sql
\ir ./refdata_party_statuses_drop.sql
\ir ./refdata_party_types_notify_trigger_drop.sql
\ir ./refdata_party_types_drop.sql
\ir ./refdata_party_categories_notify_trigger_drop.sql
\ir ./refdata_party_categories_drop.sql

-- Currency-pair-convention-calendar (advance calendar) junction (depends on
-- currency_pair_conventions and calendars; drop before both)
\ir ./refdata_currency_pair_convention_calendars_notify_trigger_drop.sql
\ir ./refdata_currency_pair_convention_calendar_drop.sql

-- Currency pairs (must drop before currencies, currency_pair_classifications, currency_groups)
\ir ./refdata_currency_pair_conventions_notify_trigger_drop.sql
\ir ./refdata_bundle_import_items_notify_trigger_drop.sql
\ir ./refdata_bundle_import_items_drop.sql
\ir ./refdata_bundle_imports_notify_trigger_drop.sql
\ir ./refdata_bundle_imports_drop.sql
\ir ./refdata_currency_pair_conventions_drop.sql
\ir ./refdata_currency_pairs_notify_trigger_drop.sql
\ir ./refdata_currency_pairs_drop.sql
\ir ./refdata_currency_currency_groups_notify_trigger_drop.sql
\ir ./refdata_currency_currency_groups_drop.sql
\ir ./refdata_currency_groups_notify_trigger_drop.sql
\ir ./refdata_currency_groups_drop.sql
\ir ./refdata_currency_pair_classifications_notify_trigger_drop.sql
\ir ./refdata_currency_pair_classifications_drop.sql

-- Currency-country issuing junction (depends on currencies and countries; drop before both)
\ir ./refdata_currency_countries_notify_trigger_drop.sql
\ir ./refdata_currency_country_drop.sql

-- Currency-calendar junction (depends on currencies and calendars; drop before both)
\ir ./refdata_currency_calendars_notify_trigger_drop.sql
\ir ./refdata_currency_calendar_drop.sql

-- Currencies
\ir ./refdata_currencies_notify_trigger_drop.sql
\ir ./refdata_currencies_drop.sql

-- Lookup tables (must drop after tables that reference them)
\ir ./refdata_business_day_convention_types_notify_trigger_drop.sql
\ir ./refdata_business_day_convention_types_drop.sql
\ir ./refdata_day_count_fraction_types_notify_trigger_drop.sql
\ir ./refdata_day_count_fraction_types_drop.sql
\ir ./refdata_currency_market_tiers_notify_trigger_drop.sql
\ir ./refdata_currency_market_tiers_drop.sql
\ir ./refdata_monetary_natures_notify_trigger_drop.sql
\ir ./refdata_monetary_natures_drop.sql
\ir ./refdata_rounding_types_notify_trigger_drop.sql
\ir ./refdata_rounding_types_drop.sql
\ir ./refdata_convention_kind_terms_notify_trigger_drop.sql
\ir ./refdata_convention_kind_terms_drop.sql
\ir ./refdata_convention_kinds_notify_trigger_drop.sql
\ir ./refdata_convention_kinds_drop.sql

-- Calendar-date materialisation (depends on calendars; drop before it)
\ir ./refdata_calendar_date_drop.sql

-- Calendar rules/exceptions (depend on calendars; drop before it)
\ir ./refdata_calendar_exceptions_notify_trigger_drop.sql
\ir ./refdata_calendar_exceptions_drop.sql
\ir ./refdata_calendar_rules_notify_trigger_drop.sql
\ir ./refdata_calendar_rules_drop.sql

-- Calendar events (depend on calendars and diary_entry_types; drop before both)
\ir ./refdata_calendar_events_notify_trigger_drop.sql
\ir ./refdata_calendar_events_drop.sql

-- Diary entry types (depend on nothing; drop after calendar events)
\ir ./refdata_diary_entry_types_notify_trigger_drop.sql
\ir ./refdata_diary_entry_types_drop.sql

-- Calendars (depends on calendar_types and countries; drop before both)
\ir ./refdata_calendars_notify_trigger_drop.sql
\ir ./refdata_calendars_drop.sql
\ir ./refdata_calendar_types_notify_trigger_drop.sql
\ir ./refdata_calendar_types_drop.sql
\ir ./refdata_commodities_notify_trigger_drop.sql
\ir ./refdata_commodities_drop.sql
\ir ./refdata_equity_underlyings_notify_trigger_drop.sql
\ir ./refdata_equity_underlyings_drop.sql

-- Countries
\ir ./refdata_countries_notify_trigger_drop.sql
\ir ./refdata_countries_drop.sql

-- Entities missing from this teardown list entirely until now (found while
-- fixing rounding_type's missing notify trigger) -- no dependents reference
-- them, safe to drop last.
\ir ./refdata_trading_account_types_notify_trigger_drop.sql
\ir ./refdata_trading_account_types_drop.sql
\ir ./refdata_asset_classes_notify_trigger_drop.sql
\ir ./refdata_asset_classes_drop.sql
\ir ./refdata_asset_measures_notify_trigger_drop.sql
\ir ./refdata_asset_measures_drop.sql
\ir ./refdata_benchmark_rates_notify_trigger_drop.sql
\ir ./refdata_benchmark_rates_drop.sql
\ir ./refdata_business_centres_notify_trigger_drop.sql
\ir ./refdata_business_centres_drop.sql
\ir ./refdata_business_processes_notify_trigger_drop.sql
\ir ./refdata_business_processes_drop.sql
\ir ./refdata_cashflow_types_notify_trigger_drop.sql
\ir ./refdata_cashflow_types_drop.sql
\ir ./refdata_entity_classifications_notify_trigger_drop.sql
\ir ./refdata_entity_classifications_drop.sql
\ir ./refdata_local_jurisdictions_notify_trigger_drop.sql
\ir ./refdata_local_jurisdictions_drop.sql
\ir ./refdata_legal_entities_notify_trigger_drop.sql
\ir ./refdata_legal_entities_drop.sql
\ir ./refdata_party_relationships_notify_trigger_drop.sql
\ir ./refdata_party_relationships_drop.sql
\ir ./refdata_party_roles_notify_trigger_drop.sql
\ir ./refdata_party_roles_drop.sql
\ir ./refdata_person_roles_notify_trigger_drop.sql
\ir ./refdata_person_roles_drop.sql
\ir ./refdata_regulatory_corporate_sectors_notify_trigger_drop.sql
\ir ./refdata_regulatory_corporate_sectors_drop.sql
\ir ./refdata_reporting_regimes_notify_trigger_drop.sql
\ir ./refdata_reporting_regimes_drop.sql
\ir ./refdata_supervisory_bodies_notify_trigger_drop.sql
\ir ./refdata_supervisory_bodies_drop.sql
\ir ./refdata_legal_entities_notify_trigger_drop.sql
\ir ./refdata_legal_entities_drop.sql
