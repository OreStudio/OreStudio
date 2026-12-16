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

-- Lookup tables (no bitemporal support - static configuration)
\ir ./refdata_business_day_convention_types_create.sql
\ir ./refdata_business_day_convention_types_notify_trigger_create.sql
\ir ./refdata_day_count_fraction_types_create.sql
\ir ./refdata_day_count_fraction_types_notify_trigger_create.sql
\ir ./refdata_rounding_types_create.sql
\ir ./refdata_rounding_types_notify_trigger_create.sql
\ir ./refdata_monetary_natures_create.sql
\ir ./refdata_monetary_natures_notify_trigger_create.sql
\ir ./refdata_currency_market_tiers_create.sql
\ir ./refdata_currency_market_tiers_notify_trigger_create.sql
\ir ./refdata_calendar_types_create.sql
\ir ./refdata_calendar_types_notify_trigger_create.sql
\ir ./refdata_commodities_create.sql
\ir ./refdata_legal_entities_create.sql
\ir ./refdata_equity_underlyings_create.sql
\ir ./refdata_equity_underlyings_notify_trigger_create.sql
\ir ./refdata_commodities_notify_trigger_create.sql
\ir ./refdata_legal_entities_notify_trigger_create.sql

-- Core reference data tables
\ir ./refdata_currencies_create.sql
\ir ./refdata_currencies_notify_trigger_create.sql
\ir ./refdata_currency_pair_classifications_create.sql
\ir ./refdata_currency_pair_classifications_notify_trigger_create.sql
\ir ./refdata_currency_groups_create.sql
\ir ./refdata_currency_groups_notify_trigger_create.sql
\ir ./refdata_currency_currency_group_create.sql
\ir ./refdata_currency_currency_groups_notify_trigger_create.sql
\ir ./refdata_currency_pairs_create.sql
\ir ./refdata_currency_pairs_notify_trigger_create.sql
\ir ./refdata_currency_pair_conventions_create.sql
\ir ./refdata_currency_pair_conventions_notify_trigger_create.sql
\ir ./refdata_countries_create.sql
\ir ./refdata_countries_notify_trigger_create.sql
\ir ./refdata_calendars_create.sql
\ir ./refdata_calendars_notify_trigger_create.sql
\ir ./refdata_calendar_code_exists_fn_create.sql
\ir ./refdata_calendar_rules_create.sql
\ir ./refdata_calendar_rules_notify_trigger_create.sql
\ir ./refdata_calendar_exceptions_create.sql
\ir ./refdata_calendar_exceptions_notify_trigger_create.sql
\ir ./refdata_diary_entry_types_create.sql
\ir ./refdata_diary_entry_types_notify_trigger_create.sql
\ir ./refdata_calendar_events_create.sql
\ir ./refdata_calendar_events_notify_trigger_create.sql

-- Calendar-date materialisation (depends on calendars)
\ir ./refdata_calendar_date_create.sql

-- Currency-country issuing junction
\ir ./refdata_currency_country_create.sql
\ir ./refdata_currency_countries_notify_trigger_create.sql

-- Currency-calendar junction
\ir ./refdata_currency_calendar_create.sql
\ir ./refdata_currency_calendars_notify_trigger_create.sql

-- Currency-pair-convention-calendar (advance calendar) junction
\ir ./refdata_currency_pair_convention_calendar_create.sql
\ir ./refdata_currency_pair_convention_calendars_notify_trigger_create.sql

-- FPML Reference data tables
\ir ./refdata_trading_account_types_create.sql
\ir ./refdata_trading_account_types_notify_trigger_create.sql
\ir ./refdata_asset_classes_create.sql
\ir ./refdata_asset_classes_notify_trigger_create.sql
\ir ./refdata_asset_measures_create.sql
\ir ./refdata_asset_measures_notify_trigger_create.sql
\ir ./refdata_benchmark_rates_create.sql
\ir ./refdata_benchmark_rates_notify_trigger_create.sql
\ir ./refdata_business_centre_functions_create.sql
\ir ./refdata_business_centres_create.sql
\ir ./refdata_business_centres_notify_trigger_create.sql
\ir ./refdata_business_processes_create.sql
\ir ./refdata_business_processes_notify_trigger_create.sql
\ir ./refdata_cashflow_types_create.sql
\ir ./refdata_cashflow_types_notify_trigger_create.sql
\ir ./refdata_entity_classifications_create.sql
\ir ./refdata_entity_classifications_notify_trigger_create.sql
\ir ./refdata_local_jurisdictions_create.sql
\ir ./refdata_local_jurisdictions_notify_trigger_create.sql
\ir ./refdata_party_relationships_create.sql
\ir ./refdata_party_relationships_notify_trigger_create.sql
\ir ./refdata_party_roles_create.sql
\ir ./refdata_party_roles_notify_trigger_create.sql
\ir ./refdata_person_roles_create.sql
\ir ./refdata_person_roles_notify_trigger_create.sql
\ir ./refdata_regulatory_corporate_sectors_create.sql
\ir ./refdata_regulatory_corporate_sectors_notify_trigger_create.sql
\ir ./refdata_reporting_regimes_create.sql
\ir ./refdata_reporting_regimes_notify_trigger_create.sql
\ir ./refdata_supervisory_bodies_create.sql
\ir ./refdata_supervisory_bodies_notify_trigger_create.sql

-- Party reference data tables
\ir ./refdata_party_categories_create.sql
\ir ./refdata_party_categories_notify_trigger_create.sql
\ir ./refdata_party_types_create.sql
\ir ./refdata_party_types_notify_trigger_create.sql
\ir ./refdata_party_statuses_create.sql
\ir ./refdata_party_statuses_notify_trigger_create.sql
\ir ./refdata_party_id_scheme_functions_create.sql
\ir ./refdata_party_id_schemes_create.sql
\ir ./refdata_party_id_schemes_notify_trigger_create.sql
\ir ./refdata_contact_types_create.sql
\ir ./refdata_contact_types_notify_trigger_create.sql
\ir ./refdata_purpose_types_create.sql
\ir ./refdata_purpose_types_notify_trigger_create.sql
\ir ./refdata_book_statuses_create.sql
\ir ./refdata_book_statuses_notify_trigger_create.sql
\ir ./refdata_fixing_source_kinds_create.sql
\ir ./refdata_fixing_source_kinds_notify_trigger_create.sql
\ir ./refdata_fixing_source_statuses_create.sql
\ir ./refdata_fixing_source_statuses_notify_trigger_create.sql
\ir ./refdata_fixing_sources_create.sql
\ir ./refdata_fixing_sources_notify_trigger_create.sql
\ir ./refdata_cut_codes_create.sql
\ir ./refdata_cut_codes_notify_trigger_create.sql
\ir ./refdata_regulatory_book_types_create.sql
\ir ./refdata_regulatory_book_types_notify_trigger_create.sql
\ir ./refdata_book_purpose_types_create.sql
\ir ./refdata_book_purpose_types_notify_trigger_create.sql
\ir ./refdata_ledger_feed_types_create.sql
\ir ./refdata_ledger_feed_types_notify_trigger_create.sql
\ir ./refdata_valuation_routes_create.sql
\ir ./refdata_valuation_routes_notify_trigger_create.sql
\ir ./refdata_sub_periods_coupon_types_create.sql
\ir ./refdata_sub_periods_coupon_types_notify_trigger_create.sql
-- Product family codes: the shapes a product type carries.
\ir ./refdata_product_family_codes_create.sql
\ir ./refdata_product_family_codes_notify_trigger_create.sql


-- Product catalogue: asset_class_codes and curve_roles before instrument_codes (FK).
\ir ./refdata_asset_class_codes_create.sql
\ir ./refdata_asset_class_codes_notify_trigger_create.sql
\ir ./refdata_curve_roles_create.sql
\ir ./refdata_curve_roles_notify_trigger_create.sql
\ir ./refdata_instrument_codes_create.sql
\ir ./refdata_instrument_codes_notify_trigger_create.sql

-- Derivation kinds, producer kinds and series subclass codes: before
-- marketdata's market_series (FK via validation function).
\ir ./refdata_derivation_kinds_create.sql
\ir ./refdata_derivation_method_notes_create.sql
\ir ./refdata_producer_kinds_create.sql
\ir ./refdata_source_kinds_create.sql
\ir ./refdata_producer_kinds_notify_trigger_create.sql
\ir ./refdata_source_kinds_notify_trigger_create.sql
\ir ./refdata_series_subclass_codes_create.sql
\ir ./refdata_series_subclass_codes_notify_trigger_create.sql

-- Probability measure codes: also before marketdata's market_series, whose
-- insert trigger validates every series against them.
\ir ./refdata_probability_measure_codes_create.sql
\ir ./refdata_probability_measure_codes_notify_trigger_create.sql

-- IR curve bootstrap recipe: config before pillars (FK); depends on
-- day_count_fraction_types (validation function) and curve_roles (pillar validation).
\ir ./refdata_ir_curve_bootstrap_configs_create.sql
\ir ./refdata_ir_curve_bootstrap_configs_notify_trigger_create.sql
\ir ./refdata_ir_curve_bootstrap_configs_retire_guard_create.sql
\ir ./refdata_ir_curve_bootstrap_pillars_create.sql
\ir ./refdata_ir_curve_bootstrap_pillars_notify_trigger_create.sql

-- FX volatility surface recipe: blueprint, then pillars, then their sources (FK);
-- depends on currencies (validation function).
\ir ./refdata_fx_vol_surface_blueprints_create.sql
\ir ./refdata_fx_vol_surface_blueprints_notify_trigger_create.sql
\ir ./refdata_fx_vol_surface_pillars_create.sql
\ir ./refdata_fx_vol_surface_pillars_notify_trigger_create.sql
\ir ./refdata_fx_vol_surface_pillar_sources_create.sql
\ir ./refdata_fx_vol_surface_pillar_sources_notify_trigger_create.sql

-- FX forward recipe: the pairs a party holds a forward set of; depends on currencies
-- (validation function).
\ir ./refdata_fx_forward_blueprints_create.sql
\ir ./refdata_fx_forward_blueprints_notify_trigger_create.sql
-- Interest rate volatility surface recipe: the blueprint alone, which depends on
-- currencies (validation function) and on a swaption series the marketdata seed writes.
\ir ./refdata_ir_vol_surface_blueprints_create.sql
\ir ./refdata_ir_vol_surface_blueprints_notify_trigger_create.sql
\ir ./refdata_derivation_kinds_notify_trigger_create.sql
\ir ./refdata_derivation_method_notes_notify_trigger_create.sql
\ir ./refdata_derivation_method_note_validate_fn_create.sql

-- Party and counterparty tables
\ir ./refdata_parties_create.sql
\ir ./refdata_parties_notify_trigger_create.sql
\ir ./refdata_party_functions_create.sql
\ir ./refdata_counterparties_create.sql
\ir ./refdata_counterparties_notify_trigger_create.sql

-- The product approval matrices: the desk's set, the middle level of the chain,
-- loads before the party's because the desk's rows reference a desk.
\ir ./refdata_business_unit_product_type_create.sql
\ir ./refdata_business_unit_product_types_notify_trigger_create.sql
\ir ./refdata_party_product_type_create.sql
\ir ./refdata_party_product_types_notify_trigger_create.sql

-- Party-counterparty visibility junction
\ir ./refdata_party_counterparty_create.sql
\ir ./refdata_party_counterparties_notify_trigger_create.sql

-- Party-currency visibility junction
\ir ./refdata_party_currency_create.sql
\ir ./refdata_party_currencies_notify_trigger_create.sql

-- Party-country visibility junction
\ir ./refdata_party_country_create.sql
\ir ./refdata_party_countries_notify_trigger_create.sql

-- Counterparty-to-centre junction: the centres a counterparty deals through
\ir ./refdata_counterparty_business_centre_create.sql
\ir ./refdata_counterparty_business_centres_notify_trigger_create.sql

-- Party and counterparty identifiers
\ir ./refdata_party_identifiers_create.sql
\ir ./refdata_party_identifiers_notify_trigger_create.sql
\ir ./refdata_party_product_type_deal_classes_create.sql
\ir ./refdata_party_product_type_deal_classes_notify_trigger_create.sql
\ir ./refdata_counterparty_identifiers_create.sql
\ir ./refdata_counterparty_identifiers_notify_trigger_create.sql

-- Party and counterparty contact information
\ir ./refdata_party_contact_informations_create.sql
\ir ./refdata_party_contact_informations_notify_trigger_create.sql
\ir ./refdata_counterparty_contact_informations_create.sql
\ir ./refdata_counterparty_contact_informations_notify_trigger_create.sql

-- Counterparty credit limits, which a netting set is bucketed by
\ir ./refdata_credit_limits_create.sql
\ir ./refdata_credit_limits_notify_trigger_create.sql

-- Netting agreements and the netting sets opened under them
\ir ./refdata_netting_agreements_create.sql
\ir ./refdata_netting_agreements_notify_trigger_create.sql
\ir ./refdata_netting_sets_create.sql
\ir ./refdata_netting_sets_notify_trigger_create.sql
\ir ./refdata_netting_set_identifiers_create.sql
\ir ./refdata_netting_set_identifiers_notify_trigger_create.sql

-- Credit support annexes on netting sets, and their eligible collateral
\ir ./refdata_csas_create.sql
\ir ./refdata_csas_notify_trigger_create.sql
\ir ./refdata_csa_eligible_currencies_create.sql
\ir ./refdata_csa_eligible_currencies_notify_trigger_create.sql

-- Business unit types (must precede business units)
\ir ./refdata_business_unit_types_create.sql
\ir ./refdata_business_unit_types_notify_trigger_create.sql

-- Business units, portfolios, and books
\ir ./refdata_business_units_create.sql
\ir ./refdata_business_units_notify_trigger_create.sql
\ir ./refdata_portfolios_create.sql
\ir ./refdata_portfolios_notify_trigger_create.sql

-- Rights accounts hold at portfolio nodes
\ir ./refdata_portfolio_rights_create.sql
\ir ./refdata_portfolio_rights_notify_trigger_create.sql

-- Sandboxes, anchored on the official tree, and their members
\ir ./refdata_sandboxes_create.sql
\ir ./refdata_sandboxes_notify_trigger_create.sql
\ir ./refdata_sandbox_members_create.sql
\ir ./refdata_sandbox_members_notify_trigger_create.sql
\ir ./refdata_books_create.sql
\ir ./refdata_books_notify_trigger_create.sql
-- The product types a book allows, when it states them at all.
\ir ./refdata_book_product_type_create.sql
\ir ./refdata_book_product_types_notify_trigger_create.sql
-- The rule that binds a book's set to its party's, and the two resolutions.
\ir ./refdata_product_approvals_create.sql
\ir ./refdata_book_changes_create.sql
\ir ./refdata_portfolio_changes_create.sql
\ir ./refdata_book_changes_notify_trigger_create.sql
\ir ./refdata_portfolio_changes_notify_trigger_create.sql
\ir ./refdata_counterparty_changes_create.sql
\ir ./refdata_counterparty_changes_notify_trigger_create.sql
\ir ./refdata_counterparty_identifier_changes_create.sql
\ir ./refdata_counterparty_identifier_changes_notify_trigger_create.sql
\ir ./refdata_party_counterparty_changes_create.sql
\ir ./refdata_party_counterparty_changes_notify_trigger_create.sql
\ir ./refdata_book_change_parties_fn_create.sql
\ir ./refdata_counterparty_change_parties_fn_create.sql
\ir ./refdata_portfolio_change_parties_fn_create.sql
\ir ./refdata_delete_refusals_fn_create.sql

-- The atomised convention: the kind catalogue, the central row every kind
-- shares, and the parts each kind's family names.
\ir ./refdata_convention_kinds_create.sql
\ir ./refdata_convention_kinds_notify_trigger_create.sql
\ir ./refdata_convention_kind_terms_create.sql
\ir ./refdata_convention_kind_terms_notify_trigger_create.sql
\ir ./refdata_conventions_create.sql
\ir ./refdata_conventions_notify_trigger_create.sql

-- ORE conventions (curve-building conventions imported from conventions.xml)
\ir ./refdata_zero_conventions_create.sql
\ir ./refdata_zero_conventions_notify_trigger_create.sql
\ir ./refdata_deposit_conventions_create.sql
\ir ./refdata_deposit_conventions_notify_trigger_create.sql
\ir ./refdata_swap_conventions_create.sql
\ir ./refdata_swap_conventions_notify_trigger_create.sql
\ir ./refdata_swap_convention_fixed_calendars_create.sql
\ir ./refdata_swap_convention_fixed_calendars_notify_trigger_create.sql
\ir ./refdata_swap_index_conventions_create.sql
\ir ./refdata_swap_index_conventions_notify_trigger_create.sql
\ir ./refdata_future_conventions_create.sql
\ir ./refdata_future_conventions_notify_trigger_create.sql
\ir ./refdata_fx_option_conventions_create.sql
\ir ./refdata_fx_option_conventions_notify_trigger_create.sql
\ir ./refdata_average_ois_conventions_create.sql
\ir ./refdata_average_ois_conventions_notify_trigger_create.sql
\ir ./refdata_cross_currency_basis_flat_legs_create.sql
\ir ./refdata_cross_currency_basis_flat_legs_notify_trigger_create.sql
\ir ./refdata_cross_currency_basis_spread_legs_create.sql
\ir ./refdata_cross_currency_basis_spread_legs_notify_trigger_create.sql
\ir ./refdata_cross_currency_basis_swap_terms_create.sql
\ir ./refdata_cross_currency_basis_swap_terms_notify_trigger_create.sql
\ir ./refdata_cross_currency_basis_calendars_create.sql
\ir ./refdata_cross_currency_basis_calendars_notify_trigger_create.sql
\ir ./refdata_tenor_basis_two_swap_conventions_create.sql
\ir ./refdata_tenor_basis_two_swap_conventions_notify_trigger_create.sql
\ir ./refdata_tenor_basis_swap_pay_receives_create.sql
\ir ./refdata_tenor_basis_swap_pay_receives_notify_trigger_create.sql
\ir ./refdata_tenor_basis_swap_long_shorts_create.sql
\ir ./refdata_tenor_basis_swap_long_shorts_notify_trigger_create.sql
\ir ./refdata_ois_conventions_create.sql
\ir ./refdata_ois_conventions_notify_trigger_create.sql
\ir ./refdata_fra_conventions_create.sql
\ir ./refdata_fra_conventions_notify_trigger_create.sql
\ir ./refdata_ibor_index_conventions_create.sql
\ir ./refdata_ibor_index_conventions_notify_trigger_create.sql
\ir ./refdata_ibor_index_convention_fixing_calendars_create.sql
\ir ./refdata_ibor_index_convention_fixing_calendars_notify_trigger_create.sql
\ir ./refdata_zero_inflation_index_conventions_create.sql
\ir ./refdata_zero_inflation_index_conventions_notify_trigger_create.sql
\ir ./refdata_bma_basis_swap_conventions_create.sql
\ir ./refdata_bma_basis_swap_conventions_notify_trigger_create.sql
\ir ./refdata_inflation_swap_conventions_create.sql
\ir ./refdata_inflation_swap_conventions_notify_trigger_create.sql
\ir ./refdata_cross_currency_fix_float_fixed_legs_create.sql
\ir ./refdata_cross_currency_fix_float_fixed_legs_notify_trigger_create.sql
\ir ./refdata_cross_currency_fix_float_float_legs_create.sql
\ir ./refdata_cross_currency_fix_float_float_legs_notify_trigger_create.sql
\ir ./refdata_cross_currency_fix_float_swap_terms_create.sql
\ir ./refdata_cross_currency_fix_float_swap_terms_notify_trigger_create.sql
\ir ./refdata_cross_currency_fix_float_calendars_create.sql
\ir ./refdata_cross_currency_fix_float_calendars_notify_trigger_create.sql
\ir ./refdata_cms_spread_option_conventions_create.sql
\ir ./refdata_cms_spread_option_conventions_notify_trigger_create.sql
\ir ./refdata_commodity_future_averaging_terms_create.sql
\ir ./refdata_commodity_future_averaging_terms_notify_trigger_create.sql
\ir ./refdata_commodity_future_contract_terms_create.sql
\ir ./refdata_commodity_future_contract_terms_notify_trigger_create.sql
\ir ./refdata_commodity_future_expiry_anchors_create.sql
\ir ./refdata_commodity_future_expiry_anchors_notify_trigger_create.sql
\ir ./refdata_commodity_future_off_peak_indexes_create.sql
\ir ./refdata_commodity_future_off_peak_indexes_notify_trigger_create.sql
\ir ./refdata_commodity_future_option_expiries_create.sql
\ir ./refdata_commodity_future_option_expiries_notify_trigger_create.sql
\ir ./refdata_commodity_forward_conventions_create.sql
\ir ./refdata_commodity_forward_conventions_notify_trigger_create.sql
\ir ./refdata_bond_yield_conventions_create.sql
\ir ./refdata_bond_yield_conventions_notify_trigger_create.sql
\ir ./refdata_intraday_power_load_conventions_create.sql
\ir ./refdata_intraday_power_load_conventions_notify_trigger_create.sql
\ir ./refdata_overnight_index_conventions_create.sql
\ir ./refdata_overnight_index_conventions_notify_trigger_create.sql
\ir ./refdata_cds_conventions_create.sql
\ir ./refdata_cds_conventions_notify_trigger_create.sql
\ir ./refdata_crm_topology_configs_create.sql
\ir ./refdata_crm_topology_configs_notify_trigger_create.sql
\ir ./refdata_crm_driver_pairs_create.sql
\ir ./refdata_crm_driver_pairs_notify_trigger_create.sql
\ir ./refdata_crm_enabled_derived_pairs_create.sql
\ir ./refdata_crm_enabled_derived_pairs_notify_trigger_create.sql
\ir ./refdata_publish_from_dq_create.sql

-- Tenor code lookups: kinds/units (referenced by tenors), anchors and
-- resolution algorithms (referenced by conventions) before the entities
-- that reference them.
\ir ./refdata_tenor_kinds_create.sql
\ir ./refdata_tenor_kinds_notify_trigger_create.sql
\ir ./refdata_tenor_units_create.sql
\ir ./refdata_tenor_units_notify_trigger_create.sql
\ir ./refdata_tenor_anchors_create.sql
\ir ./refdata_tenor_anchors_notify_trigger_create.sql
\ir ./refdata_tenor_resolution_algorithms_create.sql
\ir ./refdata_tenor_resolution_algorithms_notify_trigger_create.sql
\ir ./refdata_tenor_schedules_create.sql
\ir ./refdata_tenor_schedules_notify_trigger_create.sql

-- Payment frequency: ORE's canonical frequencyType codes (Annual,
-- Semiannual, Quarterly...), reusing tenor_unit's period vocabulary.
\ir ./refdata_payment_frequencies_create.sql
\ir ./refdata_payment_frequencies_notify_trigger_create.sql

-- Tenor reference data: the tenor catalog before conventions;
-- conventions before the resolution junction that joins them.
\ir ./refdata_tenors_create.sql
\ir ./refdata_tenors_notify_trigger_create.sql
\ir ./refdata_tenor_conventions_create.sql
\ir ./refdata_tenor_conventions_notify_trigger_create.sql
\ir ./refdata_tenor_convention_resolution_create.sql
\ir ./refdata_tenor_convention_resolutions_notify_trigger_create.sql

-- Instrument leg reference data, moved from ores.trading: floating
-- rate index codes and leg types used in leg definitions
-- (ores.trading.swap_leg's leg_type_code/floating_index_code soft FKs).
\ir ./refdata_floating_index_types_create.sql
\ir ./refdata_floating_index_types_notify_trigger_create.sql
\ir ./refdata_floating_index_types_validate_fn_create.sql
\ir ./refdata_leg_types_create.sql
\ir ./refdata_leg_types_notify_trigger_create.sql
\ir ./refdata_leg_types_validate_fn_create.sql

-- ORE curve configuration: the sections an ORE curveconfig.xml is built
-- from, and the curve entries themselves, which reference those sections.
\ir ./refdata_curve_sections_create.sql
\ir ./refdata_curve_sections_notify_trigger_create.sql
\ir ./refdata_curve_segment_types_create.sql
\ir ./refdata_curve_segment_types_notify_trigger_create.sql
\ir ./refdata_day_counters_create.sql
\ir ./refdata_day_counters_notify_trigger_create.sql
\ir ./refdata_calendar_names_create.sql
\ir ./refdata_calendar_names_notify_trigger_create.sql
\ir ./refdata_calendar_names_validate_fn_create.sql
\ir ./refdata_conventions_validate_fn_create.sql
\ir ./refdata_curve_configuration_parts_validate_fn_create.sql
\ir ./refdata_curve_configurations_create.sql
\ir ./refdata_curve_configurations_notify_trigger_create.sql
\ir ./refdata_curve_configuration_sections_create.sql
\ir ./refdata_curve_configuration_sections_notify_trigger_create.sql
\ir ./refdata_curve_definitions_create.sql
\ir ./refdata_curve_configuration_columns_create.sql
\ir ./refdata_curve_configuration_columns_notify_trigger_create.sql
\ir ./refdata_curve_definitions_notify_trigger_create.sql
\ir ./refdata_yield_curve_configs_create.sql
\ir ./refdata_yield_curve_configs_notify_trigger_create.sql
\ir ./refdata_curve_bootstrap_configs_create.sql
\ir ./refdata_curve_bootstrap_configs_notify_trigger_create.sql
\ir ./refdata_curve_security_configs_create.sql
\ir ./refdata_curve_security_configs_notify_trigger_create.sql
\ir ./refdata_intraday_power_curve_configs_create.sql
\ir ./refdata_intraday_power_curve_configs_notify_trigger_create.sql
\ir ./refdata_equity_curve_configs_create.sql
\ir ./refdata_equity_curve_configs_notify_trigger_create.sql
\ir ./refdata_inflation_curve_configs_create.sql
\ir ./refdata_inflation_curve_configs_notify_trigger_create.sql
\ir ./refdata_inflation_seasonalities_create.sql
\ir ./refdata_inflation_seasonalities_notify_trigger_create.sql
\ir ./refdata_inflation_seasonality_factors_create.sql
\ir ./refdata_inflation_seasonality_factors_notify_trigger_create.sql
\ir ./refdata_default_curve_configs_create.sql
\ir ./refdata_default_curve_configs_notify_trigger_create.sql
\ir ./refdata_default_curve_configurations_create.sql
\ir ./refdata_default_curve_configurations_notify_trigger_create.sql
\ir ./refdata_default_curve_market_terms_create.sql
\ir ./refdata_default_curve_market_terms_notify_trigger_create.sql
\ir ./refdata_default_curve_cds_terms_create.sql
\ir ./refdata_default_curve_cds_terms_notify_trigger_create.sql
\ir ./refdata_default_curve_benchmarks_create.sql
\ir ./refdata_default_curve_benchmarks_notify_trigger_create.sql
\ir ./refdata_default_curve_transition_matrices_create.sql
\ir ./refdata_default_curve_transition_matrices_notify_trigger_create.sql
\ir ./refdata_default_curve_yield_reinterpretations_create.sql
\ir ./refdata_default_curve_yield_reinterpretations_notify_trigger_create.sql
\ir ./refdata_commodity_curve_configs_create.sql
\ir ./refdata_commodity_curve_configs_notify_trigger_create.sql
\ir ./refdata_commodity_curve_interpolations_create.sql
\ir ./refdata_commodity_curve_interpolations_notify_trigger_create.sql
\ir ./refdata_commodity_curve_directs_create.sql
\ir ./refdata_commodity_curve_directs_notify_trigger_create.sql
\ir ./refdata_commodity_curve_cross_currencies_create.sql
\ir ./refdata_commodity_curve_cross_currencies_notify_trigger_create.sql
\ir ./refdata_commodity_curve_bases_create.sql
\ir ./refdata_commodity_curve_bases_notify_trigger_create.sql
\ir ./refdata_commodity_price_segments_create.sql
\ir ./refdata_commodity_price_segments_notify_trigger_create.sql
\ir ./refdata_curve_report_configurations_create.sql
\ir ./refdata_curve_report_configurations_notify_trigger_create.sql
\ir ./refdata_fx_volatility_configs_create.sql
\ir ./refdata_fx_volatility_configs_notify_trigger_create.sql
\ir ./refdata_fx_volatility_smiles_create.sql
\ir ./refdata_fx_volatility_smiles_notify_trigger_create.sql
\ir ./refdata_yield_volatility_configs_create.sql
\ir ./refdata_yield_volatility_configs_notify_trigger_create.sql
\ir ./refdata_base_correlation_configs_create.sql
\ir ./refdata_base_correlation_configs_notify_trigger_create.sql
\ir ./refdata_curve_correlation_configs_create.sql
\ir ./refdata_curve_correlation_configs_notify_trigger_create.sql
\ir ./refdata_cds_volatility_configs_create.sql
\ir ./refdata_cds_volatility_configs_notify_trigger_create.sql
\ir ./refdata_cds_volatility_terms_create.sql
\ir ./refdata_cds_volatility_terms_notify_trigger_create.sql
\ir ./refdata_curve_volatility_configs_create.sql
\ir ./refdata_curve_volatility_configs_notify_trigger_create.sql
\ir ./refdata_curve_volatility_kinds_create.sql
\ir ./refdata_curve_volatility_kinds_notify_trigger_create.sql
\ir ./refdata_curve_volatility_constants_create.sql
\ir ./refdata_curve_volatility_constants_notify_trigger_create.sql
\ir ./refdata_curve_volatility_curves_create.sql
\ir ./refdata_curve_volatility_curves_notify_trigger_create.sql
\ir ./refdata_curve_volatility_delta_surfaces_create.sql
\ir ./refdata_curve_volatility_delta_surfaces_notify_trigger_create.sql
\ir ./refdata_curve_volatility_moneyness_surfaces_create.sql
\ir ./refdata_curve_volatility_moneyness_surfaces_notify_trigger_create.sql
\ir ./refdata_curve_volatility_proxy_surfaces_create.sql
\ir ./refdata_curve_volatility_proxy_surfaces_notify_trigger_create.sql
\ir ./refdata_curve_volatility_strike_surfaces_create.sql
\ir ./refdata_curve_volatility_strike_surfaces_notify_trigger_create.sql
\ir ./refdata_curve_volatility_smiles_create.sql
\ir ./refdata_curve_volatility_smiles_notify_trigger_create.sql
\ir ./refdata_curve_volatility_smile_parameters_create.sql
\ir ./refdata_curve_volatility_smile_parameters_notify_trigger_create.sql
\ir ./refdata_inflation_cap_floor_volatility_configs_create.sql
\ir ./refdata_inflation_cap_floor_volatility_configs_notify_trigger_create.sql
\ir ./refdata_inflation_cap_floor_volatility_strikes_create.sql
\ir ./refdata_inflation_cap_floor_volatility_strikes_notify_trigger_create.sql
\ir ./refdata_curve_parametric_smiles_create.sql
\ir ./refdata_curve_parametric_smiles_notify_trigger_create.sql
\ir ./refdata_curve_parametric_smile_parameters_create.sql
\ir ./refdata_curve_parametric_smile_parameters_notify_trigger_create.sql
\ir ./refdata_swaption_proxy_configs_create.sql
\ir ./refdata_swaption_proxy_configs_notify_trigger_create.sql
\ir ./refdata_swaption_volatility_smiles_create.sql
\ir ./refdata_swaption_volatility_smiles_notify_trigger_create.sql
\ir ./refdata_swaption_volatility_configs_create.sql
\ir ./refdata_swaption_volatility_configs_notify_trigger_create.sql
\ir ./refdata_cap_floor_proxy_configs_create.sql
\ir ./refdata_cap_floor_proxy_configs_notify_trigger_create.sql
\ir ./refdata_cap_floor_volatility_configs_create.sql
\ir ./refdata_cap_floor_volatility_configs_notify_trigger_create.sql
\ir ./refdata_equity_volatility_configs_create.sql
\ir ./refdata_equity_volatility_configs_notify_trigger_create.sql
\ir ./refdata_commodity_volatility_configs_create.sql
\ir ./refdata_commodity_volatility_configs_notify_trigger_create.sql
\ir ./refdata_bond_future_volatility_configs_create.sql
\ir ./refdata_bond_future_volatility_configs_notify_trigger_create.sql
\ir ./refdata_curve_global_reports_create.sql
\ir ./refdata_curve_global_reports_notify_trigger_create.sql
\ir ./refdata_curve_segments_create.sql
\ir ./refdata_curve_segments_notify_trigger_create.sql
\ir ./refdata_curve_segment_curves_create.sql
\ir ./refdata_curve_segment_curves_notify_trigger_create.sql
\ir ./refdata_curve_segment_conventions_create.sql
\ir ./refdata_curve_segment_conventions_notify_trigger_create.sql
\ir ./refdata_curve_segment_pillar_rules_create.sql
\ir ./refdata_curve_segment_pillar_rules_notify_trigger_create.sql
\ir ./refdata_curve_segment_projections_create.sql
\ir ./refdata_curve_segment_projections_notify_trigger_create.sql
\ir ./refdata_curve_segment_tenor_basis_curves_create.sql
\ir ./refdata_curve_segment_tenor_basis_curves_notify_trigger_create.sql
\ir ./refdata_curve_segment_cross_currency_terms_create.sql
\ir ./refdata_curve_segment_cross_currency_terms_notify_trigger_create.sql
\ir ./refdata_curve_segment_references_create.sql
\ir ./refdata_curve_segment_references_notify_trigger_create.sql
\ir ./refdata_curve_segment_weighted_averages_create.sql
\ir ./refdata_curve_segment_weighted_averages_notify_trigger_create.sql
\ir ./refdata_curve_segment_discount_ratios_create.sql
\ir ./refdata_curve_segment_discount_ratios_notify_trigger_create.sql
\ir ./refdata_curve_segment_extrapolations_create.sql
\ir ./refdata_curve_segment_extrapolations_notify_trigger_create.sql
\ir ./refdata_curve_segment_ibor_fallbacks_create.sql
\ir ./refdata_curve_segment_ibor_fallbacks_notify_trigger_create.sql
\ir ./refdata_curve_quotes_create.sql
\ir ./refdata_curve_quotes_notify_trigger_create.sql

-- Bundle import staging, after every table it references
\ir ./refdata_bundle_imports_create.sql
\ir ./refdata_bundle_imports_notify_trigger_create.sql
\ir ./refdata_bundle_import_items_create.sql
\ir ./refdata_bundle_import_items_notify_trigger_create.sql

-- Convention term validation, after every convention table it guards
\ir ./refdata_convention_terms_validate_create.sql

\echo '--- Curve Configuration Value Guard ---'
\ir ./refdata_curve_configuration_columns_validate_create.sql
