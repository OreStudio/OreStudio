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

-- =============================================================================
-- Reporting Tables
-- =============================================================================
-- Report definitions (what to run and when) and report instances (each run).
-- Risk report configuration is stored in a dedicated table with analytics flags
-- derived from the ORE ore.xml structure.

-- Helper functions (depend on DQ FSM tables, which are created before reporting)
\ir ./reporting_functions_create.sql

-- Enum tables (must precede report_definitions which validates against them)
\ir ./reporting_report_types_create.sql
\ir ./reporting_report_types_notify_trigger_create.sql
\ir ./reporting_configuration_types_create.sql
\ir ./reporting_configuration_types_notify_trigger_create.sql
\ir ./reporting_report_type_configuration_type_create.sql
\ir ./reporting_analytic_types_create.sql
\ir ./reporting_analytic_types_notify_trigger_create.sql
\ir ./reporting_file_types_create.sql
\ir ./reporting_file_types_notify_trigger_create.sql
\ir ./reporting_configuration_analytics_create.sql
\ir ./reporting_configuration_analytics_notify_trigger_create.sql
\ir ./reporting_configuration_analytic_parameters_create.sql
\ir ./reporting_configuration_analytic_parameters_notify_trigger_create.sql
\ir ./reporting_configuration_market_bindings_create.sql
\ir ./reporting_configuration_market_bindings_notify_trigger_create.sql
-- The cuts: the family and resolution lookups, the kinds that name them, the
-- body a run prices from, and the gaps that body could not fill. The kinds are
-- read by report definitions, so they load before them.
\ir ./reporting_cut_families_create.sql
\ir ./reporting_cut_families_notify_trigger_create.sql
\ir ./reporting_cut_resolution_rules_create.sql
\ir ./reporting_cut_resolution_rules_notify_trigger_create.sql
\ir ./reporting_cut_kinds_create.sql
\ir ./reporting_cut_kinds_notify_trigger_create.sql
\ir ./reporting_cuts_create.sql
\ir ./reporting_cuts_notify_trigger_create.sql
\ir ./reporting_cut_gaps_create.sql
\ir ./reporting_cut_gaps_notify_trigger_create.sql
-- The subject of a cut's approval request: the cut the request authorises, with
-- the counts of the body's parts.
\ir ./reporting_cut_approval_details_create.sql
\ir ./reporting_cut_approval_details_notify_trigger_create.sql
\ir ./reporting_comparison_signoffs_create.sql
\ir ./reporting_comparison_signoffs_notify_trigger_create.sql
-- The read the apply makes into the inbox: the decided cut authorisations whose
-- decision has not reached the cut yet.
\ir ./reporting_cut_authorisation_functions_create.sql

\ir ./reporting_engine_settings_groups_create.sql
\ir ./reporting_engine_settings_groups_notify_trigger_create.sql
\ir ./reporting_engine_settings_group_settings_create.sql
\ir ./reporting_engine_settings_group_settings_notify_trigger_create.sql
\ir ./reporting_configuration_parameters_create.sql
\ir ./reporting_configuration_parameters_notify_trigger_create.sql
\ir ./reporting_configurations_create.sql
\ir ./reporting_configurations_notify_trigger_create.sql
\ir ./reporting_report_configurations_create.sql
\ir ./reporting_report_configurations_notify_trigger_create.sql
\ir ./reporting_report_types_validate_fn_create.sql
\ir ./reporting_concurrency_policies_create.sql
\ir ./reporting_concurrency_policies_notify_trigger_create.sql
\ir ./reporting_concurrency_policies_validate_fn_create.sql
\ir ./reporting_report_instance_kinds_create.sql
\ir ./reporting_report_instance_kinds_notify_trigger_create.sql
\ir ./reporting_report_error_scopes_create.sql
\ir ./reporting_report_error_scopes_notify_trigger_create.sql
\ir ./reporting_report_trigger_types_create.sql
\ir ./reporting_report_trigger_types_notify_trigger_create.sql

\ir ./reporting_report_definitions_create.sql
\ir ./reporting_report_definitions_notify_trigger_create.sql
-- The members of a composite report, and the guard that keeps the dependency
-- graph acyclic and refuses to retire a definition a composite still names.
-- Both read the definitions and the report types, so they load after them.
\ir ./reporting_report_member_create.sql
\ir ./reporting_report_members_guard_create.sql
-- The note that a composite run waits for its children; internal to the service.
\ir ./reporting_composite_awaits_create.sql
\ir ./reporting_risk_report_configs_create.sql
\ir ./reporting_risk_report_configs_notify_trigger_create.sql
\ir ./reporting_risk_report_config_portfolios_create.sql
\ir ./reporting_risk_report_config_books_create.sql
\ir ./reporting_engine_settings_create.sql
\ir ./reporting_engine_settings_notify_trigger_create.sql
\ir ./reporting_engine_settings_fixings_create.sql
\ir ./reporting_engine_settings_fixings_notify_trigger_create.sql
\ir ./reporting_engine_settings_building_create.sql
\ir ./reporting_engine_settings_building_notify_trigger_create.sql
\ir ./reporting_engine_settings_execution_create.sql
\ir ./reporting_engine_settings_execution_notify_trigger_create.sql
\ir ./reporting_engine_settings_part_value_guard_create.sql

-- The lines a proposal holds while its request waits
\ir ./reporting_engine_settings_changes_create.sql
\ir ./reporting_engine_settings_changes_notify_trigger_create.sql
\ir ./reporting_report_trigger_events_create.sql
\ir ./reporting_report_instances_create.sql
\ir ./reporting_report_instances_fsm_guard_create.sql
\ir ./reporting_report_instances_notify_trigger_create.sql
\ir ./reporting_report_error_events_create.sql
\ir ./reporting_report_error_events_notify_trigger_create.sql
\ir ./reporting_report_input_bundles_create.sql
\ir ./reporting_in_flight_instance_fn_create.sql
-- The figures a report run produced, and their triggers. Each table names the
-- run it belongs to, so these load after the run tables above them.
\ir ./reporting_report_metrics_create.sql
\ir ./reporting_report_metrics_notify_trigger_create.sql
\ir ./reporting_report_text_values_create.sql
\ir ./reporting_report_text_values_notify_trigger_create.sql
\ir ./reporting_report_cashflows_create.sql
\ir ./reporting_report_cashflows_notify_trigger_create.sql
-- What the market answered before the run submitted, at the three grains a
-- reader asks about: the run's counts, each trade, and each address. Each table
-- names the run it belongs to, so these load after the run tables above them.
\ir ./reporting_report_run_market_readinesses_create.sql
\ir ./reporting_report_run_market_readinesses_notify_trigger_create.sql
\ir ./reporting_report_trade_market_readinesses_create.sql
\ir ./reporting_report_trade_market_readinesses_notify_trigger_create.sql
\ir ./reporting_report_address_market_readinesses_create.sql
\ir ./reporting_report_address_market_readinesses_notify_trigger_create.sql
\ir ./reporting_report_trade_market_gaps_create.sql
\ir ./reporting_report_trade_market_gaps_notify_trigger_create.sql
-- The three tables are chunked by the instant their rows were written, so each
-- names that column as its partitioning column and needs a default for it: a
-- hypertable checks the column for null before the insert trigger supplies it.
\ir ./reporting_run_output_partitions_create.sql
-- The screen's view of a run's figures. It reads the metric table, so it loads
-- after it.
\ir ./reporting_run_results_create.sql

\ir ./reporting_resolve_book_ids_fn_create.sql
-- The comparison of two runs reads every result store, the readiness rows, the
-- error events, the cuts and the input bundles, so it loads after all of them.
\ir ./reporting_run_comparison_functions_create.sql
\ir ./reporting_configuration_analytics_fn_create.sql
\ir ./reporting_publish_from_dq_create.sql

-- The parameter settings view reads every value set table, so it comes last.
