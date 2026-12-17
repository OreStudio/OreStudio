/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
#include "ores.reporting.core/service/run_comparison_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <cmath>
#include <exception>
#include <format>
#include <map>
#include <optional>
#include <stdexcept>

namespace ores::reporting::service {

namespace {

inline auto& run_comparison_lg() {
    static auto instance = ores::logging::make_logger("ores.reporting.service.run_comparison");
    return instance;
}

// A diff composite has a handful of children; a page this size holds every one.
constexpr std::uint32_t comparison_children_page = 1000;

using text_row = std::vector<std::optional<std::string>>;

std::string text_at(const text_row& row, std::size_t i) {
    return i < row.size() && row[i] ? *row[i] : std::string();
}

std::optional<double> figure_at(const text_row& row, std::size_t i) {
    if (i >= row.size() || !row[i])
        return std::nullopt;
    return std::stod(*row[i]);
}

std::int64_t count_at(const text_row& row, std::size_t i) {
    return i < row.size() && row[i] ? std::stoll(*row[i]) : 0;
}

::ores::reporting::messaging::compare_runs_response refused(const std::string& code,
                                                            const std::string& message) {
    ::ores::reporting::messaging::compare_runs_response response;
    response.result.outcome = ores::utility::domain::outcome::failed;
    response.result.code = code;
    response.result.message = message;
    return response;
}

}

run_comparison_service::run_comparison_service(const ores::database::context& ctx)
    : ctx_(ctx) {}

std::vector<::ores::reporting::messaging::run_input_difference>
run_comparison_service::differences(const std::string& baseline_id,
                                    const std::string& candidate_id) const {
    const auto found = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT input, subject, baseline, candidate"
        " FROM ores_reporting_compare_run_inputs_fn($1::uuid, $2::uuid, $3::uuid)",
        {ctx_.tenant_id().to_string(), baseline_id, candidate_id},
        run_comparison_lg(),
        "Comparing the inputs of two runs");
    std::vector<::ores::reporting::messaging::run_input_difference> out;
    out.reserve(found.size());
    for (const auto& row : found)
        out.push_back({.input = text_at(row, 0),
                       .subject = text_at(row, 1),
                       .baseline = row.size() > 2 ? row[2] : std::nullopt,
                       .candidate = row.size() > 3 ? row[3] : std::nullopt});
    return out;
}

std::vector<::ores::reporting::messaging::run_comparison_row>
run_comparison_service::rows(const std::string& baseline_id,
                             const std::string& candidate_id,
                             const std::string& level,
                             double tolerance,
                             bool only_moved) const {
    if (level != "trade" && level != "book" && level != "counterparty" && level != "measure")
        throw std::invalid_argument(std::format(
            "A comparison has no level '{}': it answers at trade, book, counterparty or measure.",
            level));
    if (!std::isfinite(tolerance) || tolerance < 0)
        throw std::invalid_argument(std::format(
            "A tolerance is a finite number at or above zero, and {} is not.", tolerance));
    const auto found = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT section, group_key, store, family, measure, currency, scenario, factor, detail,"
        "       baseline_value::text, candidate_value::text, baseline_text, candidate_text,"
        "       change::text, change_pct::text, moved::text, unchanged::text,"
        "       baseline_only::text, candidate_only::text"
        " FROM ores_reporting_compare_runs_fn($1::uuid, $2::uuid, $3::uuid, $4, $5::float8,"
        "                                    $6::boolean)",
        {ctx_.tenant_id().to_string(),
         baseline_id,
         candidate_id,
         level,
         std::format("{}", tolerance),
         only_moved ? std::string("true") : std::string("false")},
        run_comparison_lg(),
        "Comparing the results of two runs");
    std::vector<::ores::reporting::messaging::run_comparison_row> out;
    out.reserve(found.size());
    for (const auto& row : found)
        out.push_back({.section = text_at(row, 0),
                       .group_key = text_at(row, 1),
                       .store = text_at(row, 2),
                       .family = text_at(row, 3),
                       .measure = text_at(row, 4),
                       .currency = text_at(row, 5),
                       .scenario = text_at(row, 6),
                       .factor = text_at(row, 7),
                       .detail = text_at(row, 8),
                       .baseline_value = figure_at(row, 9),
                       .candidate_value = figure_at(row, 10),
                       .baseline_text = row.size() > 11 ? row[11] : std::nullopt,
                       .candidate_text = row.size() > 12 ? row[12] : std::nullopt,
                       .change = figure_at(row, 13),
                       .change_pct = figure_at(row, 14),
                       .moved = count_at(row, 15),
                       .unchanged = count_at(row, 16),
                       .baseline_only = count_at(row, 17),
                       .candidate_only = count_at(row, 18)});
    return out;
}

std::vector<::ores::reporting::messaging::classified_difference>
run_comparison_service::classified(const std::string& baseline_id,
                                   const std::string& candidate_id,
                                   double tolerance,
                                   const std::string& expected_json) const {
    if (!std::isfinite(tolerance) || tolerance < 0)
        throw std::invalid_argument(std::format(
            "A tolerance is a finite number at or above zero, and {} is not.", tolerance));
    const auto found = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT class_code, expected_change_id, difference, family, measure, trade_type,"
        "       subject_id, currency, scenario, factor, detail, baseline_value::text,"
        "       candidate_value::text, change::text, description"
        " FROM ores_reporting_classify_run_differences_fn($1::uuid, $2::uuid, $3::uuid,"
        "                                                 $4::float8, $5::jsonb)",
        {ctx_.tenant_id().to_string(),
         baseline_id,
         candidate_id,
         std::format("{}", tolerance),
         expected_json.empty() ? std::string("[]") : expected_json},
        run_comparison_lg(),
        "Sorting the differences of two runs against the expected changes");
    std::vector<::ores::reporting::messaging::classified_difference> out;
    out.reserve(found.size());
    for (const auto& row : found)
        out.push_back({.class_code = text_at(row, 0),
                       .expected_change_id = row.at(1),
                       .difference = text_at(row, 2),
                       .family = text_at(row, 3),
                       .measure = text_at(row, 4),
                       .trade_type = text_at(row, 5),
                       .subject_id = text_at(row, 6),
                       .currency = text_at(row, 7),
                       .scenario = text_at(row, 8),
                       .factor = text_at(row, 9),
                       .detail = text_at(row, 10),
                       .baseline_value = figure_at(row, 11),
                       .candidate_value = figure_at(row, 12),
                       .change = figure_at(row, 13),
                       .description = text_at(row, 14)});
    return out;
}

run_comparison_service::classification_counts run_comparison_service::counts_of(
    const std::vector<::ores::reporting::messaging::classified_difference>& classified) {
    classification_counts counts;
    for (const auto& one : classified) {
        if (one.class_code == "expected")
            ++counts.expected;
        else if (one.class_code == "unexpected")
            ++counts.unexpected;
        else if (one.class_code == "expected_missing")
            ++counts.missing;
    }
    return counts;
}

::ores::reporting::messaging::compare_runs_response
run_comparison_service::compare(const ::ores::reporting::messaging::compare_runs_request& request,
                                const boost::uuids::uuid& completed,
                                const expected_changes_reader& expected_of) const {
    boost::uuids::string_generator sg;
    std::string baseline_id = request.baseline_id;
    std::string candidate_id = request.candidate_id;
    bool check_inputs = request.check_inputs;

    if (!request.composite_instance_id.empty()) {
        repository::report_instance_repository repo;
        const auto composite = repo.read_latest(ctx_, request.composite_instance_id);
        if (composite.empty())
            return refused(
                "not_found",
                std::format("The run {} does not exist.", request.composite_instance_id));
        report_definition_service definitions(ctx_);
        const auto definition = definitions.get_definition(composite.front().definition_id);
        if (!definition || definition->report_type != workflow::group_type_diff)
            return refused(
                "not_a_diff",
                std::format("The run {} is not a diff composite.", request.composite_instance_id));

        // A child run retried under the same role leaves an older child behind,
        // so each role reads its newest completed child.
        ::ores::reporting::messaging::report_instances_filter filter;
        filter.parent_instance_id =
            std::optional<boost::uuids::uuid>(sg(request.composite_instance_id));
        std::map<std::string, domain::report_instance> run_of_role;
        for (auto& child : repo.read_latest(ctx_, 0, comparison_children_page, {}, filter)) {
            if (child.fsm_state_id != completed || !child.member_role)
                continue;
            const auto found = run_of_role.find(*child.member_role);
            if (found == run_of_role.end() ||
                child.completed_at.value_or(child.recorded_at) >
                    found->second.completed_at.value_or(found->second.recorded_at))
                run_of_role.insert_or_assign(*child.member_role, std::move(child));
        }
        for (const auto role : {workflow::role_baseline, workflow::role_candidate})
            if (!run_of_role.contains(std::string(role)))
                return refused("member_not_a_child",
                               std::format("The composite {} has no completed {} child; a "
                                           "member read as its latest run is not a child, so "
                                           "name the two runs instead.",
                                           request.composite_instance_id,
                                           role));
        baseline_id =
            boost::uuids::to_string(run_of_role.at(std::string(workflow::role_baseline)).id);
        candidate_id =
            boost::uuids::to_string(run_of_role.at(std::string(workflow::role_candidate)).id);
        check_inputs = true;
    }

    if (baseline_id.empty() || candidate_id.empty())
        return refused("bad_request",
                       "A comparison names a composite, or a baseline and a candidate.");

    ::ores::reporting::messaging::compare_runs_response response;
    response.baseline_id = baseline_id;
    response.candidate_id = candidate_id;
    response.differences = differences(baseline_id, candidate_id);
    if (check_inputs && !response.differences.empty()) {
        response.result.outcome = ores::utility::domain::outcome::failed;
        response.result.code = "inputs_differ";
        response.result.message =
            std::format("The two runs read different inputs ({} difference(s)), so a difference "
                        "in their results is not only a difference of the engines.",
                        response.differences.size());
        return response;
    }
    try {
        response.rows =
            rows(baseline_id, candidate_id, request.level, request.tolerance, request.only_moved);
        if (request.classify) {
            // The candidate's engine states the changes it is expected to make;
            // a candidate pinned to no version is sorted against none.
            std::string expected = "[]";
            const auto candidate =
                repository::report_instance_repository{}.read_latest(ctx_, candidate_id);
            if (expected_of && !candidate.empty() && candidate.front().app_version_id)
                expected = expected_of(*candidate.front().app_version_id);
            response.classified =
                classified(baseline_id, candidate_id, request.tolerance, expected);
        }
    } catch (const std::invalid_argument& e) {
        return refused("bad_request", e.what());
    }
    response.result.outcome = ores::utility::domain::outcome::ok;
    return response;
}

}
