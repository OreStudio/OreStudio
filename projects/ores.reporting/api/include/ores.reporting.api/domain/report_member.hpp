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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_REPORTING_DOMAIN_REPORT_MEMBER_HPP
#define ORES_REPORTING_DOMAIN_REPORT_MEMBER_HPP

#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::reporting::domain {

/**
 * @brief A definition a composite report combines, with its role, mode and maximum age.
 *
 * Junction between a composite report definition and each report definition it
 * combines. A row states the member's role in the composite's group type, its
 * mode, launch when the composite starts a run of the member on its own cut or
 * latest when it reads the member's newest completed run, and for a latest
 * member the maximum age of that run in seconds. The member names no engine and
 * no cut: the engine is the member definition's own pin, and the data body is the
 * composite's. The model is stated in
 * [[id:239BE995-606E-4821-AD45-6EA4E1078DFA][Composite reports: definitions composed of member
 * reports]].
 *
 * A guard on the table refuses a member that would make the dependency graph
 * cyclic, a composite whose report type states no member roles, a role that
 * type does not state, a member whose report type's output is a comparison, and
 * a mode or maximum age that do not agree.
 */
struct report_member final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    std::string tenant_id;

    /**
     * @brief The composite report definition the member belongs to.
     *
     * References ores_reporting_report_definitions_tbl.id.
     */
    boost::uuids::uuid composite_definition_id;

    /**
     * @brief The report definition the composite combines.
     *
     * References ores_reporting_report_definitions_tbl.id.
     */
    boost::uuids::uuid member_definition_id;

    /**
     * @brief The member's place in the composite's group type, one of the roles the composite's
     * report type states. Example: 'baseline' or 'candidate' for a diff.
     */
    std::string member_role;

    /**
     * @brief How the composite obtains the member's run: 'launch' starts a run of the member on the
     * composite's cut; 'latest' reads the member's newest completed run.
     */
    std::string mode;

    /**
     * @brief For a 'latest' member, how old its newest completed run may be when the composite
     * starts, in seconds; positive. Zero for a 'launch' member.
     */
    int maximum_age_seconds{};

    /**
     * @brief Username of the person who last modified this report member.
     */
    std::string modified_by;

    /**
     * @brief Username of the account that performed this action.
     */
    std::string performed_by;

    /**
     * @brief Code identifying the reason for the change.
     *
     * References change_reasons table (soft FK).
     */
    std::string change_reason_code;

    /**
     * @brief Free-text commentary explaining the change.
     */
    std::string change_commentary;

    /**
     * @brief Timestamp when this version of the record was recorded.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality, on the same terms as an entity's.
     */
    friend bool operator==(const report_member&, const report_member&) = default;
};

/**
 * @brief Dispatch-key identifier for report_member, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const report_member&) {
    return "ores.reporting.report_member";
}

}

#endif
