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
#ifndef ORES_MARKETDATA_CORE_MESSAGING_SURFACE_FINDINGS_HPP
#define ORES_MARKETDATA_CORE_MESSAGING_SURFACE_FINDINGS_HPP

#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include <algorithm>
#include <cstddef>
#include <format>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::messaging {

/**
 * @brief Whether a finding blocks a publish under any rule, or an approver may sign it off.
 *
 * A hard finding makes the surface wrong to price from: no approver may publish it. A soft
 * finding makes it worse than the desk would like, so whoever approves the publish decides and
 * the publish states what was signed off.
 */
enum class finding_severity { hard, soft };

/**
 * @brief What a surface kind declares about the findings every kind shares.
 *
 * A calendar finding is a total variance that falls from one expiry to the next. It is
 * arbitrage only where the expiries share one underlying: an FX pair's options do, while each
 * swaption tenor's expiries are options on different forward swaps, so a fall there is a shape
 * the approver weighs rather than a price that cannot hold.
 */
struct surface_kind_findings final {
    bool calendar_linked = true;
};

inline constexpr surface_kind_findings fx_surface_findings{.calendar_linked = true};
inline constexpr surface_kind_findings ir_surface_findings{.calendar_linked = false};

/// The codes of the findings the list classifies other than by default.
namespace finding_code {
inline constexpr std::string_view calendar = "calendar";
inline constexpr std::string_view beyond_tolerance = "beyond_tolerance";
inline constexpr std::string_view not_converged = "not_converged";
}

/**
 * @brief The severity of a finding of a kind of surface.
 *
 * The list is one for every kind: butterfly, density and a volatility that is not positive are
 * hard; calendar is hard where the kind links its expiries; a point beyond the tolerance and a fit
 * that did not converge are soft. A code the list does not know is hard, so a new check blocks
 * until it is classified.
 */
[[nodiscard]] inline finding_severity severity_of(std::string_view code,
                                                  surface_kind_findings kind) {
    if (code == finding_code::calendar)
        return kind.calendar_linked ? finding_severity::hard : finding_severity::soft;
    if (code == finding_code::beyond_tolerance || code == finding_code::not_converged)
        return finding_severity::soft;
    return finding_severity::hard;
}

/// Keeps only the violations that are hard for the kind: the ones a publish gate refuses.
template <typename Violation>
void keep_hard(std::vector<Violation>& violations, surface_kind_findings kind) {
    std::erase_if(violations, [kind](const auto& v) {
        return severity_of(v.kind, kind) != finding_severity::hard;
    });
}

/// One finding of a calibration: its code, its severity for the kind, and where it is.
struct surface_finding final {
    std::string code;
    finding_severity severity = finding_severity::hard;
    std::string where;
};

/**
 * @brief The findings of one calibration, and what they mean for its publish.
 */
struct surface_findings final {
    std::vector<surface_finding> findings;
    /// The number of points beyond the tolerance, and the largest error of a point.
    std::size_t beyond = 0;
    double largest_error = 0.0;
    /// The noun a point of the kind is called by: pillar or cell.
    std::string point;

    /// Why the surface cannot be published under any rule, or nothing when it has no hard finding.
    [[nodiscard]] std::optional<std::string> held_back() const {
        const auto hard = std::ranges::count_if(
            findings, [](const auto& f) { return f.severity == finding_severity::hard; });
        if (hard == 0)
            return std::nullopt;
        std::string out = "breaks " + std::to_string(hard) + " arbitrage condition(s):";
        for (const auto& f : findings)
            if (f.severity == finding_severity::hard)
                out += " " + f.code + " at " + f.where + ";";
        return out;
    }

    /// What an approver signs off when it publishes the surface, or nothing when it has none.
    [[nodiscard]] std::optional<std::string> to_sign_off() const {
        std::string out;
        const auto add = [&out](const std::string& part) {
            out += (out.empty() ? "" : "; ") + part;
        };
        for (const auto& f : findings)
            if (f.severity == finding_severity::soft && f.code == finding_code::calendar)
                add("calendar at " + f.where);
        if (std::ranges::any_of(
                findings, [](const auto& f) { return f.code == finding_code::not_converged; }))
            add("the fit did not converge");
        if (beyond > 0)
            add(std::to_string(beyond) + " " + point +
                "(s) beyond the tolerance, the largest error " +
                std::format("{:.3g}", largest_error));
        if (out.empty())
            return std::nullopt;
        return out;
    }
};

/// The findings of an FX surface's calibration.
[[nodiscard]] inline surface_findings
findings_of(const ores::marketdata::messaging::calibrate_fx_vol_surface_response& c) {
    surface_findings out{.point = "pillar"};
    for (const auto& v : c.violations)
        out.findings.push_back({.code = v.kind,
                                .severity = severity_of(v.kind, fx_surface_findings),
                                .where = v.expiry});
    if (!c.converged)
        out.findings.push_back(
            {.code = std::string(finding_code::not_converged),
             .severity = severity_of(finding_code::not_converged, fx_surface_findings)});
    out.beyond = static_cast<std::size_t>(std::ranges::count_if(
        c.pillars, [](const auto& pillar) { return pillar.beyond_tolerance; }));
    out.largest_error = c.max_abs_error;
    if (out.beyond > 0)
        out.findings.push_back(
            {.code = std::string(finding_code::beyond_tolerance),
             .severity = severity_of(finding_code::beyond_tolerance, fx_surface_findings)});
    return out;
}

/// The findings of an interest rate surface's calibration.
[[nodiscard]] inline surface_findings
findings_of(const ores::marketdata::messaging::calibrate_ir_vol_surface_response& c) {
    surface_findings out{.point = "cell"};
    for (const auto& v : c.violations)
        out.findings.push_back({.code = v.kind,
                                .severity = severity_of(v.kind, ir_surface_findings),
                                .where = v.expiry + " " + v.term});
    out.beyond = c.cells_beyond_tolerance;
    out.largest_error = c.max_cell_error;
    if (out.beyond > 0)
        out.findings.push_back(
            {.code = std::string(finding_code::beyond_tolerance),
             .severity = severity_of(finding_code::beyond_tolerance, ir_surface_findings)});
    return out;
}

}

#endif
