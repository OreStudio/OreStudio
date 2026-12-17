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
#include "ores.synthetic.api/feeds/latent_law.hpp"
#include <array>
#include <cmath>
#include <cstdint>
#include <format>
#include <string_view>
#include <utility>

namespace ores::synthetic::feed {

namespace {

/// The bounds a reading of the law may meet, by the name the wire states.
constexpr std::array<std::pair<ores::analytics::quant::service::law_bound, std::string_view>, 6>
    law_bound_names{{
        {ores::analytics::quant::service::law_bound::gram_charlier, "gram_charlier"},
        {ores::analytics::quant::service::law_bound::curvature_floor, "curvature_floor"},
        {ores::analytics::quant::service::law_bound::rho_bound, "rho_bound"},
        {ores::analytics::quant::service::law_bound::psi_floor, "psi_floor"},
        {ores::analytics::quant::service::law_bound::butterfly, "butterfly"},
        {ores::analytics::quant::service::law_bound::calendar, "calendar"},
    }};

}

messaging::latent_law latent_law_of(const ores::analytics::quant::domain::volatility_state& state,
                                    std::span<const latent_law_part> parts,
                                    const std::string& underlying) {
    using ores::analytics::quant::service::held_by;
    messaging::latent_law law;
    law.underlying = underlying;
    law.factor_correlation = state.factor_correlation;
    law.skewness = state.skewness;
    law.excess_kurtosis = state.excess_kurtosis;
    for (const auto& f : state.active()) {
        messaging::latent_law_factor factor;
        factor.variance = f.variance;
        factor.long_run_variance = f.long_run_variance;
        factor.reversion = f.reversion;
        factor.volatility_of_variance = f.volatility_of_variance;
        factor.correlation = f.correlation;
        law.factors.push_back(factor);
    }
    std::uint8_t acted = 0;
    for (const auto& part : parts) {
        const auto readings = part.law->readings();
        const auto expiries = part.law->expiries();
        const auto& quoted = part.surface->expiries;
        for (std::size_t j = 0; j < readings.size(); ++j) {
            const auto& r = readings[j];
            acted |= r.held_by;
            messaging::latent_law_expiry expiry;
            expiry.expiry_id =
                part.name.empty() ? expiries[j].expiry_id : part.name + " " + expiries[j].expiry_id;
            expiry.years = expiries[j].years;
            expiry.atm_volatility = std::sqrt(r.smile.atm_variance);
            expiry.skew = r.smile.skew;
            expiry.curvature = r.smile.curvature;
            expiry.expansion_skew = r.expansion_skew;
            expiry.expansion_curvature = r.expansion_curvature;
            expiry.skewness = r.skewness;
            expiry.excess_kurtosis = r.excess_kurtosis;
            expiry.matched = {.theta = r.matched.theta, .rho = r.matched.rho, .psi = r.matched.psi};
            expiry.held = {.theta = r.held.theta, .rho = r.held.rho, .psi = r.held.psi};
            for (const auto& [bound, name] : law_bound_names)
                if (held_by(r.held_by, bound))
                    expiry.held_by.emplace_back(name);
            if (j < quoted.size()) {
                const auto& slice = quoted[j].slice;
                expiry.quoted = {.theta = slice.theta, .rho = slice.rho, .psi = slice.psi};
            }
            law.expiries.push_back(std::move(expiry));
        }
    }
    for (const auto& s : ores::analytics::quant::service::smile_law_settings()) {
        messaging::latent_law_setting setting;
        setting.name = s.name;
        setting.value = s.value;
        setting.set_in = s.set_in;
        for (const auto& [bound, name] : law_bound_names)
            if (s.bound == static_cast<std::uint8_t>(bound))
                setting.bound = name;
        setting.acted = (s.bound & acted) != 0;
        law.settings.push_back(std::move(setting));
    }
    return law;
}

std::vector<latent_value> latent_law_values(const messaging::latent_law& law) {
    std::vector<latent_value> values;
    values.reserve(law.expiries.size() * 4);
    for (const auto& e : law.expiries) {
        const auto label = [&](std::string_view what) {
            return std::format("{}{} {}", law_value_prefix, what, e.expiry_id);
        };
        values.push_back({.label = label("atm"), .value = e.atm_volatility});
        values.push_back({.label = label("skew"), .value = e.skew});
        values.push_back({.label = label("curvature"), .value = e.curvature});
        values.push_back(
            {.label = label("gap"),
             .value = std::sqrt(e.quoted.theta / e.years) - std::sqrt(e.held.theta / e.years)});
    }
    return values;
}

}
