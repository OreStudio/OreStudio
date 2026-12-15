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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.synthetic.api/feeds/derived_ir_projection.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <format>
#include <map>
#include <string>
#include <tuple>
#include <utility>

namespace ores::synthetic::feed {

namespace {

namespace qm = ores::analytics::quant::math;

std::string day_text(std::chrono::year_month_day day) {
    return std::format("{:%F}", std::chrono::sys_days{day});
}

}

messaging::get_derived_ir_projection_response
derived_ir_projection_of(const derived_ir_explanation& explanation) {
    const auto& run = explanation.run;
    messaging::get_derived_ir_projection_response out;
    out.success = true;
    out.as_of = day_text(run.as_of);
    out.method_version = run.method_version;
    out.model = std::string(qm::name_of(explanation.model.model));
    out.mean_reversion = explanation.model.mean_reversion;
    out.expiries = explanation.expiries;
    out.terms = explanation.terms;
    out.refusals = run.refusals;

    // A cell's quotes arrive one strike at a time, in the ladder's order, so the first quote of a
    // cell opens it and carries the chain every strike of it shares.
    std::map<std::pair<std::string, std::string>, std::size_t> cell_of;
    for (const auto& quote : run.quotes) {
        if (out.ccy.empty())
            out.ccy = quote.id.ccy;
        const auto key = std::make_pair(quote.id.expiry, quote.id.term);
        auto found = cell_of.find(key);
        if (found == cell_of.end()) {
            messaging::derived_ir_cell cell;
            cell.expiry = quote.id.expiry;
            cell.term = quote.id.term;
            cell.window = quote.window;
            cell.level = quote.level;
            cell.expiry_factor = quote.level > 0.0 ? quote.atm / quote.level : 0.0;
            cell.atm = quote.atm;
            cell.risk_premium = quote.risk_premium;
            cell.implied_atm = quote.implied_atm;
            cell.alpha = quote.implied_atm;
            cell.rho = quote.shape.rho;
            cell.nu = quote.shape.nu;
            out.cells.push_back(std::move(cell));
            found = cell_of.emplace(key, out.cells.size() - 1).first;
        }
        out.cells[found->second].quotes.push_back(
            {.strike = quote.id.strike, .volatility = quote.volatility});
    }

    for (const auto& c : run.co_terminals)
        out.co_terminals.push_back({.expiry = c.expiry,
                                    .term = c.term,
                                    .first_term = c.first_term,
                                    .second_expiry = c.second_expiry,
                                    .second_term = c.second_term,
                                    .residual = c.residual});
    return out;
}

}
