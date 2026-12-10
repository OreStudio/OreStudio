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
#include "ores.analytics.quant/service/processes/vasicek_process.hpp"

namespace ores::analytics::quant::service {

vasicek_process::vasicek_process(double kappa,
                                 double theta,
                                 double sigma,
                                 double initial_rate,
                                 math::rng_stream stream,
                                 double dt)
    : inner_(kappa, std::vector<double>{theta}, sigma, initial_rate, std::move(stream), dt) {}

vasicek_process::vasicek_process(const vasicek_params& params, math::rng_stream stream, double dt)
    : vasicek_process(
          params.kappa, params.theta, params.sigma, params.initial_rate, std::move(stream), dt) {}

double vasicek_process::next() {
    return inner_.next();
}

double vasicek_process::current() const {
    return inner_.current();
}

std::optional<domain::volatility_state> vasicek_process::physical_volatility() const {
    return inner_.physical_volatility();
}

double vasicek_process::discount_factor(std::size_t ticks_ahead) const {
    return inner_.discount_factor(ticks_ahead);
}

double vasicek_process::next_with_normal(double standard_normal) {
    return inner_.next_with_normal(standard_normal);
}

std::optional<double> vasicek_process::last_shock() const {
    return inner_.last_shock();
}

bool vasicek_process::supports_external_normal() const {
    return inner_.supports_external_normal();
}

}
