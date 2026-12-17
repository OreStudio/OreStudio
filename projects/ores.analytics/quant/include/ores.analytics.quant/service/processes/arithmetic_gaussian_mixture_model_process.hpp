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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_ARITHMETIC_GAUSSIAN_MIXTURE_MODEL_PROCESS_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_ARITHMETIC_GAUSSIAN_MIXTURE_MODEL_PROCESS_HPP

#include "ores.analytics.quant/domain/i_stochastic_process.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/mixture_tilt.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include <cstdint>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief Arithmetic (additive) Gaussian Mixture Model price process.
 *
 * The counterpart to gaussian_mixture_model_process: on each call to next() it draws an increment
 * from a K-component Gaussian mixture and applies it ADDITIVELY:
 *   price += increment
 *
 * This is arithmetic Brownian motion (Bachelier) when single-component. Unlike
 * the geometric engine the price may cross zero. Exists alongside gaussian_mixture_model_process to
 * exercise the i_stochastic_process abstraction (we are not hardcoded to the
 * geometric case) and to let the UI contrast engines.
 */
class ORES_ANALYTICS_QUANT_EXPORT arithmetic_gaussian_mixture_model_process final
    : public ores::analytics::quant::domain::i_stochastic_process {
public:
    arithmetic_gaussian_mixture_model_process(std::vector<double> means,
                                              std::vector<double> stdevs,
                                              std::vector<double> weights,
                                              double initial_price,
                                              math::rng_stream stream);

    double next() override;
    double next(double elapsed_ticks) override;
    double next_with_normal(double standard_normal) override;
    bool supports_external_normal() const override;
    bool supports_variable_step() const override;
    double current() const override;
    void set_tail_tilt(double tilt) override;
    void set_volatility_multiplier(double multiplier) override;
    bool supports_volatility_multiplier() const override;

private:
    /// One nominal tick: the old step, unchanged.
    void step_one_tick();
    /// The fraction of a tick left over after the whole ones.
    void step_partial_tick(double part);
    /// One component drawn by its weight, from the stream's own bits.
    int pick_component();
    /// Component k's mean as drawn: scaled about the mixture's mean by the multiplier.
    double mean_of(int k) const;

    /// The mixture as configured, which a tilt starts from.
    math::mixture base_;
    /// The tilt in force. The steps draw from stdevs_, which it sets.
    double tilt_ = 0.0;
    /// The mixture's mean, about which a multiplier scales each component.
    double mixture_mean_ = 0.0;
    /// The volatility multiplier in force; one draws the law exactly as configured.
    double multiplier_ = 1.0;
    std::vector<double> means_;
    std::vector<double> stdevs_;
    std::vector<double> weights_;
    double price_;
    math::rng_stream rng_;
};

}

#endif
