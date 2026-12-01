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
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include "ores.logging/logger.hpp"
#include <algorithm>
#include <format>
#include <utility>

namespace ores::synthetic::feed {

namespace {

auto& derived_ir_lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.api.derived_ir_vol_feed");
    return instance;
}

}

derived_ir_vol_feed::derived_ir_vol_feed(
    std::string source_name,
    std::string provider_code,
    derived_ir_readers readers,
    ores::analytics::quant::math::measurement_settings settings,
    std::optional<derived_ir_store> store)
    : source_name_(std::move(source_name))
    , provider_code_(std::move(provider_code))
    , readers_(std::move(readers))
    , settings_(settings)
    , store_(std::move(store)) {}

void derived_ir_vol_feed::set_universe(std::vector<std::string> currencies,
                                       std::vector<std::string> expiries) {
    currencies_ = std::move(currencies);
    expiries_ = std::move(expiries);
    std::ranges::sort(currencies_);
    currencies_.erase(std::unique(currencies_.begin(), currencies_.end()), currencies_.end());
}

std::size_t derived_ir_vol_feed::persist() {
    failures_.clear();
    days_held_ = 0;
    if (!store_) {
        failures_.push_back(
            std::format("{}: the source holds no store, so it keeps nothing", source_name_));
        return 0;
    }
    if (currencies_.empty())
        return 0;

    std::size_t written = 0;
    for (const auto& ccy : currencies_) {
        const auto terms = readers_.terms(ccy);
        if (!terms) {
            failures_.push_back(std::format("{}: {}", ccy, terms.error()));
            continue;
        }
        const auto model =
            readers_.model ?
                readers_.model(ccy) :
                std::expected<ores::analytics::quant::math::short_rate_projection, std::string>(
                    std::unexpected("the source reads no model for a currency"));
        if (!model) {
            failures_.push_back(std::format("{}: {}", ccy, model.error()));
            continue;
        }
        const auto run = derive_ir_quotes({.ccy = ccy,
                                           .histories = *terms,
                                           .expiries = expiries_,
                                           .model = *model,
                                           .settings = settings_});
        if (!run) {
            failures_.push_back(std::format("{}: {}", ccy, run.error()));
            continue;
        }
        failures_.insert(failures_.end(), run->refusals.begin(), run->refusals.end());
        if (run->quotes.empty())
            continue;

        // A currency's surface is one series and the run states one day, so the series is asked
        // for its day once and every term's points are written together.
        const auto series = store_->ensure_series(ccy);
        if (!series) {
            failures_.push_back(std::format("{}: {}", ccy, series.error()));
            continue;
        }
        const auto held = store_->points_held(ccy, run->as_of);
        if (!held) {
            failures_.push_back(std::format("{}: {}", ccy, held.error()));
            continue;
        }
        if (*held >= run->quotes.size()) {
            ++days_held_;
            continue;
        }

        // What every kept quote was read from and carried by: the returns of its window, the level
        // they measured, and the ATM the model carried to the pillar. The series states the method
        // and the version; these say what this run made of them, and the day says when.
        for (const auto& quote : run->quotes)
            ORES_LOG_SEV(derived_ir_lg(), ores::logging::debug)
                << ccy << ' ' << quote.id.expiry << ' ' << quote.id.term << ' ' << quote.id.strike
                << " on " << run->as_of << ": " << quote.window << " return(s), level "
                << quote.level << ", ATM " << quote.atm << ", volatility " << quote.volatility;

        std::vector<derived_ir_observation> observations;
        observations.reserve(run->quotes.size());
        for (const auto& quote : run->quotes)
            observations.push_back(
                {.id = quote.id, .day = run->as_of, .volatility = quote.volatility});

        const auto kept = store_->write(*series, observations);
        if (!kept) {
            failures_.push_back(std::format("{}: {}", ccy, kept.error()));
            continue;
        }
        written += observations.size();
    }
    return written;
}

}
