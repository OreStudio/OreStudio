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
#include <cmath>
#include <format>
#include <utility>

namespace ores::synthetic::feed {

namespace {

namespace mm = ores::marketdata::messaging;

auto& derived_ir_lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.api.derived_ir_vol_feed");
    return instance;
}

/// Whether @p id is one the source writes: its own notation, and a quote the notation names.
bool in_ir_notation(const mm::vendor_id& id) {
    return id.id_scheme == derived_ir_id_scheme && id.field == derived_ir_field &&
           parse_derived_ir_external_id(id.external_id).has_value();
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

void derived_ir_vol_feed::set_universe(const std::vector<std::string>& external_ids) {
    universe_.clear();
    ladders_.clear();
    // A currency's cells name its expiries, and two cells of one expiry name it twice: the
    // ladder is the set of them, or the run would measure the same rung twice.
    std::map<std::string, std::set<std::string>> named;
    for (const auto& external : external_ids) {
        const auto id = parse_derived_ir_external_id(external);
        if (!id)
            continue;
        universe_.emplace(external, *id);
        named[id->ccy].insert(id->expiry);
    }
    // A currency is quoted on the expiries its ids name, shortest first: a ladder the catalogue
    // states only one rung of asks the derivation for that rung alone.
    for (const auto& [ccy, expiries] : named)
        ladders_[ccy] =
            derived_ir_expiry_ladder(std::vector<std::string>(expiries.begin(), expiries.end()));
}

mm::adapter_announce_request derived_ir_vol_feed::announcement() const {
    mm::adapter_announce_request request;
    request.adapter_id = source_name_;
    request.provider_code = provider_code_;
    request.universe.reserve(universe_.size());
    for (const auto& [external, id] : universe_)
        request.universe.push_back(
            {std::string(derived_ir_id_scheme), external, std::string(derived_ir_field)});
    return request;
}

mm::adapter_demand_response
derived_ir_vol_feed::answer(const mm::adapter_demand_request& request) const {
    mm::adapter_demand_response response;
    for (const auto& id : request.ids) {
        if (in_ir_notation(id) && universe_.contains(id.external_id))
            response.accepted.push_back(id);
        else
            response.rejected.push_back({id, "unknown"});
    }
    return response;
}

mm::adapter_demand_response derived_ir_vol_feed::demand(const mm::adapter_demand_request& request) {
    auto response = answer(request);
    demanded_.clear();
    for (const auto& id : response.accepted)
        demanded_.insert(id.external_id);
    // An id a party needs for the first time is sent again with the day it already went out, as a
    // vendor sends a new subscriber its last value.
    for (const auto& id : request.image)
        last_sent_.erase(id.external_id);
    return response;
}

std::expected<derived_ir_derivation, std::string>
derived_ir_vol_feed::derive(const std::string& ccy, const std::vector<std::string>& ladder) {
    const auto terms = readers_.terms(ccy);
    if (!terms)
        return std::unexpected(terms.error());
    // Without a model the source cannot carry a term's level to a swaption, so it refuses the
    // currency rather than stating a quote nobody projected.
    const auto model =
        readers_.model ?
            readers_.model(ccy) :
            std::expected<ores::analytics::quant::math::short_rate_projection, std::string>(
                std::unexpected("the source reads no model for a currency"));
    if (!model)
        return std::unexpected(model.error());
    auto run = derive_ir_quotes({.ccy = ccy,
                                 .histories = *terms,
                                 .expiries = ladder,
                                 .model = *model,
                                 .settings = settings_});
    if (!run)
        return std::unexpected(run.error());
    failures_.insert(failures_.end(), run->refusals.begin(), run->refusals.end());
    return *run;
}

std::expected<derived_ir_explanation, std::string>
derived_ir_vol_feed::explain(const std::string& ccy,
                             std::optional<std::chrono::year_month_day> as_of,
                             const derived_ir_readers* readers) const {
    const auto& read = readers != nullptr ? *readers : readers_;
    const auto ladder = ladders_.find(ccy);
    if (ladder == ladders_.end())
        return std::unexpected(std::format("the source quotes no {}", ccy));
    auto terms = read.terms(ccy);
    if (!terms)
        return std::unexpected(terms.error());
    if (as_of)
        for (auto& history : *terms)
            std::erase_if(history.levels, [&](const auto& point) { return point.date > *as_of; });
    if (!read.model)
        return std::unexpected("the source reads no model for a currency");
    const auto model = read.model(ccy);
    if (!model)
        return std::unexpected(model.error());
    auto run = derive_ir_quotes({.ccy = ccy,
                                 .histories = *terms,
                                 .expiries = ladder->second,
                                 .model = *model,
                                 .settings = settings_});
    if (!run)
        return std::unexpected(run.error());
    std::vector<std::string> named;
    for (const auto& history : *terms)
        named.push_back(history.term);
    std::ranges::sort(
        named, {}, [](const std::string& t) { return derived_ir_tenor_years(t).value_or(0.0); });
    return derived_ir_explanation{
        .run = std::move(*run), .model = *model, .expiries = ladder->second, .terms = named};
}

std::vector<mm::adapter_tick>
derived_ir_vol_feed::owed_ticks(const derived_ir_derivation& run,
                                const std::vector<std::string>& owed) const {
    using namespace std::chrono;
    // A quote is stated at the day its histories reach, at the time a publisher fixes.
    const auto stamp =
        std::min<system_clock::time_point>(sys_days{run.as_of} + hours(17), system_clock::now());
    std::vector<mm::adapter_tick> ticks;
    auto sequence = sequence_;
    for (const auto& quote : run.quotes) {
        const auto external = derived_ir_external_id(quote.id);
        if (std::ranges::find(owed, external) == owed.end())
            continue;
        // A cell the run states for a day it has already gone out for is not sent again: the day
        // is compared, not the fact that the cell was sent once, or a party would receive the
        // first day it joined and nothing after it.
        const auto sent = last_sent_.find(external);
        if (sent != last_sent_.end() && sent->second >= run.as_of)
            continue;
        if (!std::isfinite(quote.volatility))
            continue;
        ticks.push_back({.id_scheme = std::string(derived_ir_id_scheme),
                         .external_id = external,
                         .field = std::string(derived_ir_field),
                         .value = std::format("{}", quote.volatility),
                         .vendor_time = stamp,
                         .sequence = sequence++});
    }
    return ticks;
}

std::size_t derived_ir_vol_feed::refresh(std::chrono::year_month_day today,
                                         const publish_fn& publish) {
    failures_.clear();
    // A currency's surface is derived once, however many of its cells are wanted, so the cells
    // still owed are gathered by currency before anything is computed.
    std::map<std::string, std::vector<std::string>> owed;
    std::map<std::string, std::set<std::string>> ladders;
    for (const auto& external : demanded_) {
        const auto found = universe_.find(external);
        if (found == universe_.end())
            continue;
        owed[found->second.ccy].push_back(external);
        ladders[found->second.ccy].insert(found->second.expiry);
    }

    std::size_t sent = 0;
    for (const auto& [ccy, cells] : owed) {
        const auto& named = ladders[ccy];
        const auto run = derive(
            ccy, derived_ir_expiry_ladder(std::vector<std::string>(named.begin(), named.end())));
        if (!run) {
            failures_.push_back(ccy + ": " + run.error());
            continue;
        }
        // A store that holds a day after today states a fixing the calendar has not reached, and
        // no party is sent it.
        if (run->as_of > today) {
            failures_.push_back(
                std::format("{}: the newest day it reaches, {}, is after today", ccy, run->as_of));
            continue;
        }
        if (run->quotes.empty())
            continue;
        for (const auto& tick : owed_ticks(*run, cells)) {
            publish(tick);
            last_sent_.insert_or_assign(tick.external_id, run->as_of);
            ++sent;
            ++sequence_;
        }
    }
    return sent;
}

std::size_t derived_ir_vol_feed::persist() {
    failures_.clear();
    days_held_ = 0;
    if (!store_) {
        failures_.push_back(
            std::format("{}: the source holds no store, so it keeps nothing", source_name_));
        return 0;
    }
    if (ladders_.empty())
        return 0;

    std::size_t written = 0;
    for (const auto& [ccy, ladder] : ladders_) {
        const auto run = derive(ccy, ladder);
        if (!run) {
            failures_.push_back(std::format("{}: {}", ccy, run.error()));
            continue;
        }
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
        // they measured, the ATM the model carried to the pillar, the premium that lifted it and
        // the smile placed on it. The series states the method and the version; these say what
        // this run made of them, and the day says when.
        for (const auto& quote : run->quotes)
            ORES_LOG_SEV(derived_ir_lg(), ores::logging::debug)
                << ccy << ' ' << quote.id.expiry << ' ' << quote.id.term << ' ' << quote.id.strike
                << " on " << run->as_of << ": " << quote.window << " return(s), level "
                << quote.level << ", physical ATM " << quote.atm << ", premium "
                << quote.risk_premium << ", implied ATM " << quote.implied_atm
                << ", normal SABR rho " << quote.shape.rho << " nu " << quote.shape.nu
                << ", volatility " << quote.volatility;
        // The co-terminal triangle is measured, not enforced: a triple outside it is named, and
        // the quotes still go out.
        for (const auto& triple : run->co_terminals)
            ORES_LOG_SEV(derived_ir_lg(),
                         triple.residual > 0.0 ? ores::logging::warn : ores::logging::info)
                << ccy << " co-terminal " << triple.expiry << 'x' << triple.term << " against "
                << triple.expiry << 'x' << triple.first_term << " and " << triple.second_expiry
                << 'x' << triple.second_term << " on " << run->as_of << ": residual "
                << triple.residual;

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
