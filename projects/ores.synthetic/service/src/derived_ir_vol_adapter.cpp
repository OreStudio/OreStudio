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
#include "derived_ir_vol_adapter.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/messaging/fixing_read_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/market_observation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/observation_read_operations_protocol.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_process_parameter_value_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/yield_curve_process_parameter_definition_repository.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.utility/version/version.hpp"
#include <boost/uuid/name_generator.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <array>
#include <format>
#include <map>
#include <optional>
#include <set>
#include <string_view>
#include <utility>

namespace ores::synthetic::service {

using namespace ores::logging;
using clock = std::chrono::steady_clock;
using std::chrono::year_month_day;
namespace qm = ores::analytics::quant::math;
namespace datum = ores::marketdata::datum;
namespace mm = ores::marketdata::messaging;

namespace {

/// The expiries the source quotes: the ladder the market states for a swaption surface, from the
/// shortest to the longest. The source states every one of them and refuses by name those it
/// cannot measure, which is what tells a person whether the ladder or the history is short.
constexpr std::array<std::string_view, 12> expiry_labels{
    "1M", "3M", "6M", "1Y", "2Y", "3Y", "5Y", "7Y", "10Y", "15Y", "20Y", "30Y"};

/// The calendar days one read of a fixing history covers: a decade, the widest window the store
/// answers.
constexpr int fixing_window_days = 3'660;

/// The reach of the reads: four decades. The ladder's longest expiry is thirty years and its window
/// asks for 252 returns a year, but a publisher fixes on its own business days, about 250 a year
/// for the US Treasury, so thirty calendar years hold too few returns and a fourth decade is read.
/// A series that does not reach that far stops at its first empty decade.
constexpr int fixing_reads = 4;

/// The government par yield curves a currency's terms are read from first, where the store holds
/// one: a published history of the currency's own rates is the market itself.
constexpr std::array<std::pair<std::string_view, std::string_view>, 1> government_curves{
    {{"US-TREASURY", "USD"}}};

/// A rate's place in the order its terms are read in: a government par yield first, then the
/// swap rate its administrator fixes. Nothing for a fixing that states no term's rate.
std::optional<std::pair<std::string, int>> term_source_of(const datum::market_index& index) {
    if (index.family() == datum::index_family::cmb)
        for (const auto& [curve, ccy] : government_curves)
            if (index.subject() == curve)
                return std::pair{std::string(ccy), 0};
    if (index.family() == datum::index_family::swap && index.get("tag") == nullptr)
        return std::pair{index.subject(), 1};
    return std::nullopt;
}

/// An id read from text, or nothing for text that is not one.
std::optional<boost::uuids::uuid> id_of(const std::string& text) {
    try {
        return boost::uuids::string_generator{}(text);
    } catch (const std::exception&) {
        return std::nullopt;
    }
}

}

derived_ir_vol_adapter::derived_ir_vol_adapter(ores::nats::service::nats_client& svc_nats,
                                               const ores::database::context& db_ctx,
                                               std::string source_name,
                                               std::string provider_code,
                                               derived_ir_vol_timing timing)
    : svc_nats_(svc_nats)
    , db_ctx_(db_ctx)
    , source_name_(std::move(source_name))
    , provider_code_(std::move(provider_code))
    , timing_(timing)
    // The readers and the store capture this and run only once the loop starts, after every
    // member they use is built; feed_ is declared after all of them.
    , feed_(source_name_, provider_code_, make_readers(), {}, make_store()) {}

derived_ir_vol_adapter::~derived_ir_vol_adapter() {
    stop();
}

std::expected<std::string, std::string> derived_ir_vol_adapter::system_party() {
    if (!system_party_) {
        ores::refdata::repository::party_repository parties;
        const auto system = parties.read_system_party(db_ctx_, db_ctx_.tenant_id().to_string());
        if (system.empty())
            return std::unexpected("the tenant has no system party");
        system_party_ = boost::uuids::to_string(system.front().id);
    }
    return *system_party_;
}

bool derived_ir_vol_adapter::load_universe() {
    try {
        ores::marketdata::client::market_data_client client(svc_nats_);
        const auto listed = client.list_series();
        if (!listed) {
            ORES_LOG_SEV(lg(), warn) << "Cannot read the store's series for '" << source_name_
                                     << "': " << listed.error();
            return false;
        }
        // A currency's terms are the fixing series of its terms' own rates. Several rows carry one
        // series, a version or a party each, and one read per series and provider is enough.
        series_.clear();
        std::set<std::string> seen;
        std::map<std::string, int> best_rank;
        for (const auto& s : *listed) {
            const auto index = datum::oresmd_uri_codec::read_index(s.oresmd_uri);
            if (!index)
                continue;
            const auto source = term_source_of(*index);
            const auto* term = index->get("tenor");
            if (!source || term == nullptr || !feed::derived_ir_tenor_years(*term))
                continue;
            if (!seen.insert(s.oresmd_uri + "|" + s.provider_code).second)
                continue;
            series_.push_back({.ccy = source->first,
                               .term = *term,
                               .rank = source->second,
                               .uri = s.oresmd_uri,
                               .provider_code = s.provider_code});
            const auto [at, inserted] = best_rank.emplace(source->first, source->second);
            if (!inserted)
                at->second = std::min(at->second, source->second);
        }
        // A currency reads its terms from its first source alone, so they reach one day: a surface
        // whose terms came from two sources would state two days as one.
        // A currency with a government curve reads that curve and no other: its swap rates are
        // the run's own simulation, and reading them while the curve is still loading would state
        // a surface of the wrong market under the currency's newest day. It waits instead.
        for (const auto& [curve, ccy] : government_curves) {
            const auto found = best_rank.find(std::string(ccy));
            if (found == best_rank.end() || found->second == 0)
                continue;
            ORES_LOG_SEV(lg(), info)
                << "The derived interest rate source waits for the " << curve << " fixings of "
                << ccy << ", which the store does not hold yet";
            best_rank.erase(found);
        }
        std::erase_if(series_, [&](const auto& s) {
            const auto rank = best_rank.find(s.ccy);
            return rank == best_rank.end() || s.rank != rank->second;
        });

        std::vector<std::string> universe;
        for (const auto& [ccy, rank] : best_rank)
            universe.push_back(ccy);
        std::vector<std::string> ladder;
        ladder.reserve(expiry_labels.size());
        for (const auto label : expiry_labels)
            ladder.emplace_back(label);
        feed_.set_universe(std::move(universe), std::move(ladder));
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' reads " << series_.size() << " term fixing series over "
                                 << best_rank.size() << " currenc(ies)";
        return feed_.has_universe();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Cannot read the store's series for '" << source_name_
                                 << "': " << e.what();
        return false;
    }
}

std::expected<std::vector<qm::dated_level>, std::string>
derived_ir_vol_adapter::read_fixings(const term_series& series) {
    const auto party = system_party();
    if (!party)
        return std::unexpected(party.error());
    // A service's own session holds no party, so the read goes delegated and names the system
    // party, whose fixings these are.
    auto delegated = svc_nats_.with_delegation({});
    ores::marketdata::client::market_data_client client(delegated);
    const auto started = clock::now();

    // Three decades, a decade a read, newest first; a decade the series does not reach is empty.
    std::map<year_month_day, double> days;
    const auto today =
        year_month_day{std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now())};
    for (int read = 0; read < fixing_reads; ++read) {
        const auto to = year_month_day{std::chrono::sys_days{today} -
                                       std::chrono::days{read * fixing_window_days}};
        const auto window = client.get_fixing_window({.item = series.uri,
                                                      .provider_code = series.provider_code,
                                                      .party_id = *party,
                                                      .to = to,
                                                      .days = fixing_window_days});
        if (!window)
            return std::unexpected(window.error());
        // A decade the series does not reach holds nothing, and neither does any before it.
        if (window->dates.empty())
            break;
        for (std::size_t i = 0; i < window->dates.size() && i < window->values.size(); ++i)
            if (const auto level = ores::platform::numeric::parse_double(window->values[i]))
                days.insert_or_assign(window->dates[i], *level);
    }

    std::vector<qm::dated_level> levels;
    levels.reserve(days.size());
    for (const auto& [day, level] : days)
        levels.push_back({.date = day, .level = level});
    read_.series += 1;
    read_.points += levels.size();
    read_.seconds += std::chrono::duration<double>(clock::now() - started).count();
    return levels;
}

std::expected<std::vector<feed::derived_ir_history>, std::string>
derived_ir_vol_adapter::terms_of(const std::string& ccy) {
    std::vector<feed::derived_ir_history> histories;
    std::vector<std::string> items;
    for (const auto& series : series_) {
        if (series.ccy != ccy)
            continue;
        // A surface with a hole where a term failed to read would be stated as whole, so a term
        // that cannot be read refuses the currency's day, by name.
        auto levels = read_fixings(series);
        if (!levels)
            return std::unexpected(std::format("the fixings of {} from {} cannot be read: {}",
                                               series.uri,
                                               series.provider_code,
                                               levels.error()));
        items.push_back(series.uri + " (" + series.provider_code + ")");
        histories.push_back({.term = series.term, .levels = std::move(*levels)});
    }
    if (histories.empty())
        return std::unexpected(std::format("the store holds no term fixing of {}", ccy));
    std::string read;
    for (const auto& item : items)
        read += (read.empty() ? "" : ", ") + item;
    ORES_LOG_SEV(lg(), info) << "The derived interest rate source reads " << ccy << " from "
                             << read;
    return histories;
}

std::expected<qm::short_rate_projection, std::string>
derived_ir_vol_adapter::model_of(const std::string& ccy) {
    namespace repo = ores::synthetic::repository;
    // The curve that discounts the currency runs the process its rates move by: the one that
    // starts with the service, or any that can, the first by id where two tie.
    std::vector<ores::synthetic::domain::ir_curve_generation_config> curves;
    for (auto& cfg : repo::ir_curve_generation_config_repository{}.read_latest(db_ctx_))
        if (cfg.currency_code == ccy && cfg.enabled && cfg.rate_source == "process" &&
            feed::ir_curve_discounts_its_currency(cfg))
            curves.push_back(std::move(cfg));
    if (curves.empty())
        return std::unexpected(std::format("no curve that runs a process discounts {}", ccy));
    std::ranges::sort(curves, [](const auto& a, const auto& b) {
        return a.auto_start != b.auto_start ? a.auto_start : a.id < b.id;
    });
    const auto& curve = curves.front();
    std::map<boost::uuids::uuid, std::string> names;
    for (const auto& d : repo::yield_curve_process_parameter_definition_repository{}.read_latest(
             ores::database::service::tenant_context::with_system_tenant(db_ctx_)))
        names.emplace(d.id, d.parameter_name);
    std::map<std::string, double> values;
    for (const auto& v :
         repo::ir_curve_generation_config_process_parameter_value_repository{}.read_latest(db_ctx_))
        if (v.config_id == curve.id)
            if (const auto name = names.find(v.parameter_definition_id); name != names.end())
                values.emplace(name->second, v.parameter_value);
    auto model = feed::short_rate_projection_of(curve.process_type, values);
    if (!model)
        return std::unexpected(std::format("the curve {}: {}", curve.source_name, model.error()));
    return *model;
}

feed::derived_ir_readers derived_ir_vol_adapter::make_readers() {
    return {.terms = [this](const std::string& ccy) { return terms_of(ccy); },
            .model = [this](const std::string& ccy) { return model_of(ccy); }};
}

feed::derived_ir_store derived_ir_vol_adapter::make_store() {
    return {
        .ensure_series = [this](const std::string& ccy) -> std::expected<std::string, std::string> {
            const auto party = system_party();
            if (!party)
                return std::unexpected(party.error());
            const auto party_id = id_of(*party);
            if (!party_id)
                return std::unexpected("the system party is not an id");
            const auto uri = feed::derived_ir_series_uri(ccy);
            ores::marketdata::client::market_data_client client(svc_nats_);
            const auto listed = client.list_series_of_provider(provider_code_);
            if (!listed)
                return std::unexpected(listed.error());
            for (const auto& s : *listed)
                if (s.oresmd_uri == uri && boost::uuids::to_string(s.party_id) == *party)
                    return boost::uuids::to_string(s.id);
            const auto written = client.put_series(
                {.id = boost::uuids::name_generator_sha1(feed::derived_ir_method_id())(uri + "|" +
                                                                                       *party),
                 .party_id = *party_id,
                 .oresmd_uri = uri,
                 .provider_code = provider_code_,
                 .series_subclass = "volatility",
                 .derivation_kind = std::string(feed::ir_vol_derivation().code),
                 .derivation_config_id = feed::derived_ir_method_id(),
                 .derivation_config_version = feed::ir_vol_derivation().version},
                {.reason_code = "system.new_record",
                 .commentary = "The series the derived interest rate quotes are kept under"});
            if (!written)
                return std::unexpected(written.error());
            return boost::uuids::to_string(written->id);
        },
        .points_held = [this](const std::string& ccy,
                              year_month_day day) -> std::expected<std::size_t, std::string> {
            const auto party = system_party();
            if (!party)
                return std::unexpected(party.error());
            ores::marketdata::client::market_data_client client(svc_nats_);
            const auto window =
                client.get_observation_window({.item = feed::derived_ir_series_uri(ccy),
                                               .provider_code = provider_code_,
                                               .party_id = *party,
                                               .to = day,
                                               .days = 1});
            if (!window)
                return std::unexpected(window.error());
            return window->coordinates.size();
        },
        .write = [this](const std::string& series_id,
                        const std::vector<feed::derived_ir_observation>& observations)
            -> std::expected<void, std::string> {
            const auto party = system_party();
            if (!party)
                return std::unexpected(party.error());
            const auto party_id = id_of(*party);
            const auto series = id_of(series_id);
            if (!party_id || !series)
                return std::unexpected("the party or the series is not an id");
            ores::marketdata::client::market_data_client client(svc_nats_);
            boost::uuids::random_generator ids;
            std::vector<mm::market_observation_write> batch;
            const auto flush = [&]() -> std::expected<void, std::string> {
                if (batch.empty())
                    return {};
                const auto stored =
                    client.put_observations(batch,
                                            {.reason_code = "system.new_record",
                                             .commentary = "Derived interest rate volatility"});
                batch.clear();
                if (!stored)
                    return std::unexpected(stored.error());
                return {};
            };
            for (const auto& observation : observations) {
                if (batch.size() == ores::utility::domain::max_batch_size)
                    if (const auto r = flush(); !r)
                        return r;
                batch.push_back({.id = ids(),
                                 .party_id = *party_id,
                                 .series_id = *series,
                                 .observation_datetime = std::chrono::sys_days{observation.day} +
                                                         std::chrono::hours(17),
                                 .oresmd_uri = feed::derived_ir_quote_uri(observation.id),
                                 .value = std::format("{}", observation.volatility),
                                 .source = provider_code_,
                                 // The source serves no catalogue feed, so no feed is metered
                                 // for these quotes and no entitlement names one.
                                 .feed_id = boost::uuids::nil_uuid()});
            }
            return flush();
        }};
}

void derived_ir_vol_adapter::refresh() {
    if (!load_universe()) {
        next_refresh_ = clock::now() + timing_.retry_interval;
        return;
    }
    read_ = {};
    const auto started = clock::now();
    last_written_ = feed_.persist();
    const auto took = std::chrono::duration<double>(clock::now() - started).count();
    for (const auto& failure : feed_.failures())
        ORES_LOG_SEV(lg(), debug) << "The derived interest rate source left out " << failure;

    // One line states every run, whatever it did: what it kept, how many days it found already
    // held, what it left out, and what the read cost. A source that keeps nothing has two ordinary
    // readings -- the day is already kept, or the histories state no cell -- and a person reading
    // the log must be able to tell them apart from a source that is failing.
    std::string outcome = last_written_ > 0 ? std::format("kept {} quote(s)", last_written_) :
                                              std::string("kept nothing");
    outcome +=
        std::format(" in {:.1f}s, over {} day(s) already held", took, feed_.days_already_held());
    if (!feed_.failures().empty())
        outcome += std::format(
            ", leaving out {} (the first: {})", feed_.failures().size(), feed_.failures().front());
    outcome += std::format(
        "; read {} series, {} point(s) in {:.1f}s", read_.series, read_.points, read_.seconds);
    ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                             << "': " << outcome;

    // A refresh that kept nothing may be a market with no new day, or a store that could not be
    // written. The first is the ordinary case, so the next attempt is a refresh away either way
    // and the line above says which it was.
    next_refresh_ = clock::now() + timing_.refresh_interval;
}

void derived_ir_vol_adapter::start() {
    ORES_LOG_SEV(lg(), info) << "Starting the derived interest rate source '" << source_name_
                             << "', kept under provider '" << provider_code_ << "'";
    thread_ = std::thread(&derived_ir_vol_adapter::loop, this);
}

void derived_ir_vol_adapter::stop() {
    stop_.store(true, std::memory_order_relaxed);
    if (thread_.joinable())
        thread_.join();
}

void derived_ir_vol_adapter::loop() {
    constexpr auto slice = std::chrono::milliseconds(100);
    auto next = clock::now();
    while (!stop_.load(std::memory_order_relaxed)) {
        const auto now = clock::now();
        if (now >= next) {
            try {
                next = clock::now();
                refresh();
                next = next_refresh_;
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn)
                    << "Failed to refresh '" << source_name_ << "': " << e.what();
                next = clock::now() + timing_.retry_interval;
            }
        }
        std::this_thread::sleep_for(slice);
    }
}

}
