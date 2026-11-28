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
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/messaging/market_observation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/observation_read_operations_protocol.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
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

/// The calendar days one window of a dense history covers. A curve holds one point per pillar and
/// a day, and 120 days of a ladder stay under the ceiling of one reply.
constexpr int chunk_days = 120;

/// The calendar days one window of a sparse history covers: a decade, which is the longest window
/// a reader may ask for, and more than a ladder's points fit in one reply.
constexpr int block_days = 3'660;

/// The calendar days the reads walk back: a day of returns a year, for the longest expiry the
/// ladder states. A window asks for 252 returns a year, and a publisher fixes only on its own
/// business days, so the calendar must be longer than the window it feeds.
constexpr int horizon_days = 365 * 31;

/**
 * The mean reversion the projection runs at, in inverse years.
 *
 * A stated choice and not a calibration: the model's level is the rate the measurement read, and
 * the reconciliation of this parameter with the market is the calibration task's, which reads
 * these quotes. Zero would state a short rate that never returns to its target, and the damping a
 * swap's tenor imposes would then be read through the limit.
 */
constexpr double mean_reversion = 0.05;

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
    , feed_(source_name_,
            provider_code_,
            make_readers(),
            {.model = qm::short_rate_model::hull_white, .mean_reversion = mean_reversion},
            {},
            make_store()) {}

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
        // A currency's terms are read from the swap quote series the store lists. A series is
        // one instrument and one quoting convention, so the walk below reads one convention per
        // series and the reader picks per term; anything that is not a swap rate is not an input
        // of a swaption's volatility, and a derived surface of this source never is.
        series_.clear();
        std::set<std::string> currencies;
        std::set<std::string> seen;
        for (const auto& s : *listed) {
            const auto parsed = datum::oresmd_uri_codec::read(s.oresmd_uri);
            if (!parsed || !parsed->is_series())
                continue;
            if (parsed->type() != datum::instrument_type::ir_swap ||
                parsed->quote() != datum::quote_type::rate)
                continue;
            const auto* ccy = parsed->get<datum::field::ccy>();
            if (ccy == nullptr)
                continue;
            // Several rows can carry one series: the store keeps a series per party, and a
            // version of one row. One read per series is what the walk below wants.
            const auto key =
                s.oresmd_uri + "|" + s.provider_code + "|" + boost::uuids::to_string(s.party_id);
            if (!seen.insert(key).second)
                continue;
            series_.push_back({.ccy = *ccy,
                               .uri = s.oresmd_uri,
                               .provider_code = s.provider_code,
                               .party_id = boost::uuids::to_string(s.party_id),
                               .series_id = boost::uuids::to_string(s.id)});
            currencies.insert(*ccy);
        }
        std::vector<std::string> universe(currencies.begin(), currencies.end());
        std::vector<std::string> ladder;
        ladder.reserve(expiry_labels.size());
        for (const auto label : expiry_labels)
            ladder.emplace_back(label);
        feed_.set_universe(std::move(universe), std::move(ladder));
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' reads " << series_.size() << " swap rate series over "
                                 << currencies.size() << " currenc(ies)";
        return feed_.has_universe();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Cannot read the store's series for '" << source_name_
                                 << "': " << e.what();
        return false;
    }
}

std::expected<std::vector<derived_ir_vol_adapter::read_point>, std::string>
derived_ir_vol_adapter::read_series(const quote_series& series) {
    ores::marketdata::client::market_data_client client(svc_nats_);
    const auto started = clock::now();
    std::vector<read_point> points;
    std::size_t windows = 0;

    const auto take = [&](const mm::get_observation_window_response& window) {
        for (std::size_t i = 0; i < window.coordinates.size(); ++i) {
            const auto named = datum::oresmd_uri_codec::read(window.coordinates[i]);
            if (!named)
                continue;
            const auto* term = named->get<datum::field::term>();
            if (term == nullptr || term->text().empty())
                continue;
            const auto level = ores::platform::numeric::parse_double(window.values[i]);
            if (!level)
                continue;
            points.push_back({.day = year_month_day{std::chrono::floor<std::chrono::days>(
                                  window.observed_at[i])},
                              .term = term->text(),
                              .level = *level});
        }
    };
    const auto read =
        [&](year_month_day to,
            int days) -> std::expected<mm::get_observation_window_response, std::string> {
        ++windows;
        return client.get_observation_window({.item = series.uri,
                                              .provider_code = series.provider_code,
                                              .party_id = series.party_id,
                                              .to = to,
                                              .days = days});
    };

    // The history is read a decade at a time, from today back to the horizon the longest expiry
    // needs. A decade of one ladder's points fits in one reply; a decade of a dense history does
    // not, and a reader that pages it in days answers that instead. A decade with no points is a
    // decade the series does not reach, and the walk moves to the one before it.
    const auto today =
        year_month_day{std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now())};
    for (int back = 0; back < horizon_days; back += block_days) {
        const auto to = year_month_day{std::chrono::sys_days{today} - std::chrono::days{back}};
        const auto whole = read(to, block_days);
        if (whole) {
            take(*whole);
            continue;
        }
        ORES_LOG_SEV(lg(), debug) << "The decade to " << to << " of '" << series.uri
                                  << "' is read a window at a time: " << whole.error();
        for (int day = 0; day < block_days; day += chunk_days) {
            const auto end = year_month_day{std::chrono::sys_days{to} - std::chrono::days{day}};
            const auto chunk = read(end, chunk_days);
            if (!chunk)
                return std::unexpected(chunk.error());
            take(*chunk);
        }
    }

    const auto took = std::chrono::duration<double>(clock::now() - started).count();
    ++series_read_;
    points_read_ += points.size();
    seconds_read_ += took;
    ORES_LOG_SEV(lg(), debug) << "Read " << points.size() << " point(s) of '" << series.uri
                              << "' in " << windows << " window(s) in " << took << "s";
    return points;
}

std::expected<std::vector<feed::derived_ir_history>, std::string>
derived_ir_vol_adapter::terms_of(const std::string& ccy) {
    // Per term, per series: the levels of every day the series states that term at. A day a
    // series states twice is a correction, and the point read last is the one it holds now.
    std::map<std::string, std::map<std::string, std::map<year_month_day, double>>> by_term;
    std::set<std::string> read;
    for (const auto& series : series_) {
        if (series.ccy != ccy)
            continue;
        const auto points = read_series(series);
        if (!points) {
            ORES_LOG_SEV(lg(), warn) << "Cannot read the swap rate series '" << series.uri
                                     << "' of " << ccy << ": " << points.error();
            continue;
        }
        read.insert(series.uri + "|" + series.party_id);
        for (const auto& point : *points)
            by_term[point.term][series.uri + "|" + series.party_id][point.day] = point.level;
    }
    if (read.empty())
        return std::unexpected(std::format("the store holds no swap rate series for {}", ccy));
    if (by_term.empty())
        return std::unexpected(
            std::format("the swap rate series of {} hold no point that names a term", ccy));

    // One series states a term: where the store holds more than one, the one covering the most
    // days states it, so the choice does not depend on the order the store listed them in. The
    // key breaks a tie, so two runs over one store read the same series.
    std::vector<std::string> terms;
    terms.reserve(by_term.size());
    history_storage_.clear();
    history_storage_.reserve(by_term.size());
    for (const auto& [term, conventions] : by_term) {
        const auto best = std::ranges::max_element(conventions, [](const auto& a, const auto& b) {
            return a.second.size() != b.second.size() ? a.second.size() < b.second.size() :
                                                        a.first > b.first;
        });
        std::vector<qm::dated_level> levels;
        levels.reserve(best->second.size());
        for (const auto& [day, level] : best->second)
            levels.push_back({.date = day, .level = level});
        terms.push_back(term);
        history_storage_.push_back(std::move(levels));
    }

    // The spans are taken once every buffer is in place, so a later term's storage growing the
    // vector cannot leave an earlier term's span pointing at nothing.
    std::vector<feed::derived_ir_history> histories;
    histories.reserve(terms.size());
    for (std::size_t i = 0; i < terms.size(); ++i)
        histories.push_back({.term = terms[i], .levels = history_storage_[i]});
    return histories;
}

feed::derived_ir_readers derived_ir_vol_adapter::make_readers() {
    return {.terms = [this](const std::string& ccy) { return terms_of(ccy); }};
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
        .points_held = [this](const std::string& series_id,
                              const std::string& ccy,
                              year_month_day day) -> std::expected<std::size_t, std::string> {
            const auto party = system_party();
            if (!party)
                return std::unexpected(party.error());
            (void)series_id;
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
    series_read_ = 0;
    points_read_ = 0;
    seconds_read_ = 0.0;
    const auto started = clock::now();
    last_written_ = feed_.persist();
    const auto took = std::chrono::duration<double>(clock::now() - started).count();
    for (const auto& failure : feed_.failures())
        ORES_LOG_SEV(lg(), debug) << "The derived interest rate source left out " << failure;
    // A run states its outcome every time, and not only when it writes: a source that keeps
    // nothing because no history reaches a window is the ordinary state of a fresh store, and a
    // person reading the log has to be able to tell it from a source that is failing.
    if (last_written_ > 0)
        ORES_LOG_SEV(lg(), info) << "Kept " << last_written_
                                 << " derived interest rate quote(s) of '" << source_name_
                                 << "' in " << took << "s, over " << feed_.days_already_held()
                                 << " day(s) already held, leaving out " << feed_.failures().size()
                                 << ": read " << series_read_ << " series, " << points_read_
                                 << " point(s) in " << seconds_read_ << "s";
    else if (feed_.days_already_held() > 0)
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' kept nothing in " << took << "s: the day it states was "
                                 << "already held for " << feed_.days_already_held()
                                 << " currenc(ies)";
    else if (feed_.failures().empty())
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' had nothing to state in " << took << "s";
    else
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' kept nothing in " << took << "s, leaving out "
                                 << feed_.failures().size()
                                 << ", the first: " << feed_.failures().front();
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
