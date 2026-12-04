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
#include "ores.marketdata.official/domain/source_feed.hpp"
#include "ores.logging/logger.hpp"
#include <algorithm>
#include <array>
#include <cctype>
#include <chrono>
#include <sstream>
#include <utility>

namespace ores::marketdata::official::domain {

namespace {

auto& source_feed_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.official.domain.source_feed");
    return instance;
}

/// A date as the refusal states it, as the calendar writes it.
std::string text_of(std::chrono::year_month_day date) {
    std::ostringstream text;
    text << date;
    return text.str();
}

/// The dataset the cache holds a publisher's history in: the provider code under
/// marketdata.public_history_.
std::string cache_dataset_code(std::string_view provider_code) {
    std::string code{"marketdata.public_history_"};
    for (const auto letter : provider_code)
        code += static_cast<char>(std::tolower(static_cast<unsigned char>(letter)));
    return code;
}

/// One source the cache holds a snapshot of, named by the pair that identifies it: the dataset
/// its history is cached in, and the fetcher that reads the publisher.
struct cached_source final {
    std::string_view dataset;
    std::string_view adapter_code;
};

/**
 * @brief The sources the cache holds: the public FX history of four publishers, one dataset
 * each.
 *
 * The publisher alone does not name a cache, because two sources share one: the ECB's ESTR
 * series and the Boc's Corra carry the codes of the cached FX sources but are read by their own
 * portals, and they hold no history the cache carries. A source missing from this table has no
 * horizon, so it reads its backfill window rather than skipping years no cache holds.
 */
constexpr std::array<cached_source, 4> cached_sources{{
    {"marketdata.public_history_ecb", "frankfurter"},
    {"marketdata.public_history_imf", "frankfurter"},
    {"marketdata.public_history_boc", "boc_valet_fx"},
    {"marketdata.public_history_tcmb", "frankfurter"},
}};

}

source_feed::source_feed(hosted_source source, fetcher& reader, int backfill_days)
    : source_(std::move(source))
    , reader_(reader)
    , backfill_days_(source_.backfill_days ? static_cast<int>(*source_.backfill_days) :
                                             backfill_days) {}

std::expected<void, std::string> source_feed::load_universe() {
    auto universe = reader_.universe(source_.key);
    if (!universe)
        return std::unexpected(universe.error());
    universe_ = {universe->begin(), universe->end()};
    return {};
}

messaging::adapter_announce_request source_feed::announcement() const {
    messaging::adapter_announce_request request;
    request.adapter_id = source_.source_name;
    request.provider_code = source_.provider_code;
    for (const auto& id : universe_)
        request.universe.push_back(
            {std::string(reader_.id_scheme()), id, std::string(reader_.field())});
    return request;
}

messaging::adapter_demand_response
source_feed::answer(const messaging::adapter_demand_request& request) const {
    messaging::adapter_demand_response response;
    for (const auto& id : request.ids) {
        if (id.id_scheme == reader_.id_scheme() && id.field == reader_.field() &&
            universe_.contains(id.external_id))
            response.accepted.push_back(id);
        else
            response.rejected.push_back({id, "unknown"});
    }
    return response;
}

messaging::adapter_demand_response
source_feed::demand(const messaging::adapter_demand_request& request) {
    auto response = answer(request);
    demanded_.clear();
    for (const auto& id : response.accepted)
        demanded_.insert(id.external_id);
    return response;
}

std::optional<std::string> source_feed::cache_dataset() const {
    auto dataset = cache_dataset_code(source_.provider_code);
    for (const auto& cached : cached_sources)
        if (cached.dataset == dataset && cached.adapter_code == source_.adapter_code)
            return dataset;
    return std::nullopt;
}

void source_feed::set_horizon(std::optional<cache_horizon> horizon) {
    horizon_ = std::move(horizon);
}

std::string source_feed::read_statement(std::chrono::year_month_day from,
                                        std::chrono::year_month_day today) const {
    std::ostringstream line;
    line << "Reading '" << source_.source_name << "', key " << source_.key << ", from " << from
         << " to " << today << ", for " << demanded_.size() << " id(s), ";
    if (horizon_)
        line << "after the cache horizon " << horizon_->as_of << " of " << horizon_->dataset;
    else
        line << "with no cache horizon, so a backfill of " << backfill_days_ << " day(s)";
    return line.str();
}

std::expected<std::size_t, std::string> source_feed::refresh(std::chrono::year_month_day today,
                                                             const publish_fn& publish) {
    using std::chrono::days;
    using std::chrono::sys_days;
    if (demanded_.empty())
        return 0;
    // The cache holds this source's history up to its horizon, so the window starts the day
    // after it: a source with a horizon asks the publisher for the gap, not for the years the
    // cache holds. A horizon ahead of today describes a store the publishers cannot fill yet,
    // so the read is refused rather than asked for a window with no days in it.
    if (horizon_ && horizon_->as_of > today)
        return std::unexpected("The cache horizon " + text_of(horizon_->as_of) + " of dataset '" +
                               horizon_->dataset + "' is ahead of today, " + text_of(today) +
                               ", so no window of '" + source_.source_name + "' is fetched");
    const auto window_start =
        horizon_ ? std::chrono::year_month_day{sys_days{horizon_->as_of} + days{1}} :
                   std::chrono::year_month_day{sys_days{today} - days{backfill_days_}};
    // An id starts after the later of the last day it sent and the last day it was read
    // through, so one that publishes nothing costs a read of a day, not of the window.
    const auto after = [](std::chrono::year_month_day d) {
        return std::chrono::year_month_day{sys_days{d} + days{1}};
    };
    auto from = today;
    for (const auto& id : demanded_) {
        auto start = window_start;
        if (const auto sent = last_sent_.find(id); sent != last_sent_.end())
            start = std::max(start, after(sent->second));
        if (const auto read = read_through_.find(id); read != read_through_.end())
            start = std::max(start, after(read->second));
        from = std::min(from, start);
    }
    if (from > today)
        return 0;

    // Every read of a publisher states the window it asks for and what came back, so a
    // publisher that hangs, times out or answers an error is a line in the log rather than a
    // silence between two polls.
    const auto started = std::chrono::steady_clock::now();
    const auto seconds = [&started] {
        return std::chrono::duration<double>(std::chrono::steady_clock::now() - started).count();
    };
    ORES_LOG_SEV(source_feed_lg(), ores::logging::info) << read_statement(from, today);
    auto fixings = reader_.fixings(source_.key, from, today);
    if (!fixings) {
        ORES_LOG_SEV(source_feed_lg(), ores::logging::warn)
            << "The read of '" << source_.source_name << "', key " << source_.key << ", from "
            << from << " to " << today << " failed in " << seconds() << "s: " << fixings.error();
        return std::unexpected(fixings.error());
    }
    ORES_LOG_SEV(source_feed_lg(), ores::logging::info)
        << "Read " << fixings->size() << " fixing(s) of '" << source_.source_name << "', key "
        << source_.key << ", from " << from << " to " << today << " in " << seconds() << "s";
    std::ranges::stable_sort(*fixings, {}, &published_fixing::date);
    std::size_t sent = 0;
    for (const auto& fixing : *fixings) {
        if (!demanded_.contains(fixing.external_id))
            continue;
        const auto last = last_sent_.find(fixing.external_id);
        if (last != last_sent_.end() && fixing.date <= last->second)
            continue;
        publish(tick_of(fixing, ++sequence_));
        last_sent_.insert_or_assign(fixing.external_id, fixing.date);
        ++sent;
    }
    // Today's value may not be published yet, so a read counts only through yesterday.
    const auto yesterday = std::chrono::year_month_day{sys_days{today} - days{1}};
    for (const auto& id : demanded_)
        read_through_.insert_or_assign(id, yesterday);
    return sent;
}

messaging::adapter_tick source_feed::tick_of(const published_fixing& fixing,
                                             std::uint64_t sequence) const {
    messaging::adapter_tick tick;
    tick.id_scheme = std::string(reader_.id_scheme());
    tick.external_id = fixing.external_id;
    tick.field = std::string(reader_.field());
    tick.value = fixing.value;
    tick.vendor_time = std::chrono::sys_days{fixing.date} + std::chrono::hours(12);
    tick.sequence = sequence;
    return tick;
}

}
