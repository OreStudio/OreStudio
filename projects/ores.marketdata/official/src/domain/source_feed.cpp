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
#include <optional>
#include <sstream>
#include <string>
#include <utility>
#include <vector>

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
 * @brief The sources the cache holds: the public FX history of four publishers and the US
 * Treasury's par yield curve, one dataset each.
 *
 * The publisher alone does not name a cache, because two sources share one: the ECB's ESTR
 * series and the Boc's Corra carry the codes of the cached FX sources but are read by their own
 * portals, and they hold no history the cache carries. A source missing from this table has no
 * horizon, so it reads its backfill window rather than skipping years no cache holds.
 */
constexpr std::array<cached_source, 5> cached_sources{{
    {"marketdata.public_history_ecb", "frankfurter"},
    {"marketdata.public_history_imf", "frankfurter"},
    {"marketdata.public_history_boc", "boc_valet_fx"},
    {"marketdata.public_history_tcmb", "frankfurter"},
    {"marketdata.public_history_ustreasury", "fred_cmt"},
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
source_feed::demand(const messaging::adapter_demand_request& request,
                    std::chrono::steady_clock::time_point now,
                    std::size_t* resent) {
    auto response = answer(request);
    demanded_.clear();
    for (const auto& id : response.accepted)
        demanded_.insert(id.external_id);
    const auto before = std::exchange(held_, {});
    for (const auto& held : request.held_through)
        if (held.id.id_scheme == reader_.id_scheme() && held.id.field == reader_.field() &&
            demanded_.contains(held.id.external_id))
            held_.insert_or_assign(held.id.external_id, held.date);

    const auto day_of = [](const auto& days, const std::string& id) {
        const auto found = days.find(id);
        return found == days.end() ? std::nullopt : std::optional{found->second};
    };
    const bool settled = sent_at_ && now - *sent_at_ >= settle_time;
    std::size_t lost = 0;
    for (auto sent = last_sent_.begin(); sent != last_sent_.end();) {
        const auto& id = sent->first;
        const auto held = day_of(held_, id);
        if (!demanded_.contains(id) || (held && *held >= sent->second)) {
            resends_.erase(id);
            ++sent;
            continue;
        }
        if (held != day_of(before, id))
            resends_.erase(id);
        else if (settled && resends_[id] < resend_limit) {
            ++resends_[id];
            ++lost;
            read_through_.erase(id);
            sent = last_sent_.erase(sent);
            continue;
        }
        ++sent;
    }
    if (resent)
        *resent = lost;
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

std::optional<std::chrono::year_month_day>
source_feed::start_of(const std::string& id, std::chrono::year_month_day today) const {
    using std::chrono::days;
    using std::chrono::sys_days;
    const auto after = [](std::chrono::year_month_day d) {
        return std::chrono::year_month_day{sys_days{d} + days{1}};
    };
    // The store is the only party that knows what it holds, so an id it holds starts the day
    // after its last day. One it holds nothing of starts where the history does: the cache's
    // first day, or the backfill window of a source with no cache.
    std::optional<std::chrono::year_month_day> start;
    if (const auto held = held_.find(id); held != held_.end())
        start = after(held->second);
    else if (!horizon_)
        start = std::chrono::year_month_day{sys_days{today} - days{backfill_days_}};
    // An id starts after the later of the last day it sent and the last day its publisher has
    // settled, so one that publishes nothing costs a read of the open days, not of the window.
    for (const auto* seen : {&last_sent_, &read_through_})
        if (const auto found = seen->find(id); found != seen->end())
            start = start ? std::max(*start, after(found->second)) : after(found->second);
    return start;
}

std::size_t source_feed::send(std::vector<published_fixing> fixings,
                              std::chrono::year_month_day today,
                              const publish_fn& publish) {
    std::ranges::stable_sort(fixings, {}, &published_fixing::date);
    std::size_t sent = 0;
    for (const auto& fixing : fixings) {
        if (!demanded_.contains(fixing.external_id))
            continue;
        if (const auto start = start_of(fixing.external_id, today); start && fixing.date < *start)
            continue;
        publish(tick_of(fixing, ++sequence_));
        last_sent_.insert_or_assign(fixing.external_id, fixing.date);
        ++sent;
    }
    if (sent > 0)
        sent_at_ = std::chrono::steady_clock::now();
    return sent;
}

std::expected<std::size_t, std::string> source_feed::refresh(std::chrono::year_month_day today,
                                                             const publish_fn& publish,
                                                             const cache_read_fn& read_cache) {
    using std::chrono::days;
    using std::chrono::sys_days;
    if (demanded_.empty())
        return 0;
    // A horizon ahead of today describes a cache the publishers cannot have filled yet, so
    // the read is refused rather than trusted.
    if (horizon_ && horizon_->as_of > today)
        return std::unexpected("The cache horizon " + text_of(horizon_->as_of) + " of dataset '" +
                               horizon_->dataset + "' is ahead of today, " + text_of(today) +
                               ", so no window of '" + source_.source_name + "' is fetched");
    // The window starts at the earliest day any demanded id still owes; nothing means an id
    // owes the whole cache.
    std::optional<std::chrono::year_month_day> from = today;
    for (const auto& id : demanded_) {
        const auto start = start_of(id, today);
        if (!start) {
            from = std::nullopt;
            break;
        }
        from = std::min(*from, *start);
    }

    std::size_t sent = 0;
    const auto started = std::chrono::steady_clock::now();
    const auto seconds = [&started] {
        return std::chrono::duration<double>(std::chrono::steady_clock::now() - started).count();
    };

    // The days up to the horizon are the cache's. Each answer is parsed by the fetcher that
    // parses a live one and sent as it is read, so a replay holds one answer at a time.
    if (horizon_ && (!from || *from <= horizon_->as_of)) {
        if (!read_cache)
            return std::unexpected("'" + source_.source_name + "' owes days up to the cache " +
                                   "horizon of '" + horizon_->dataset +
                                   "' and has no reader of the cache");
        auto cursor = from.value_or(std::chrono::year_month_day{
            std::chrono::year{1900}, std::chrono::January, std::chrono::day{1}});
        std::size_t answers = 0;
        std::size_t replayed = 0;
        while (cursor <= horizon_->as_of) {
            auto answer = read_cache(cursor, horizon_->as_of);
            if (!answer)
                return std::unexpected(answer.error());
            if (!*answer)
                break;
            auto fixings = reader_.parse(source_.key, (*answer)->body);
            if (!fixings)
                return std::unexpected("A cached answer of '" + horizon_->dataset + "' from " +
                                       text_of((*answer)->first_date) +
                                       " does not parse: " + fixings.error());
            std::erase_if(*fixings, [&](const published_fixing& f) {
                return f.date < cursor || f.date > horizon_->as_of;
            });
            replayed += send(std::move(*fixings), today, publish);
            ++answers;
            // An answer always ends on or after the day asked for, so the cursor moves on.
            cursor = std::chrono::year_month_day{sys_days{(*answer)->last_date} + days{1}};
        }
        ORES_LOG_SEV(source_feed_lg(), ores::logging::info)
            << "Replayed " << replayed << " fixing(s) of '" << source_.source_name << "' from "
            << answers << " cached answer(s) of " << horizon_->dataset << " up to the horizon "
            << horizon_->as_of << " in " << seconds() << "s";
        sent += replayed;
        // The cache is read through its horizon for every id, so an id it holds no value of
        // is not replayed again on the next poll.
        for (const auto& id : demanded_) {
            auto& through = read_through_[id];
            through = std::max(through, horizon_->as_of);
        }
        from = std::chrono::year_month_day{sys_days{horizon_->as_of} + days{1}};
    }
    if (!from || *from > today)
        return sent;

    // Every read of a publisher states the window it asks for and what came back, so a
    // publisher that hangs, times out or answers an error is a line in the log rather than a
    // silence between two polls.
    ORES_LOG_SEV(source_feed_lg(), ores::logging::info) << read_statement(*from, today);
    auto fixings = reader_.fixings(source_.key, *from, today);
    if (!fixings) {
        ORES_LOG_SEV(source_feed_lg(), ores::logging::warn)
            << "The read of '" << source_.source_name << "', key " << source_.key << ", from "
            << *from << " to " << today << " failed in " << seconds() << "s: " << fixings.error();
        return std::unexpected(fixings.error());
    }
    ORES_LOG_SEV(source_feed_lg(), ores::logging::info)
        << "Read " << fixings->size() << " fixing(s) of '" << source_.source_name << "', key "
        << source_.key << ", from " << *from << " to " << today << " in " << seconds() << "s";
    // Only the publisher says how far it has published: a rate is stated hours or days after
    // its date, and a weekend or a holiday widens that. The last day it states for any id is
    // therefore still open, because another id of that day may follow, and every day before it
    // is settled. An answer that states nothing settles nothing, and a value dated after today
    // settles no day past today, because the days between are still to come.
    std::optional<std::chrono::year_month_day> stated_through;
    for (const auto& fixing : *fixings) {
        const auto stated = std::min(fixing.date, today);
        stated_through = stated_through ? std::max(*stated_through, stated) : stated;
    }
    sent += send(std::move(*fixings), today, publish);
    if (stated_through) {
        const auto settled = std::chrono::year_month_day{sys_days{*stated_through} - days{1}};
        for (const auto& id : demanded_) {
            auto& through = read_through_.try_emplace(id, settled).first->second;
            through = std::max(through, settled);
        }
    }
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
