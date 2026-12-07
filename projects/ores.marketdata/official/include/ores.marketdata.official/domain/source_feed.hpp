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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_SOURCE_FEED_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_SOURCE_FEED_HPP

#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.marketdata.official/domain/fetcher.hpp"
#include "ores.marketdata.official/export.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::marketdata::official::domain {

/**
 * @brief One source the process hosts: its name, which is its adapter id, the catalogue
 * provider it belongs to, the adapter that reads it, and the key of the publisher in that
 * adapter's own notation.
 */
struct hosted_source final {
    std::string source_name;
    std::string provider_code;
    std::string adapter_code;
    std::string key;
    /// The days of history the source sends when an id is first demanded, where it states its
    /// own: a source whose publisher keeps a longer history than the adapter's default, such as
    /// the US Treasury's par yields from 1990. A source that states none takes the adapter's
    /// --backfill-days.
    std::optional<std::uint32_t> backfill_days;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<hosted_source>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"source_name", &hosted_source::source_name},
        ::ores::utility::codec::field{"provider_code", &hosted_source::provider_code},
        ::ores::utility::codec::field{"adapter_code", &hosted_source::adapter_code},
        ::ores::utility::codec::field{"key", &hosted_source::key},
        ::ores::utility::codec::field{"backfill_days", &hosted_source::backfill_days},
    };
}

static_assert(::ores::utility::codec::names_every_member<hosted_source>(),
              "hosted_source has a member its wire shape does not name");

/**
 * @brief The horizon of the dataset that caches a source's history: the dataset, and the date
 * its history reaches.
 *
 * The two travel together because every statement about a horizon names the dataset it came
 * from, and a date alone cannot say which cache a read fell short of.
 */
struct cache_horizon final {
    std::string dataset;
    std::chrono::year_month_day as_of;
};

/**
 * @brief One answer of a publisher as the cache kept it: the body as the publisher sent it, and
 * the first and last day it holds a value of.
 */
struct cached_answer final {
    std::string body;
    std::chrono::year_month_day first_date;
    std::chrono::year_month_day last_date;
};

/**
 * @brief What one source serves, and what it has sent.
 *
 * Its universe is the ids its publisher publishes, in the notation of its fetcher. The
 * demand set narrows it to what the market data service wants. A refresh sends every
 * published value of a demanded id newer than the last it sent, oldest first, and an id it
 * has never sent starts from the backfill window. The store skips what it already holds, so
 * a restart, which forgets what was sent, sends the window again at no cost.
 */
class ORES_MARKETDATA_OFFICIAL_EXPORT source_feed final {
public:
    using publish_fn = std::function<void(const messaging::adapter_tick&)>;
    /**
     * @brief Reads the first cached answer that holds a day from @p from to @p to, or nothing
     * when no answer does. A refusal, such as of a licence whose terms nobody accepted, is the
     * error.
     */
    using cache_read_fn = std::function<std::expected<std::optional<cached_answer>, std::string>(
        std::chrono::year_month_day from, std::chrono::year_month_day to)>;

    source_feed(hosted_source source, fetcher& reader, int backfill_days);

    [[nodiscard]] const hosted_source& source() const {
        return source_;
    }

    /// The fetcher that reads the source's publisher.
    [[nodiscard]] const fetcher& reader() const {
        return reader_;
    }

    /**
     * @brief The dataset that caches this source's history, or nothing when the cache holds
     * none.
     *
     * The cache holds the public FX history of four publishers, so a source of another kind
     * has no cache even where it shares one of their codes.
     */
    [[nodiscard]] std::optional<std::string> cache_dataset() const;

    /**
     * @brief Sets the horizon of the dataset that caches this source: the last day the cache
     * serves. A day after it is read from the publisher. Unset, the source has no cache and an
     * id the store holds nothing of starts at today minus the backfill days.
     */
    void set_horizon(std::optional<cache_horizon> horizon);

    /**
     * @brief The line a read writes: the window it asks for, and the cache horizon it started
     * after, so a reader can tell a gap fetch from a backfill.
     */
    [[nodiscard]] std::string read_statement(std::chrono::year_month_day from,
                                             std::chrono::year_month_day today) const;

    /// Reads the universe from the publisher.
    std::expected<void, std::string> load_universe();

    [[nodiscard]] bool has_universe() const {
        return !universe_.empty();
    }

    [[nodiscard]] messaging::adapter_announce_request announcement() const;

    /// The answer to a demand set: the ids of the universe are accepted, the others rejected.
    [[nodiscard]] messaging::adapter_demand_response
    answer(const messaging::adapter_demand_request& request) const;

    /// How long the store has to take what the feed sent before a demand can call it lost: the
    /// ingest queues what it reads, so the store is behind a fixing that is still on its way.
    static constexpr std::chrono::seconds settle_time{60};
    /// How many times the feed sends an id again without the store taking any of it. A fixing
    /// the store refuses is refused every time, so the feed stops rather than send it for ever.
    static constexpr int resend_limit = 3;

    /**
     * @brief Takes the demand set, so a refresh sends the accepted ids, and the last day the
     * store holds of each, so an id's history starts the day after it.
     *
     * The store is the authority on what it holds. The ingest drops a tick it cannot work
     * through, so a fixing the feed sent is not a fixing the store took. An id is taken as lost
     * when the store stops short of the last day sent, has not moved since the demand before
     * this one, and @c settle_time has passed since the feed last sent anything. Such an id is
     * sent again from where the store stops, at most @c resend_limit times until the store
     * takes a day of it.
     *
     * The settle time runs from the last send of any id, not of the lost one. The ingest works
     * through one queue, so the store may still be behind on an old id while a new one is sent;
     * a feed that keeps sending therefore delays a resend and never brings one forward. The
     * limit counts sends without progress: an id of which the store takes a day starts again
     * at nought, so it is no cap on the sends of an id in all.
     *
     * @return The response, and in @p resent, when given, how many ids are sent again.
     */
    messaging::adapter_demand_response
    demand(const messaging::adapter_demand_request& request,
           std::chrono::steady_clock::time_point now = std::chrono::steady_clock::now(),
           std::size_t* resent = nullptr);

    /**
     * @brief Sends what is new up to @p today through @p publish, and returns how many ticks
     * it sent.
     *
     * An id starts the day after the last day the store holds of it. One the store holds
     * nothing of starts at the cache's first day where the source has a cache, and at the
     * backfill window otherwise. The days up to the horizon are replayed from the answers
     * @p read_cache returns, parsed by the fetcher that parses a live answer, and the later
     * days are read from the publisher.
     */
    std::expected<std::size_t, std::string> refresh(std::chrono::year_month_day today,
                                                    const publish_fn& publish,
                                                    const cache_read_fn& read_cache = {});

    /// The tick a fixing becomes, in the fetcher's notation, stamped at midday UTC of its date.
    [[nodiscard]] messaging::adapter_tick tick_of(const published_fixing& fixing,
                                                  std::uint64_t sequence) const;

private:
    /// The first day of @p id this source still owes the store, or nothing when it owes all
    /// the cache holds.
    [[nodiscard]] std::optional<std::chrono::year_month_day>
    start_of(const std::string& id, std::chrono::year_month_day today) const;

    /// Sends the fixings of demanded ids that the store does not hold yet, oldest first.
    std::size_t send(std::vector<published_fixing> fixings,
                     std::chrono::year_month_day today,
                     const publish_fn& publish);

    hosted_source source_;
    fetcher& reader_;
    int backfill_days_{};
    std::optional<cache_horizon> horizon_;
    std::set<std::string> universe_;
    std::set<std::string> demanded_;
    /// The last day the store holds of each demanded id, as the last demand stated it.
    std::map<std::string, std::chrono::year_month_day> held_;
    std::map<std::string, std::chrono::year_month_day> last_sent_;
    /// When the feed last sent a fixing, or nothing when it has sent none.
    std::optional<std::chrono::steady_clock::time_point> sent_at_;
    /// How many times each id was sent again since the store last took a day of it.
    std::map<std::string, int> resends_;
    /// The last day of each demanded id that no later read can change: the cache's horizon, or
    /// the day before the last one the publisher has stated.
    std::map<std::string, std::chrono::year_month_day> read_through_;
    std::uint64_t sequence_ = 0;
};

}

#endif
