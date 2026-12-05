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
#include "ores.marketdata.official/app/official_adapter.hpp"
#include "ores.dq.api/messaging/dataset_protocol.hpp"
#include "ores.dq.api/messaging/publish_datasets_protocol.hpp"
#include "ores.marketdata.api/domain/adapter_subjects.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.nats/service/refusal.hpp"
#include "ores.platform/concurrency/backoff.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/version/version.hpp"
#include <algorithm>
#include <optional>
#include <span>
#include <stdexcept>
#include <utility>

namespace ores::marketdata::official::app {

using namespace ores::logging;
using clock = std::chrono::steady_clock;
namespace subjects = ores::marketdata::domain;

official_adapter::official_adapter(ores::nats::service::client& nats,
                                   std::vector<domain::hosted_source> sources,
                                   const std::vector<domain::fetcher*>& fetchers,
                                   int backfill_days,
                                   adapter_timing timing,
                                   ores::nats::service::nats_client* session)
    : nats_(nats)
    , session_(session)
    , timing_(timing) {
    for (auto it = fetchers.begin(); it != fetchers.end(); ++it) {
        const auto code = (*it)->adapter_code();
        if (std::ranges::any_of(it + 1, fetchers.end(), [&](const domain::fetcher* f) {
                return f->adapter_code() == code;
            }))
            throw std::invalid_argument("Two fetchers serve the adapter '" + std::string(code) +
                                        "'");
    }
    for (auto& source : sources) {
        const auto found = std::ranges::find_if(fetchers, [&](const domain::fetcher* f) {
            return f->adapter_code() == source.adapter_code;
        });
        if (found == fetchers.end())
            throw std::invalid_argument("The source '" + source.source_name +
                                        "' names the adapter '" + source.adapter_code +
                                        "', which this process does not host");
        served_.push_back(std::make_unique<served>(
            std::make_unique<domain::source_feed>(std::move(source), **found, backfill_days)));
    }
}

official_adapter::~official_adapter() {
    stop();
}

std::vector<ores::nats::service::subscription> official_adapter::subscribe() {
    std::vector<ores::nats::service::subscription> subs;
    for (auto& s : served_) {
        const auto subject = subjects::adapter_demand_subject(s->feed->source().source_name);
        ORES_LOG_SEV(lg(), info) << "Serving source '" << s->feed->source().source_name
                                 << "' of provider '" << s->feed->source().provider_code
                                 << "' through adapter '" << s->feed->source().adapter_code
                                 << "' as '" << s->feed->source().key << "': demand on '" << subject
                                 << "'";
        auto* target = s.get();
        subs.push_back(nats_.subscribe(
            subject, [this, target](ores::nats::message msg) { on_demand(*target, msg); }));
    }
    return subs;
}

void official_adapter::start() {
    if (served_.empty()) {
        ORES_LOG_SEV(lg(), warn) << "No source is configured, so the adapter serves none";
        return;
    }
    thread_ = std::thread(&official_adapter::loop, this);
}

void official_adapter::stop() {
    stop_.store(true, std::memory_order_relaxed);
    if (thread_.joinable())
        thread_.join();
}

void official_adapter::on_demand(served& s, const ores::nats::message& msg) {
    auto request =
        ores::nats::default_wire_codec().decode<messaging::adapter_demand_request>(msg.data);
    if (!request) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode a demand on '" << msg.subject
                                 << "': " << request.error().what();
        return;
    }
    // Until its universe is read, a source has not announced, and it rejects every id as not
    // ready rather than leave the service to read an empty answer. It keeps no demand it
    // refused: the service sends the demand again when the source announces.
    if (!s.ready.load(std::memory_order_acquire)) {
        messaging::adapter_demand_response refused;
        for (const auto& id : request->ids)
            refused.rejected.push_back({id, "not_ready"});
        ores::service::messaging::reply(nats_, msg, refused);
        return;
    }
    const auto response = s.feed->answer(*request);
    {
        std::lock_guard lock(s.mu);
        s.pending = std::move(*request);
    }
    ores::service::messaging::reply(nats_, msg, response);
}

bool official_adapter::announce(served& s) {
    const auto& name = s.feed->source().source_name;
    try {
        // The module is the adapter that reads the source, not the feed: one adapter can
        // host many sources, so the code and version are the adapter's.
        auto request = s.feed->announcement();
        request.adapter_code = std::string(s.feed->reader().adapter_code());
        request.module_version = ORES_VERSION;
        const auto bytes = ores::nats::default_wire_codec().encode(request);
        const auto reply = nats_.request_sync(subjects::adapter_announce_subject(),
                                              std::span<const std::byte>(bytes),
                                              {},
                                              timing_.reply_timeout);
        const auto response =
            ores::nats::default_wire_codec().decode<messaging::adapter_announce_response>(
                reply.data);
        if (!response || !response->success) {
            ORES_LOG_SEV(lg(), warn)
                << "The service refused the announce of '" << name
                << "': " << (response ? response->message : response.error().what());
            return false;
        }
        ORES_LOG_SEV(lg(), info) << "Announced '" << name << "': " << response->served_count
                                 << " served, " << response->unknown_count << " unknown";
        return true;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), debug) << "The announce of '" << name << "' got no answer: " << e.what();
        return false;
    }
}

ores::nats::message official_adapter::ask(std::string_view subject,
                                          std::span<const std::byte> body) {
    // A signed-in client sends the request with the session it holds; a
    // deployment that placed no key pair asks the store with the bare connection.
    if (session_)
        return session_->authenticated_request(subject, body, timing_.reply_timeout);
    return nats_.request_sync(subject, body, {}, timing_.reply_timeout);
}

std::optional<domain::cache_horizon> official_adapter::read_horizon(const std::string& dataset) {
    using ores::dq::messaging::get_dataset_request;
    using ores::dq::messaging::get_dataset_response;

    get_dataset_request request;
    request.key.code = dataset;
    const auto subject = std::string(get_dataset_request::nats_subject);
    try {
        const auto codec = ores::nats::default_wire_codec();
        const auto bytes = codec.encode(request);
        const auto reply = ask(subject, std::span<const std::byte>(bytes));
        ores::nats::service::throw_if_refused(reply, subject);
        const auto response = codec.decode<get_dataset_response>(reply.data);
        if (!response) {
            ORES_LOG_SEV(lg(), warn) << "The cache dataset '" << dataset
                                     << "' cannot be read: the store's answer does not decode";
            return std::nullopt;
        }
        if (!response->dataset) {
            ORES_LOG_SEV(lg(), warn)
                << "The cache dataset '" << dataset << "' is not in the store: it answered "
                << response->result.code;
            return std::nullopt;
        }
        return domain::cache_horizon{
            dataset,
            std::chrono::year_month_day{
                std::chrono::floor<std::chrono::days>(response->dataset->as_of_date)}};
    } catch (const ores::nats::service::request_refused_error& e) {
        // A refusal lasts until the deployment changes, so it is stated every refresh: a
        // reader that only saw a backfill could not tell it from a store with no cache.
        ORES_LOG_SEV(lg(), warn) << "The cache dataset '" << dataset
                                 << "' was refused: " << e.what();
        return std::nullopt;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), debug) << "No cache horizon for '" << dataset << "': " << e.what();
        return std::nullopt;
    }
}

bool official_adapter::install_cache(const std::string& dataset) {
    using ores::dq::messaging::publish_datasets_request;
    using ores::dq::messaging::publish_datasets_response;

    publish_datasets_request request;
    request.dataset_code = dataset;
    request.mode = "upsert";
    request.published_by = "ores.marketdata.official";
    const auto subject = std::string(publish_datasets_request::nats_subject);
    try {
        const auto codec = ores::nats::default_wire_codec();
        const auto bytes = codec.encode(request);
        const auto reply = ask(subject, std::span<const std::byte>(bytes));
        ores::nats::service::throw_if_refused(reply, subject);
        const auto response = codec.decode<publish_datasets_response>(reply.data);
        if (!response || !response->success) {
            // A refusal names what the store lacks, a licence whose terms nobody
            // accepted among them, and the source does not fetch past it.
            ORES_LOG_SEV(lg(), warn)
                << "The store refused the install of the cache dataset '" << dataset
                << "': " << (response ? response->message : "the answer does not decode");
            return false;
        }
        // The install is what spares this machine the publisher's whole history, so the line
        // names the dataset it installs and the count the store dispatched: a line that said
        // only that the store had answered could not tell an install from a no-op.
        ORES_LOG_SEV(lg(), info) << "The store accepted the install of the cache dataset '"
                                 << dataset << "', dispatching " << response->datasets_dispatched
                                 << " dataset(s), as " << response->instance_id;
        return true;
    } catch (const ores::nats::service::request_refused_error& e) {
        ORES_LOG_SEV(lg(), warn) << "The store refused the install of the cache dataset '"
                                 << dataset << "': " << e.what();
        return false;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "The install of the cache dataset '" << dataset
                                 << "' got no answer: " << e.what();
        return false;
    }
}

bool official_adapter::serve(served& s, clock::time_point now, bool may_refresh) {
    const auto& name = s.feed->source().source_name;
    if (!s.ready.load(std::memory_order_relaxed)) {
        if (now < s.next_universe)
            return false;
        if (auto loaded = s.feed->load_universe(); !loaded) {
            ORES_LOG_SEV(lg(), warn)
                << "Cannot read the universe of '" << name << "': " << loaded.error();
            s.next_universe = now + timing_.retry_interval;
            return false;
        }
        s.ready.store(true, std::memory_order_release);
    }

    if (now >= s.next_announce) {
        s.announced = announce(s);
        s.next_announce =
            now + (s.announced ? timing_.reannounce_interval : timing_.retry_interval);
    }
    if (!s.announced)
        return false;

    if (now >= s.next_heartbeat) {
        try {
            messaging::adapter_heartbeat beat;
            beat.adapter_id = name;
            beat.counter = ++s.beats;
            nats_.publish(subjects::adapter_heartbeat_subject(name),
                          ores::nats::default_wire_codec().encode(beat));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "Failed to send the heartbeat of '" << name << "': " << e.what();
        }
        s.next_heartbeat = now + timing_.heartbeat_interval;
    }

    std::optional<messaging::adapter_demand_request> taken;
    {
        std::lock_guard lock(s.mu);
        taken.swap(s.pending);
    }
    if (taken) {
        s.feed->demand(*taken);
        // A new demand asks for the quotes at once, unless the publisher is failing: then the
        // wait the failure set stands. The service repeats a demand for every route it sees, and
        // a demand that restarted a failing read would ask a publisher that is refusing us one
        // window after another, which is the storm the backoff exists to stop.
        if (s.failed_reads == 0)
            s.next_refresh = now;
    }
    if (!may_refresh || now < s.next_refresh)
        return false;

    const auto today = std::chrono::year_month_day{
        std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now())};
    // The horizon comes from the dataset that caches this source, where the cache holds one.
    // A machine that holds no history receives the cache before it fetches, and a refused
    // install stops the source here: a fetch past it would rebuild by download the history the
    // install exists to spare. One install is enough, because the store upserts.
    std::optional<domain::cache_horizon> horizon;
    if (const auto dataset = s.feed->cache_dataset()) {
        if (!s.cache_installed) {
            if (!install_cache(*dataset)) {
                // A refusal is tried again on the backoff a failed read gets: terms
                // can be accepted later, and asking every few seconds would read as
                // abuse of a store that has already said why.
                ++s.failed_reads;
                const ores::platform::concurrency::exponential_backoff backoff{
                    timing_.retry_interval, timing_.failure_backoff_ceiling};
                s.next_refresh = now + backoff.after(s.failed_reads);
                return false;
            }
            s.cache_installed = true;
        }
        horizon = read_horizon(*dataset);
    }
    s.feed->set_horizon(horizon);
    // The horizon is what decides how much of the publisher this read asks for, so a change of
    // it is stated once, with the day the window starts: a reader of the log can tell a gap
    // fetch from a backfill without reconstructing the arithmetic. A horizon the store stops
    // stating is stated as gone, so a source that falls back to a backfill says so.
    const auto horizon_changed = !s.horizon_stated ||
                                 s.stated_horizon.has_value() != horizon.has_value() ||
                                 (horizon && (s.stated_horizon->dataset != horizon->dataset ||
                                              s.stated_horizon->as_of != horizon->as_of));
    if (horizon_changed) {
        if (horizon)
            ORES_LOG_SEV(lg(), info)
                << "The cache dataset '" << horizon->dataset << "' states " << horizon->as_of
                << " as of, so '" << name << "' reads only the days after it";
        else
            ORES_LOG_SEV(lg(), warn) << "'" << name << "' has no cache horizon, so it reads its "
                                     << "whole backfill window from the publisher";
        s.stated_horizon = horizon;
        s.horizon_stated = true;
    }
    // A publish that fails, such as on a lost connection, ends this refresh only: what was
    // not sent is sent again on the next.
    std::expected<std::size_t, std::string> sent = 0;
    try {
        sent = s.feed->refresh(today, [&](const messaging::adapter_tick& tick) {
            nats_.publish(subjects::adapter_ingress_subject(name, tick.external_id),
                          ores::nats::default_wire_codec().encode(tick));
        });
    } catch (const std::exception& e) {
        sent = std::unexpected(std::string(e.what()));
    }
    if (!sent) {
        ++s.failed_reads;
        const ores::platform::concurrency::exponential_backoff backoff{
            timing_.retry_interval, timing_.failure_backoff_ceiling};
        const auto wait = backoff.after(s.failed_reads);
        ORES_LOG_SEV(lg(), warn) << "Failed to refresh '" << name << "' (" << s.failed_reads
                                 << " failed read(s) in a row, next in " << wait.count()
                                 << "ms): " << sent.error();
        s.next_refresh = now + wait;
        return true;
    }
    s.failed_reads = 0;
    if (*sent > 0)
        ORES_LOG_SEV(lg(), info) << "Sent " << *sent << " fixing(s) of '" << name << "'";
    s.next_refresh = now + timing_.poll_interval;
    return true;
}

void official_adapter::loop() {
    constexpr auto slice = std::chrono::milliseconds(50);
    // Every source announces and beats on every pass, and one at most reads its publisher,
    // so a long backfill of one source never starves the heartbeats of the others.
    std::size_t turn = 0;
    while (!stop_.load(std::memory_order_relaxed)) {
        bool refreshed = false;
        for (std::size_t i = 0; i < served_.size(); ++i) {
            auto& s = *served_[(turn + i) % served_.size()];
            if (serve(s, clock::now(), !refreshed)) {
                refreshed = true;
                turn = (turn + i + 1) % served_.size();
            }
        }
        std::this_thread::sleep_for(slice);
    }
}

}
