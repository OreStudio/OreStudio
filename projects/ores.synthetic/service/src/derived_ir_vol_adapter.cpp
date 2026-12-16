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
#include "ores.marketdata.api/domain/adapter_subjects.hpp"
#include "ores.marketdata.api/messaging/fixing_read_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/market_observation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/observation_read_operations_protocol.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.synthetic.api/feeds/adapter_demand.hpp"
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
#include <span>
#include <string_view>
#include <utility>

namespace ores::synthetic::service {

using namespace ores::logging;
using clock = std::chrono::steady_clock;
using std::chrono::year_month_day;
namespace qm = ores::analytics::quant::math;
namespace datum = ores::marketdata::datum;
namespace mm = ores::marketdata::messaging;
namespace subjects = ores::marketdata::domain;

namespace {

/// The calendar days one read of a fixing history covers: a decade, the widest window the store
/// answers.
constexpr int fixing_window_days = 3'660;

/// The reach of the reads: four decades. The ladder's longest expiry is thirty years and its window
/// asks for 252 returns a year, but a publisher fixes on its own business days, about 250 a year
/// for the US Treasury, so thirty calendar years hold too few returns and a fourth decade is read.
/// A series that does not reach that far stops at its first empty decade.
constexpr int fixing_reads = 4;

/// An id read from text, or nothing for text that is not one.
std::optional<boost::uuids::uuid> id_of(const std::string& text) {
    try {
        return boost::uuids::string_generator{}(text);
    } catch (const std::exception&) {
        return std::nullopt;
    }
}

}

derived_ir_vol_adapter::derived_ir_vol_adapter(ores::nats::service::client& nats,
                                               ores::nats::service::nats_client& svc_nats,
                                               const ores::database::context& db_ctx,
                                               std::string source_name,
                                               std::string provider_code,
                                               boost::uuids::uuid feed_id,
                                               derived_ir_vol_timing timing)
    : nats_(nats)
    , svc_nats_(svc_nats)
    , db_ctx_(db_ctx)
    , source_name_(std::move(source_name))
    , provider_code_(std::move(provider_code))
    , feed_id_(feed_id)
    , timing_(timing)
    // The readers and the store capture this and run only once the loop starts, after every
    // member they use is built; feed_ is declared after all of them.
    , feed_(source_name_, provider_code_, make_readers(), {}, make_store()) {}

derived_ir_vol_adapter::~derived_ir_vol_adapter() {
    stop();
}

std::expected<std::string, std::string> derived_ir_vol_adapter::system_party() {
    const std::lock_guard lock(party_mu_);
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
        // The universe is what the catalogue holds for the source: each id names a currency, an
        // expiry, a term and a strike level, and a currency's ids are the ladder it quotes.
        const auto instruments = client.list_vendor_instruments(provider_code_);
        if (!instruments) {
            ORES_LOG_SEV(lg(), warn)
                << "Cannot read the universe of '" << source_name_ << "': " << instruments.error();
            return false;
        }
        std::vector<std::string> ids;
        ids.reserve(instruments->size());
        for (const auto& v : *instruments)
            if (v.id_scheme == feed::derived_ir_id_scheme && v.field == feed::derived_ir_field)
                ids.push_back(v.external_id);

        if (!load_term_series(client))
            return false;

        feed_.set_universe(ids);
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                                 << "' serves " << ids.size() << " quote(s), reading "
                                 << terms_.series.size() << " term fixing series";
        return feed_.has_universe();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Cannot read the universe of '" << source_name_
                                 << "': " << e.what();
        return false;
    }
}

bool derived_ir_vol_adapter::load_term_series(
    ores::marketdata::client::market_data_client& client) {
    const auto listed = client.list_series();
    if (!listed) {
        ORES_LOG_SEV(lg(), warn) << "Cannot read the store's series for '" << source_name_
                                 << "': " << listed.error();
        return false;
    }
    // A currency's terms are the fixing series of its terms' own rates, from one source.
    std::vector<std::pair<std::string, std::string>> stored;
    stored.reserve(listed->size());
    for (const auto& s : *listed)
        stored.emplace_back(s.oresmd_uri, s.provider_code);
    const auto selection = feed::derived_ir_term_sources(stored);
    for (const auto& [ccy, curve] : selection.waiting)
        ORES_LOG_SEV(lg(), info) << "The derived interest rate source waits for the " << curve
                                 << " fixings of " << ccy << ", which the store does not hold yet";
    terms_.series = selection.sources;
    terms_.missing = false;
    {
        const std::lock_guard lock(terms_.shared_mu);
        terms_.shared = {.terms = selection.sources, .waiting = selection.waiting};
    }
    return true;
}

std::expected<std::vector<qm::dated_level>, std::string>
derived_ir_vol_adapter::read_fixings(const term_series& series, bool counted) {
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
    if (counted) {
        read_.series += 1;
        read_.points += levels.size();
        read_.seconds += std::chrono::duration<double>(clock::now() - started).count();
    }
    return levels;
}

std::expected<std::vector<feed::derived_ir_history>, std::string>
derived_ir_vol_adapter::terms_of(const std::string& ccy) {
    std::vector<feed::derived_ir_history> histories;
    std::vector<std::string> items;
    for (const auto& series : terms_.series) {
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
    if (histories.empty()) {
        terms_.missing = true;
        return std::unexpected(std::format("the store holds no term fixing of {}", ccy));
    }
    std::string read;
    for (const auto& item : items)
        read += (read.empty() ? "" : ", ") + item;
    ORES_LOG_SEV(lg(), info) << "The derived interest rate source reads " << ccy << " from "
                             << read;
    return histories;
}

std::expected<std::vector<feed::derived_ir_history>, std::string>
derived_ir_vol_adapter::explained_terms_of(const std::string& ccy) {
    std::vector<feed::derived_ir_history> histories;
    for (const auto& series : inputs().terms) {
        if (series.ccy != ccy)
            continue;
        auto levels = read_fixings(series, false);
        if (!levels)
            return std::unexpected(std::format("the fixings of {} from {} cannot be read: {}",
                                               series.uri,
                                               series.provider_code,
                                               levels.error()));
        histories.push_back({.term = series.term, .levels = std::move(*levels)});
    }
    if (histories.empty())
        return std::unexpected(std::format("the store holds no term fixing of {}", ccy));
    return histories;
}

std::expected<feed::derived_ir_explanation, std::string>
derived_ir_vol_adapter::explain(const std::string& ccy,
                                std::optional<std::chrono::year_month_day> as_of) {
    if (!ready_.load(std::memory_order_acquire))
        return std::unexpected("the source has not read its universe yet");
    const feed::derived_ir_readers readers{
        .terms = [this](const std::string& c) { return explained_terms_of(c); },
        .model =
            [this](const std::string& c) {
                return model_of(c);
            }};
    return feed_.explain(ccy, as_of, &readers);
}

std::expected<qm::short_rate_projection, std::string>
derived_ir_vol_adapter::model_of(const std::string& ccy) {
    namespace repo = ores::synthetic::repository;
    const auto curves = repo::ir_curve_generation_config_repository{}.read_latest(db_ctx_);
    const auto* found = feed::process_curve_of(curves, ccy);
    if (found == nullptr)
        return std::unexpected(std::format("no curve that runs a process discounts {}", ccy));
    const auto& curve = *found;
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
            .model =
                [this](const std::string& ccy) {
                    return model_of(ccy);
                }};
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
                 .probability_measure = std::string(feed::ir_vol_derivation().probability_measure),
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
                                 .feed_id = feed_id_});
            }
            return flush();
        }};
}

void derived_ir_vol_adapter::persist_history() {
    read_ = {};
    const auto started = clock::now();
    const auto written = feed_.persist();
    const auto took = std::chrono::duration<double>(clock::now() - started).count();

    // One line states every run, whatever it did: what it kept, how many days it found already
    // held, what it left out, and what the read cost. A source that keeps nothing has two ordinary
    // readings -- the day is already kept, or the histories state no cell -- and a person reading
    // the log must be able to tell them apart from a source that is failing.
    std::string outcome =
        written > 0 ? std::format("kept {} quote(s)", written) : std::string("kept nothing");
    outcome +=
        std::format(" in {:.1f}s, over {} day(s) already held", took, feed_.days_already_held());
    // Every reason, not the first: a reader deciding whether the silence is explained has to see
    // all of them, because one absent input beside one fault is a fault. The line states the
    // count and then one reason per failure, so the two can be compared.
    if (!feed_.failures().empty()) {
        outcome += std::format(", leaving out {}: ", feed_.failures().size());
        for (std::size_t i = 0; i < feed_.failures().size(); ++i) {
            if (i)
                outcome += " | ";
            outcome += feed_.failures()[i];
        }
    }
    outcome += std::format(
        "; read {} series, {} point(s) in {:.1f}s", read_.series, read_.points, read_.seconds);
    ORES_LOG_SEV(lg(), info) << "The derived interest rate source '" << source_name_
                             << "': " << outcome;
}

void derived_ir_vol_adapter::start() {
    const auto subject = subjects::adapter_demand_subject(source_name_);
    ORES_LOG_SEV(lg(), info) << "Starting the derived interest rate source '" << source_name_
                             << "': demand on '" << subject << "'";
    demand_sub_ =
        nats_.subscribe(subject, [this](ores::nats::message msg) { demand_message(msg); });
    thread_ = std::thread(&derived_ir_vol_adapter::loop, this);
    heartbeat_thread_ = std::thread(&derived_ir_vol_adapter::heartbeat_loop, this);
}

void derived_ir_vol_adapter::stop() {
    stop_.store(true, std::memory_order_relaxed);
    demand_sub_.reset();
    if (thread_.joinable())
        thread_.join();
    if (heartbeat_thread_.joinable())
        heartbeat_thread_.join();
}

void derived_ir_vol_adapter::demand_message(const ores::nats::message& msg) {
    auto request = ores::nats::default_wire_codec().decode<mm::adapter_demand_request>(msg.data);
    if (!request) {
        ORES_LOG_SEV(lg(), warn) << "Failed to decode a demand on '" << msg.subject
                                 << "': " << request.error().what();
        return;
    }
    // Until the universe is read the source has not announced, and it refuses every id as not
    // ready; the service sends the demand again once it announces. Once ready, the universe no
    // longer changes, so the answer reads it while the loop refreshes.
    mm::adapter_demand_response response;
    if (!ready_.load(std::memory_order_acquire)) {
        for (const auto& id : request->ids)
            response.rejected.push_back({id, "not_ready"});
    } else {
        response = feed_.answer(*request);
        std::lock_guard lock(mu_);
        pending_ = pending_ ? feed::coalesce_demands(std::move(*pending_), std::move(*request)) :
                              std::move(*request);
    }
    ores::service::messaging::reply(nats_, msg, response);
}

bool derived_ir_vol_adapter::announce() {
    try {
        auto request = feed_.announcement();
        request.adapter_code = "derived";
        request.module_version = ORES_VERSION;
        const auto bytes = ores::nats::default_wire_codec().encode(request);
        const auto reply = nats_.request_sync(subjects::adapter_announce_subject(),
                                              std::span<const std::byte>(bytes),
                                              {},
                                              timing_.reply_timeout);
        const auto response =
            ores::nats::default_wire_codec().decode<mm::adapter_announce_response>(reply.data);
        if (!response || !response->success) {
            ORES_LOG_SEV(lg(), warn)
                << "The service refused the announce of '" << source_name_
                << "': " << (response ? response->message : response.error().what());
            return false;
        }
        ORES_LOG_SEV(lg(), info) << "Announced '" << source_name_ << "': " << response->served_count
                                 << " served, " << response->unknown_count << " unknown";
        return true;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), debug) << "The announce of '" << source_name_
                                  << "' got no answer: " << e.what();
        return false;
    }
}

void derived_ir_vol_adapter::serve(clock::time_point now) {
    if (!ready_.load(std::memory_order_relaxed)) {
        if (now < next_universe_)
            return;
        if (!load_universe()) {
            next_universe_ = now + timing_.retry_interval;
            return;
        }
        ready_.store(true, std::memory_order_release);
    }
    if (now >= next_announce_) {
        const bool announced = announce();
        announced_.store(announced, std::memory_order_release);
        next_announce_ = now + (announced ? timing_.reannounce_interval : timing_.retry_interval);
    }
    if (!announced_.load(std::memory_order_acquire))
        return;

    std::optional<mm::adapter_demand_request> taken;
    {
        std::lock_guard lock(mu_);
        taken.swap(pending_);
    }
    if (taken) {
        feed_.demand(*taken);
        next_refresh_ = now;
    }

    const auto today = std::chrono::year_month_day{
        std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now())};
    // A publish that fails, such as on a lost connection, ends this refresh: the currency it was
    // sending is sent again on the next, since its day is recorded only once sent. The latest
    // quotes go out before the history is kept: a party's series of a derived quote exists only
    // once a quote reaches it, and a fresh history takes many minutes to write, during which
    // provisioning waits for those series.
    if (now >= next_refresh_) {
        try {
            // A fresh store lists a currency's term series only once its ingest has run, which
            // can be after the universe was read, so a refresh that found none lists them again.
            if (terms_.missing) {
                ores::marketdata::client::market_data_client client(svc_nats_);
                load_term_series(client);
            }
            const auto sent = feed_.refresh(today, [&](const mm::adapter_tick& tick) {
                nats_.publish(subjects::adapter_ingress_subject(source_name_, tick.external_id),
                              ores::nats::default_wire_codec().encode(tick));
            });
            for (const auto& failure : feed_.failures())
                ORES_LOG_SEV(lg(), warn) << "The derived source left out " << failure;
            state_refresh({}, feed_.failures());
            if (sent > 0)
                ORES_LOG_SEV(lg(), info)
                    << "Sent " << sent << " derived quote(s) of '" << source_name_ << "'";
            history_pending_ = true;
            next_refresh_ = now + timing_.refresh_interval;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "Failed to refresh '" << source_name_ << "': " << e.what();
            state_refresh(e.what(), {});
            next_refresh_ = now + timing_.retry_interval;
            return;
        }
    }
    if (!history_pending_ || now < next_history_)
        return;
    // The history is kept beside the demand loop, so a party that asks for a quote while the
    // store is written is answered on the next pass rather than after every currency.
    try {
        persist_history();
        history_pending_ = false;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Failed to keep the history of '" << source_name_
                                 << "': " << e.what();
        next_history_ = now + timing_.retry_interval;
    }
}

void derived_ir_vol_adapter::heartbeat_loop() {
    constexpr auto slice = std::chrono::milliseconds(50);
    auto next = clock::now();
    while (!stop_.load(std::memory_order_relaxed)) {
        const auto now = clock::now();
        if (now >= next && announced_.load(std::memory_order_acquire)) {
            try {
                mm::adapter_heartbeat beat;
                beat.adapter_id = source_name_;
                beat.counter = ++beats_;
                nats_.publish(subjects::adapter_heartbeat_subject(source_name_),
                              ores::nats::default_wire_codec().encode(beat));
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn)
                    << "Failed to send the heartbeat of '" << source_name_ << "': " << e.what();
            }
            next = now + timing_.heartbeat_interval;
        }
        std::this_thread::sleep_for(slice);
    }
}

void derived_ir_vol_adapter::loop() {
    constexpr auto slice = std::chrono::milliseconds(50);
    while (!stop_.load(std::memory_order_relaxed)) {
        serve(clock::now());
        std::this_thread::sleep_for(slice);
    }
}

}
