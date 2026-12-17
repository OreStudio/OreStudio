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
#ifndef ORES_SYNTHETIC_SERVICE_DERIVED_IR_VOL_ADAPTER_HPP
#define ORES_SYNTHETIC_SERVICE_DERIVED_IR_VOL_ADAPTER_HPP

#include "ores.analytics.quant/math/volatility_measurement.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.nats/service/subscription.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <atomic>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <mutex>
#include <optional>
#include <string>
#include <thread>
#include <vector>

namespace ores::synthetic::service {

/** The timing of the derived interest rate source, as a seam so a test runs in milliseconds. */
struct derived_ir_vol_timing final {
    /** The time between two heartbeats. The service expires an adapter after 15 seconds. */
    std::chrono::milliseconds heartbeat_interval{5000};
    /** The time between two announces once one succeeded. */
    std::chrono::milliseconds reannounce_interval{60000};
    /** The time between two attempts while an announce or the universe fails. */
    std::chrono::milliseconds retry_interval{30000};
    /** The time between two refreshes: a day's rates arrive once, so an hour is ample. */
    std::chrono::milliseconds refresh_interval{3600000};
    /** How long the adapter waits for the reply to an announce. */
    std::chrono::milliseconds reply_timeout{2000};
};

/**
 * @brief The derived source of interest rate quotes, as an adapter of the market data service.
 *
 * It reads its universe from the catalogue, each currency's term histories from the store as the
 * system party, and the process of the curve that discounts the currency from the synthetic
 * config. It states each quote at the day its histories reach, publishes the demanded cells
 * through the adapter's four messages, and keeps the day's quotes as the observations of a series
 * of its own under its feed. It fetches nothing from outside: every input is already stored.
 *
 * The input is the fixing history of each term's own rate. A currency reads its terms from one
 * source, the first of a stated order that holds any: a government par yield curve where the
 * store holds one, such as the US Treasury's, then the swap rates its administrator fixes. One
 * source keeps the terms on one day, which a surface needs. The model the levels are carried
 * through is the process of the curve that discounts the currency, as its config states it.
 */
class ORES_SYNTHETIC_SERVICE_EXPORT derived_ir_vol_adapter final {
private:
    static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.derived_ir_vol_adapter");
        return instance;
    }

public:
    derived_ir_vol_adapter(ores::nats::service::client& nats,
                           ores::nats::service::nats_client& svc_nats,
                           const ores::database::context& db_ctx,
                           std::string source_name,
                           std::string provider_code,
                           boost::uuids::uuid feed_id,
                           derived_ir_vol_timing timing = {});
    ~derived_ir_vol_adapter();

    derived_ir_vol_adapter(const derived_ir_vol_adapter&) = delete;
    derived_ir_vol_adapter& operator=(const derived_ir_vol_adapter&) = delete;

    void start();
    void stop();

    /// Where the source states how each refresh went; none by default. Set before the start.
    void set_watch(std::shared_ptr<feed::latent_watch> watch) {
        watch_ = std::move(watch);
    }

    /// The name the catalogue gives the source.
    [[nodiscard]] const std::string& source_name() const {
        return source_name_;
    }

    /// The provider whose notation the source's quotes use.
    [[nodiscard]] const std::string& provider_code() const {
        return provider_code_;
    }

    /// Why the source serves nothing, or an empty text when it serves. Safe from any thread.
    [[nodiscard]] std::string diagnostic() const {
        if (!ready_.load(std::memory_order_acquire))
            return "It has not read its universe from the catalogue.";
        if (!announced_.load(std::memory_order_acquire))
            return "The market data service has not accepted its announce.";
        return {};
    }

    /// What the source reads from the store, as the last listing of the store gave it.
    struct store_inputs final {
        std::vector<feed::derived_ir_term_source> terms;
        /// The currencies that wait for a government curve the store does not hold, by curve.
        std::vector<std::pair<std::string, std::string>> waiting;
    };

    /**
     * @brief How a currency's surface was projected, run again on the history up to @p as_of.
     *
     * Served beside the source's loop: the read lists the terms the loop last stored and reads
     * their fixings itself, so it shares nothing with a refresh or a history being kept.
     */
    [[nodiscard]] std::expected<feed::derived_ir_explanation, std::string>
    explain(const std::string& ccy, std::optional<std::chrono::year_month_day> as_of);

    /// Whether the source has read its universe and it names a quote in @p ccy. The universe is
    /// set once, before the source is ready, so any thread may ask.
    [[nodiscard]] bool quotes(const std::string& ccy) const {
        return ready_.load(std::memory_order_acquire) && feed_.quotes(ccy);
    }

    /// The term fixing series the source reads and the currencies that wait. Safe from any thread.

    [[nodiscard]] store_inputs inputs() const {
        const std::lock_guard lock(terms_.shared_mu);
        return terms_.shared;
    }

private:
    /// States a refresh to the watch: what it left out, or why it sent nothing.
    void state_refresh(std::string refusal, std::vector<std::string> left_out) {
        if (!watch_)
            return;
        const std::chrono::duration<double> limit = 2 * timing_.refresh_interval;
        watch_->observe({.object = source_name_,
                         .kind = std::string(feed::latent_derived_ir_kind),
                         .at = std::chrono::system_clock::now(),
                         .refusal = std::move(refusal),
                         .left_out = std::move(left_out),
                         .stale_after_seconds = limit.count()});
    }

    using term_series = feed::derived_ir_term_source;

    feed::derived_ir_readers make_readers();
    feed::derived_ir_store make_store();
    std::expected<std::string, std::string> system_party();
    std::expected<std::vector<ores::analytics::quant::math::dated_level>, std::string>
    read_fixings(const term_series& series, bool counted = true);
    std::expected<std::vector<feed::derived_ir_history>, std::string>
    explained_terms_of(const std::string& ccy);
    std::expected<std::vector<feed::derived_ir_history>, std::string>
    terms_of(const std::string& ccy);
    std::expected<ores::analytics::quant::math::short_rate_projection, std::string>
    model_of(const std::string& ccy);
    bool load_universe();
    /// Lists the store's term fixing series of each currency; false when the store cannot list.
    bool load_term_series(ores::marketdata::client::market_data_client& client);
    bool announce();
    void demand_message(const ores::nats::message& msg);
    void serve(std::chrono::steady_clock::time_point now);
    /// Derives every currency's surface and keeps the day it states, once.
    void persist_history();
    void loop();
    void heartbeat_loop();

    ores::nats::service::client& nats_;
    ores::nats::service::nats_client& svc_nats_;
    ores::database::context db_ctx_;
    std::string source_name_;
    std::string provider_code_;
    boost::uuids::uuid feed_id_;
    derived_ir_vol_timing timing_;
    /** Guards the demand the NATS thread hands to the loop, and nothing else. */
    std::mutex mu_;
    /// Guards the system party, which the loop and an explanation may read first.
    std::mutex party_mu_;
    /// The term fixing series the store lists, read before the feed asks for a history.
    struct term_list final {
        std::vector<term_series> series;
        /// Whether a currency found no term series, so the next refresh lists the store again.
        bool missing = false;
        /// A copy of what the last listing selected, which a thread other than the loop reads.
        mutable std::mutex shared_mu;
        store_inputs shared;
    };
    term_list terms_;
    /// Touched by the loop alone, but for its universe, which is set once before ready_.
    feed::derived_ir_vol_feed feed_;
    std::optional<marketdata::messaging::adapter_demand_request> pending_;
    std::optional<std::string> system_party_;
    /// What the last keep pass read, so its cost is in the log and not inferred from a clock.
    struct read_measurement final {
        std::size_t series = 0;
        std::size_t points = 0;
        double seconds = 0.0;
    };
    read_measurement read_;
    std::shared_ptr<feed::latent_watch> watch_;
    std::atomic<bool> stop_{false};
    std::atomic<bool> ready_{false};
    /// Read by the heartbeat thread, which beats only while the source is announced.
    std::atomic<bool> announced_{false};
    std::uint64_t beats_ = 0;
    std::chrono::steady_clock::time_point next_universe_{};
    std::chrono::steady_clock::time_point next_announce_{};
    std::chrono::steady_clock::time_point next_refresh_{};
    /// Whether the history may still lack a currency's days, so the next pass keeps another.
    bool history_pending_ = false;
    std::chrono::steady_clock::time_point next_history_{};
    std::optional<ores::nats::service::subscription> demand_sub_;
    std::thread thread_;
    /// The heartbeats run on their own thread: a refresh derives a currency's surface from years
    /// of fixings, and a heartbeat that waited for it would let the service mark the source stale
    /// and drop the quotes the refresh sends.
    std::thread heartbeat_thread_;
};

}

#endif
