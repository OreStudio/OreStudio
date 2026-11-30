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
#include "ores.nats/service/nats_client.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include "ores.synthetic.service/export.hpp"
#include <atomic>
#include <chrono>
#include <cstddef>
#include <expected>
#include <optional>
#include <string>
#include <thread>
#include <vector>

namespace ores::synthetic::service {

/** The timing of the derived interest rate source, as a seam so a test runs in milliseconds. */
struct derived_ir_vol_timing final {
    /** The time between two refreshes: a day's rates arrive once, so an hour is ample. */
    std::chrono::milliseconds refresh_interval{3600000};
    /** The time between two attempts while the store cannot be read. */
    std::chrono::milliseconds retry_interval{600000};
};

/**
 * @brief The derived source of interest rate quotes, as the service runs it.
 *
 * It reads the rate histories the store holds and keeps one series of the quotes it derives from
 * them under the producer of the platform's own arithmetic. Each series it writes states the
 * method and the version that computed it, so a stored quote says how it was made without reading
 * this code.
 *
 * The input is the fixing history of each term's own rate. A currency reads its terms from one
 * source, the first of a stated order that holds any: a government par yield curve where the
 * store holds one, such as the US Treasury's, then the swap rates its administrator fixes. One
 * source keeps the terms on one day, which a surface needs. The model the levels are carried
 * through is the process of the curve that discounts the currency, as its config states it.
 *
 * Every input is already stored: the source fetches nothing from outside, and it publishes no
 * tick. It states its quotes in its own series and stops there.
 */
class ORES_SYNTHETIC_SERVICE_EXPORT derived_ir_vol_adapter final {
private:
    static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.derived_ir_vol_adapter");
        return instance;
    }

public:
    derived_ir_vol_adapter(ores::nats::service::nats_client& svc_nats,
                           const ores::database::context& db_ctx,
                           std::string source_name,
                           std::string provider_code,
                           derived_ir_vol_timing timing = {});
    ~derived_ir_vol_adapter();

    derived_ir_vol_adapter(const derived_ir_vol_adapter&) = delete;
    derived_ir_vol_adapter& operator=(const derived_ir_vol_adapter&) = delete;

    void start();
    void stop();

    /// How many observations the last refresh kept, for a caller that waits on one run.
    [[nodiscard]] std::size_t last_written() const {
        return last_written_;
    }

private:
    /// One stored fixing series of a term's rate a currency's surface may be read from.
    struct term_series final {
        std::string ccy;
        std::string term;
        /// The place of the series' source in the stated order: the lowest a currency holds wins.
        int rank = 0;
        std::string uri;
        std::string provider_code;
    };

    feed::derived_ir_readers make_readers();
    feed::derived_ir_store make_store();
    std::expected<std::string, std::string> system_party();
    std::expected<std::vector<ores::analytics::quant::math::dated_level>, std::string>
    read_fixings(const term_series& series);
    std::expected<std::vector<feed::derived_ir_history>, std::string>
    terms_of(const std::string& ccy);
    std::expected<ores::analytics::quant::math::short_rate_projection, std::string>
    model_of(const std::string& ccy);
    bool load_universe();
    void refresh();
    void loop();

    ores::nats::service::nats_client& svc_nats_;
    ores::database::context db_ctx_;
    std::string source_name_;
    std::string provider_code_;
    derived_ir_vol_timing timing_;
    /// The term fixing series the store lists, read once before the feed asks for a history.
    std::vector<term_series> series_;
    /// Touched by the loop alone, but for its universe, which is set once before it runs.
    feed::derived_ir_vol_feed feed_;
    std::optional<std::string> system_party_;
    std::atomic<bool> stop_{false};
    std::size_t last_written_ = 0;
    /// What the last refresh read, so its cost is in the log and not inferred from a clock.
    struct read_measurement final {
        std::size_t series = 0;
        std::size_t points = 0;
        double seconds = 0.0;
    };
    read_measurement read_;
    std::chrono::steady_clock::time_point next_refresh_{};
    std::thread thread_;
};

}

#endif
