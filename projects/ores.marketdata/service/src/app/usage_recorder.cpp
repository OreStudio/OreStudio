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
#include "ores.marketdata.service/app/usage_recorder.hpp"
#include "ores.marketdata.api/domain/delivery_count.hpp"
#include "ores.marketdata.core/repository/delivery_count_repository.hpp"
#include "ores.marketdata.core/repository/demand_interval_repository.hpp"
#include "ores.marketdata.core/repository/live_tenant_repository.hpp"
#include "ores.marketdata.core/repository/subscription_interval_repository.hpp"
#include "ores.marketdata.service/app/live_tenants.hpp"
#include "ores.marketdata.service/app/usage_planner.hpp"
#include <boost/uuid/random_generator.hpp>
#include <map>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

constexpr auto usage_recorder_service_name = "ores.marketdata.service";

/// The number of waiting counts beyond which a store that is down is reported.
constexpr std::size_t pending_warning_limit = 100000;
}

usage_recorder::usage_recorder(const ores::database::context& ctx,
                               std::shared_ptr<delivery_meter> meter)
    : ctx_(ctx)
    , meter_(meter) {}

usage_recorder::~usage_recorder() {
    stop_.store(true, std::memory_order_relaxed);
    wake_.notify_all();
    if (worker_.joinable())
        worker_.join();
    flush(std::chrono::system_clock::now());
    if (meter_ && meter_->pending() > 0)
        ORES_LOG_SEV(lg(), warn) << meter_->pending()
                                 << " delivery count(s) were not written at stop and are lost";
}

void usage_recorder::start() {
    worker_ = std::thread(&usage_recorder::work_loop, this);
}

void usage_recorder::post(demand_catalogue catalogue, std::chrono::system_clock::time_point now) {
    {
        std::lock_guard lock(wait_mu_);
        posted_.emplace(std::move(catalogue), now);
    }
    wake_.notify_all();
}

void usage_recorder::sync(const demand_catalogue& catalogue,
                          std::chrono::system_clock::time_point now) {
    std::lock_guard lock(sync_mu_);
    try {
        const auto live = repository::live_tenant_repository{}.read(ctx_);
        const auto open_subscriptions = [&] {
            auto rows =
                repository::subscription_interval_repository{}.read_latest_all_tenants(ctx_);
            std::erase_if(rows, [](const auto& r) { return r.interval_to.has_value(); });
            keep_live_tenants(rows, live);
            return rows;
        }();
        const auto subscription_plan = plan_subscription_intervals(
            subscription_states(catalogue), open_subscriptions, now, ctx_.service_account());
        const auto refused = [](const auto& i, const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "Failed to record a usage interval of tenant "
                                      << i.tenant_id << ": " << e.what();
        };
        const auto subscriptions = write_plan(
            subscription_plan,
            [this](const domain::subscription_interval& i) {
                repository::subscription_interval_repository{}.write(
                    ctx_.with_tenant(i.tenant_id, usage_recorder_service_name), i);
            },
            refused);

        const auto open_demand = [&] {
            auto rows = repository::demand_interval_repository{}.read_latest_all_tenants(ctx_);
            std::erase_if(rows, [](const auto& r) { return r.interval_to.has_value(); });
            keep_live_tenants(rows, live);
            return rows;
        }();
        const auto demand_plan =
            plan_demand_intervals(demand_states(compute_party_demand(catalogue, now)),
                                  open_demand,
                                  now,
                                  ctx_.service_account());
        const auto demand = write_plan(
            demand_plan,
            [this](const domain::demand_interval& i) {
                repository::demand_interval_repository{}.write(
                    ctx_.with_tenant(i.tenant_id, usage_recorder_service_name), i);
            },
            refused);

        ORES_LOG_SEV(lg(), info) << "Usage intervals: " << subscriptions.opened
                                 << " subscription opened, " << subscriptions.closed << " closed; "
                                 << demand.opened << " demand opened, " << demand.closed
                                 << " closed; " << subscriptions.failed + demand.failed
                                 << " refused, " << subscriptions.held + demand.held
                                 << " held for the next sync";
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Failed to record the usage intervals: " << e.what();
    }
}

void usage_recorder::flush(std::chrono::system_clock::time_point now) {
    if (!meter_)
        return;
    auto counts = meter_->drain();
    if (counts.empty())
        return;

    if (!totals_seeded_) {
        try {
            for (const auto& row :
                 repository::delivery_count_repository{}.read_latest_all_tenants(ctx_)) {
                delivery_key key;
                key.tenant_id = row.tenant_id;
                key.party_id = row.party_id;
                key.provider_code = row.provider_code;
                key.feed_id = row.feed_id;
                key.oresmd_uri = row.oresmd_uri;
                key.period_start = row.period_start;
                running_totals_[key] = row.deliveries;
            }
            totals_seeded_ = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "Could not read the counts already recorded, so this flush starts its totals "
                   "from zero: "
                << e.what();
        }
    }

    const auto oldest_period = now - std::chrono::hours(2);
    for (auto it = running_totals_.begin(); it != running_totals_.end();) {
        it = it->first.period_start < oldest_period ? running_totals_.erase(it) : std::next(it);
    }

    std::map<std::string, std::vector<domain::delivery_count>> by_tenant;
    std::map<std::string, std::vector<delivery_entry>> entries_by_tenant;
    boost::uuids::random_generator gen;
    for (const auto& c : counts) {
        domain::delivery_count row;
        row.id = gen();
        row.tenant_id = c.key.tenant_id;
        row.party_id = c.key.party_id;
        row.provider_code = c.key.provider_code;
        row.feed_id = c.key.feed_id;
        row.oresmd_uri = c.key.oresmd_uri;
        row.period_start = c.key.period_start;
        row.flushed_at = now;
        running_totals_[c.key] += c.deliveries;
        row.deliveries = running_totals_[c.key];
        const auto tenant = c.key.tenant_id.to_string();
        by_tenant[tenant].push_back(std::move(row));
        entries_by_tenant[tenant].push_back(c);
    }

    for (auto& [tenant, rows] : by_tenant) {
        try {
            const auto tenant_ctx =
                ctx_.with_tenant(rows.front().tenant_id, usage_recorder_service_name);
            repository::delivery_count_repository{}.write(tenant_ctx, rows);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error)
                << "Failed to write " << rows.size() << " delivery count(s): " << e.what();
            meter_->add_many(entries_by_tenant[tenant]);
            if (meter_->pending() > pending_warning_limit)
                ORES_LOG_SEV(lg(), warn) << meter_->pending()
                                         << " delivery count(s) wait for a store that does not "
                                            "answer: memory grows until it does";
        }
    }
}

void usage_recorder::work_loop() {
    auto next_flush = std::chrono::steady_clock::now() + flush_interval;
    std::unique_lock lock(wait_mu_);
    while (!stop_.load(std::memory_order_relaxed)) {
        wake_.wait_until(lock, next_flush, [this] {
            return stop_.load(std::memory_order_relaxed) || posted_.has_value();
        });
        if (stop_.load(std::memory_order_relaxed))
            break;
        auto posted = std::exchange(posted_, std::nullopt);
        lock.unlock();
        if (posted)
            sync(posted->first, posted->second);
        if (std::chrono::steady_clock::now() >= next_flush) {
            next_flush = std::chrono::steady_clock::now() + flush_interval;
            flush(std::chrono::system_clock::now());
        }
        lock.lock();
    }
}

}
