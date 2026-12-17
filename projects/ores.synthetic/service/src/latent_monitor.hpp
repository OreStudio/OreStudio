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
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_MONITOR_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_MONITOR_HPP

#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <deque>
#include <map>
#include <mutex>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/// One latent object as the monitor holds it: its last sample and its checks.
struct latent_reading final {
    /// The instant of the first sample the monitor holds of the object.
    std::chrono::system_clock::time_point since;
    feed::latent_sample sample;
    std::vector<feed::latent_check> checks;
};

/**
 * @brief The last sample of every latent object, graded.
 *
 * The feeds state their samples here as they tick, and a read takes a copy. A
 * sample is taken at most once an interval for each object, so the cost of the
 * watch does not grow with the rate of the feeds. The watch holds only what
 * grading needs: the last sample and the levels the motion is read over. What
 * the gradings found is the record's, which the latent series writer keeps.
 *
 * An object that states no sample for an hour is forgotten, unless it still
 * runs. A feed that stopped is one, so the read answers it for an hour after
 * its last sample. The level the motion of an object is read from is the sum
 * of its values, so a move of any value is a move of the object.
 * An object whose own limit of silence is longer, such as a derived source
 * that refreshes once an hour, is kept for twice that limit.
 */
class latent_monitor final : public feed::latent_watch {
public:
    using time_point = std::chrono::system_clock::time_point;

    /**
     * @param interval The shortest time between two samples of one object.
     * @param kept How long a silent object is kept.
     */
    explicit latent_monitor(std::chrono::seconds interval = std::chrono::seconds{10},
                            std::chrono::seconds kept = std::chrono::hours{1})
        : interval_(interval)
        , kept_(kept) {}

    [[nodiscard]] bool due(const std::string& object, time_point at) override {
        const std::lock_guard lock(mu_);
        const auto found = objects_.find(object);
        return found == objects_.end() || at - found->second.sample.at >= interval_;
    }

    void observe(feed::latent_sample sample) override {
        const std::lock_guard lock(mu_);
        const auto at = sample.at;
        const auto [entry, fresh] = objects_.try_emplace(sample.object);
        auto& held = entry->second;
        if (fresh)
            held.since = at;
        if (!sample.values.empty()) {
            double level = 0.0;
            for (const auto& value : sample.values)
                level += value.value;
            held.levels.push_back(level);
            while (held.levels.size() > levels_kept)
                held.levels.pop_front();
        }
        const std::vector<double> levels(held.levels.begin(), held.levels.end());
        held.checks = feed::latent_checks_of(sample, levels, 0.0);
        held.sample = std::move(sample);
    }

    /**
     * @brief Every object the monitor holds, in the order of the names, graded at an instant.
     *
     * The inputs of an object are graded again at the instant given, so an
     * object that stopped stating samples reads as stale and not as it was.
     *
     * @param running The objects that still run. None of them is forgotten,
     *        so a feed that runs and states nothing stays in the answer.
     */
    [[nodiscard]] std::vector<latent_reading> readings(time_point now,
                                                       const std::set<std::string>& running = {}) {
        const std::lock_guard lock(mu_);
        std::erase_if(objects_, [&](const auto& entry) {
            if (running.contains(entry.first))
                return false;
            const auto& sample = entry.second.sample;
            const std::chrono::duration<double> silent = now - sample.at;
            const std::chrono::duration<double> kept = kept_;
            return silent.count() > std::max(kept.count(), 2.0 * sample.stale_after_seconds);
        });
        std::vector<latent_reading> out;
        out.reserve(objects_.size());
        for (auto& [name, held] : objects_) {
            const std::chrono::duration<double> age = now - held.sample.at;
            const std::vector<double> levels(held.levels.begin(), held.levels.end());
            held.checks = feed::latent_checks_of(held.sample, levels, age.count());
            out.push_back({.since = held.since, .sample = held.sample, .checks = held.checks});
        }
        return out;
    }

private:
    /// The samples the motion of an object is read over.
    static constexpr std::size_t levels_kept = 12;

    struct held_object final {
        time_point since;
        feed::latent_sample sample;
        std::vector<feed::latent_check> checks;
        std::deque<double> levels;
    };

    std::chrono::seconds interval_;
    std::chrono::seconds kept_;
    std::mutex mu_;
    std::map<std::string, held_object> objects_;
};

}

#endif
