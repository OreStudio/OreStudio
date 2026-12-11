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
#ifndef ORES_SYNTHETIC_SERVICE_GENERATOR_FLEET_HPP
#define ORES_SYNTHETIC_SERVICE_GENERATOR_FLEET_HPP

#include "feed_node_halt.hpp"
#include "generator_runner.hpp"
#include "latent_monitor.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "running_set.hpp"
#include "shared_surfaces.hpp"
#include <algorithm>
#include <cstddef>
#include <iterator>
#include <memory>
#include <mutex>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/**
 * @brief Every generator the service runs, demanded or manual, and the names they publish.
 *
 * The runner the operator drives belongs to the fleet, and each adapter takes its own runner
 * into it, so one place answers what runs now and one stop reaches a feed whichever run holds
 * it. The running set is the union of the demanded runs and the manual ones: a feed reads as
 * running for the screens whatever started it.
 */
class generator_fleet final {
public:
    generator_fleet() = default;
    ~generator_fleet() = default;

    generator_fleet(const generator_fleet&) = delete;
    generator_fleet& operator=(const generator_fleet&) = delete;

    /** The set every runner of the service claims the feeds it runs in. */
    [[nodiscard]] running_set& running_names() {
        return names_;
    }

    /** Where every feed of the service states its latent values, and a read takes them. */
    [[nodiscard]] const std::shared_ptr<latent_monitor>& latent() const {
        return latent_;
    }

    /** The latent surfaces the adapters share, so every vendor quotes one market. */
    [[nodiscard]] shared_surfaces& surfaces() {
        return surfaces_;
    }

    /** The latent swaption surfaces the adapters share. */
    [[nodiscard]] shared_swaption_surfaces& swaption_surfaces() {
        return swaption_surfaces_;
    }

    /** The latent cap and floor surfaces the adapters share. */
    [[nodiscard]] shared_cap_floor_surfaces& cap_floor_surfaces() {
        return cap_floor_surfaces_;
    }

    /**
     * @brief The source names of the feeds the service runs now.
     *
     * A shared surface runs under its feed's own name while any adapter holds it, though each
     * hold runs under a name of its own, so the screens read the surface feed as running.
     */
    [[nodiscard]] std::vector<std::string> running_source_names() const {
        auto out = names_.names();
        for (const auto& surface : surfaces_.held())
            out.push_back(surface->source_name());
        for (const auto& surface : swaption_surfaces_.held())
            out.push_back(surface->source_name());
        for (const auto& surface : cap_floor_surfaces_.held())
            out.push_back(surface->source_name());
        return out;
    }

    /**
     * @brief The feeds the service runs now, each with where its run started.
     *
     * The runs of every runner are read once each, and no source name runs in two
     * runners, so a feed appears once. A held surface appears under its feed's own name,
     * beside the holds of its adapters. The answer is in source name order.
     */
    [[nodiscard]] std::vector<running_feed_start> running_feeds() const {
        auto out = manual_.running_feeds();
        for (const auto& surface : surfaces_.held())
            out.push_back({.source_name = surface->source_name(),
                           .start = surface->start_source(),
                           .watch_subjects = surface->vendor_watch_subjects()});
        for (const auto& surface : swaption_surfaces_.held())
            out.push_back({.source_name = surface->source_name(),
                           .start = surface->start_source(),
                           .watch_subjects = surface->vendor_watch_subjects()});
        for (const auto& surface : cap_floor_surfaces_.held())
            out.push_back({.source_name = surface->source_name(),
                           .start = surface->start_source(),
                           .watch_subjects = surface->vendor_watch_subjects()});
        for (const auto* runner : attached()) {
            auto more = runner->running_feeds();
            out.insert(out.end(),
                       std::make_move_iterator(more.begin()),
                       std::make_move_iterator(more.end()));
        }
        std::ranges::sort(out, {}, &running_feed_start::source_name);
        return out;
    }

    /** How many feeds the service runs now. */
    [[nodiscard]] std::size_t running_count() const {
        return names_.size();
    }

    /**
     * @brief Starts the feed an operator asked for, keyed by the id of its config.
     *
     * Returns false, and starts nothing, when a run of the feed's source name already
     * publishes it.
     */
    bool start_manual(std::string feed_config_id,
                      std::shared_ptr<ores::marketdata::domain::i_feed> feed) {
        return manual_.start_manual(std::move(feed_config_id), std::move(feed));
    }

    /** Stops the feed with this source name, whichever run of the fleet holds it. */
    std::size_t stop_source(const std::string& source_name) {
        std::size_t stopped = manual_.stop_source(source_name);
        for (auto* runner : attached())
            stopped += runner->stop_source(source_name);
        return stopped;
    }

    /** Stops every run of the fleet, demanded and manual alike, and answers how many. */
    std::size_t stop_all() {
        std::size_t stopped = manual_.stop_all();
        for (auto* runner : attached())
            stopped += runner->stop_all();
        return stopped;
    }

    /**
     * @brief The nodes that publish nothing, as the graph last read them.
     *
     * Written when a stop or a start lands, read by a feed on every tick: a node whose
     * input stopped states nothing from that moment, rather than publishing the last
     * value its input left on the board.
     */
    void set_halted(std::set<std::string> halted) {
        halt_.set(std::move(halted));
    }

    /** Whether the node of this name publishes nothing. */
    [[nodiscard]] bool is_halted(const std::string& node_name) const {
        return halt_.contains(node_name);
    }

    /**
     * @brief A runner's place in the fleet, given back when the hold ends.
     *
     * The fleet reads a runner through a pointer, so a runner that is destroyed while the
     * fleet still names it is read after its end. The hold lives with the runner's owner
     * and ends before the runner does, whatever path replaces or drops that owner.
     */
    class attachment final {
    public:
        attachment() = default;
        attachment(const attachment&) = delete;
        attachment& operator=(const attachment&) = delete;
        attachment(attachment&& other) noexcept
            : fleet_(std::exchange(other.fleet_, nullptr))
            , runner_(std::exchange(other.runner_, nullptr)) {}
        attachment& operator=(attachment&& other) noexcept {
            if (this != &other) {
                release();
                fleet_ = std::exchange(other.fleet_, nullptr);
                runner_ = std::exchange(other.runner_, nullptr);
            }
            return *this;
        }
        ~attachment() {
            release();
        }

        /** Gives the runner back now; a hold that holds nothing does nothing. */
        void release() noexcept {
            if (fleet_ != nullptr)
                fleet_->detach(*runner_);
            fleet_ = nullptr;
            runner_ = nullptr;
        }

    private:
        friend class generator_fleet;
        attachment(generator_fleet& fleet, generator_runner& runner)
            : fleet_(&fleet)
            , runner_(&runner) {}

        generator_fleet* fleet_ = nullptr;
        generator_runner* runner_ = nullptr;
    };

    /**
     * @brief Takes an adapter's runner into the fleet, so its runs are read and stopped here.
     *
     * The fleet names the runner for as long as the answer lives, so the answer must not
     * outlive the runner.
     */
    [[nodiscard]] attachment attach(generator_runner& runner) {
        std::lock_guard lock(mu_);
        attached_.push_back(&runner);
        return attachment(*this, runner);
    }

private:
    void detach(generator_runner& runner) noexcept {
        std::lock_guard lock(mu_);
        std::erase(attached_, &runner);
    }

    std::vector<generator_runner*> attached() const {
        std::lock_guard lock(mu_);
        return attached_;
    }

    mutable std::mutex mu_;
    std::vector<generator_runner*> attached_;
    feed_node_halt halt_;
    shared_surfaces surfaces_;
    shared_swaption_surfaces swaption_surfaces_;
    shared_cap_floor_surfaces cap_floor_surfaces_;
    std::shared_ptr<latent_monitor> latent_ = std::make_shared<latent_monitor>();
    running_set names_;
    // The runner the operator drives. No generator is offered to it, because a manual run is
    // built from a feed's config by the verb that asks for it.
    generator_runner manual_{[] { return std::vector<generator_offer>{}; }, &names_};
};

}

#endif
