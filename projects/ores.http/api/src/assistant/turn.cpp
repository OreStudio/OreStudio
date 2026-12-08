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
#include "ores.http.api/assistant/turn.hpp"
#include <exception>
#include <utility>

namespace ores::http::assistant {

std::string_view to_string(turn_end e) {
    switch (e) {
        case turn_end::done:
            return "done";
        case turn_end::failed:
            return "failed";
        case turn_end::stopped:
            return "stopped";
    }
    return "stopped";
}

turn_writer::turn_writer(store write,
                         std::function<void(const std::string&, const std::string&)> failed)
    : write_(std::move(write))
    , failed_(std::move(failed))
    , worker_([this](const ores::platform::concurrency::stop_token& stop) { run(stop); }) {}

turn_writer::~turn_writer() {
    {
        // Under the mutex, so the stop cannot fall between the writer's check and its wait.
        const std::lock_guard lock(mutex_);
        worker_.request_stop();
    }
    ready_.notify_all();
    if (worker_.joinable())
        worker_.join();
}

void turn_writer::record(turn_write w) noexcept {
    std::string lost;
    try {
        const std::lock_guard lock(mutex_);
        if (!w.end && !queue_.empty() && !queue_.back().end && queue_.back().turn == w.turn) {
            queue_.back() = std::move(w);
            return;
        }
        if (queue_.size() < most_queued) {
            queue_.push_back(std::move(w));
            // The writer and a flush both wait here, so one wake-up could
            // reach the flush and leave the writer asleep.
            ready_.notify_all();
            return;
        }
        ++dropped_;
        lost = w.turn;
    } catch (const std::exception&) {
        return;
    }
    if (failed_)
        failed_(lost, "the queue of the assistant's writes is full");
}

void turn_writer::wait_stored(std::chrono::milliseconds most) {
    std::unique_lock lock(mutex_);
    ready_.wait_for(lock, most, [this] { return queue_.empty() && !writing_; });
}

void turn_writer::flush() {
    std::unique_lock lock(mutex_);
    ready_.wait(lock, [this] { return queue_.empty() && !writing_; });
}

std::uint64_t turn_writer::dropped() const noexcept {
    const std::lock_guard lock(mutex_);
    return dropped_;
}

void turn_writer::run(const ores::platform::concurrency::stop_token& stop) {
    for (;;) {
        turn_write w;
        {
            std::unique_lock lock(mutex_);
            ready_.wait(lock, [this, &stop] { return !queue_.empty() || stop.stop_requested(); });
            if (queue_.empty())
                return;
            w = std::move(queue_.front());
            queue_.pop_front();
            writing_ = true;
        }
        try {
            write_(w);
        } catch (const std::exception& e) {
            if (failed_)
                failed_(w.turn, e.what());
        }
        {
            const std::lock_guard lock(mutex_);
            writing_ = false;
            if (queue_.empty())
                ready_.notify_all();
        }
    }
}

}
