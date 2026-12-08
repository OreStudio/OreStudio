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
#ifndef ORES_HTTP_API_ASSISTANT_TURN_HPP
#define ORES_HTTP_API_ASSISTANT_TURN_HPP

#include "ores.http.api/export.hpp"
#include "ores.platform/concurrency/stoppable_thread.hpp"
#include <chrono>
#include <condition_variable>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <functional>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>

namespace ores::http::assistant {

/**
 * @brief How a streamed answer ended: the model finished it, the model's
 * server failed, or the client left before either.
 */
enum class turn_end { done, failed, stopped };

[[nodiscard]] ORES_HTTP_API_EXPORT std::string_view to_string(turn_end e);

/**
 * @brief One write of an exchange: the answer and the reasoning as they
 * stand. Without an end it is a snapshot of an answer still being written;
 * with one it settles the exchange, and @c event is the event the stream sent
 * with it, as JSON.
 */
struct turn_write final {
    std::string tenant_id;
    std::string turn;
    std::string answer;
    std::string thought;
    std::optional<turn_end> end;
    std::string event;
};

/**
 * @brief The stream's persistence seam. The call must not block the io
 * thread: an implementation queues, and another thread writes.
 */
class ORES_HTTP_API_EXPORT turn_sink {
public:
    virtual ~turn_sink() = default;
    virtual void record(turn_write w) noexcept = 0;

    /**
     * @brief Waits, at most @p most, until every write recorded so far is
     * stored. A question asked as the answer before it ends must read that
     * answer, and the answer is stored by another thread. Never call it on
     * the io thread.
     */
    virtual void wait_stored(std::chrono::milliseconds most) = 0;
};

/**
 * @brief The one thread that writes exchanges to their store.
 *
 * The stream hands it writes from the io thread, where a database call would
 * stall every connection the gateway holds. Its queue is bounded. A snapshot
 * replaces a waiting snapshot of the same exchange, so a slow store costs
 * snapshots and never the record that settles an exchange; a write beyond the
 * bound is dropped and counted. On destruction it writes what it holds and
 * joins, so a clean stop settles every answer the gateway closed.
 */
class ORES_HTTP_API_EXPORT turn_writer final : public turn_sink {
public:
    using store = std::function<void(const turn_write&)>;

    /**
     * @param write stores one write; it may throw, and the failure is given to @p failed.
     * @param failed is told the exchange a write was lost for and why. It
     * never receives the text of a question or an answer.
     */
    explicit turn_writer(
        store write,
        std::function<void(const std::string& turn, const std::string& why)> failed = {});
    ~turn_writer() override;
    turn_writer(const turn_writer&) = delete;
    turn_writer& operator=(const turn_writer&) = delete;

    void record(turn_write w) noexcept override;
    void wait_stored(std::chrono::milliseconds most) override;

    /// Waits until nothing is queued or being written; a test seam.
    void flush();

    /// How many writes the bounded queue refused.
    [[nodiscard]] std::uint64_t dropped() const noexcept;

    static constexpr std::size_t most_queued = 64;

private:
    void run(const ores::platform::concurrency::stop_token& stop);

    store write_;
    std::function<void(const std::string&, const std::string&)> failed_;
    mutable std::mutex mutex_;
    std::condition_variable ready_;
    std::deque<turn_write> queue_;
    bool writing_ = false;
    std::uint64_t dropped_ = 0;
    ores::platform::concurrency::jthread worker_;
};

}

#endif
