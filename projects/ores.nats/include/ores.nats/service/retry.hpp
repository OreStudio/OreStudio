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
#ifndef ORES_NATS_SERVICE_RETRY_HPP
#define ORES_NATS_SERVICE_RETRY_HPP

#include "ores.logging/logger.hpp"
#include "ores.platform/concurrency/backoff.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/asio/steady_timer.hpp>
#include <boost/asio/this_coro.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/system/system_error.hpp>
#include <chrono>
#include <string_view>

namespace ores::nats::service {

/**
 * @brief Retries an async operation with exponential backoff.
 *
 * @param fn Callable returning boost::asio::awaitable<void>. Must throw
 *           std::exception on failure.
 * @param operation_name Human-readable name logged on each retry.
 * @param initial_delay Delay before the first retry.
 * @param max_delay Upper bound on the per-retry delay.
 * @param max_retries Maximum number of retries (-1 = retry indefinitely).
 * @param level The severity each failed attempt is logged at. A failure is a
 *              warning by default; a caller whose attempt fails while it waits
 *              for something expected to arrive, such as data a later step
 *              writes, logs it lower.
 *
 * Logs each failure at @p level and waits before the next attempt.
 * Throws the last exception if max_retries is exhausted.
 */
template <typename Fn>
boost::asio::awaitable<void>
retry_with_backoff(Fn&& fn,
                   std::string_view operation_name,
                   std::chrono::milliseconds initial_delay = std::chrono::seconds(1),
                   std::chrono::milliseconds max_delay = std::chrono::seconds(30),
                   int max_retries = -1,
                   ores::logging::severity_level level = ores::logging::warn) {

    using namespace ores::logging;
    // Named for the retry rather than for the logger it makes: a unity build
    // puts this header in the same unit as other files that hold a
    // logger_name, and a local that hides one of those is C4459, which this
    // build treats as an error.
    static const std::string_view retry_logger_name = "ores.nats.service.retry";
    static auto& lg = []() -> auto& {
        static auto instance = make_logger(retry_logger_name);
        return instance;
    }();

    const ores::platform::concurrency::exponential_backoff backoff{initial_delay, max_delay};
    for (int attempt = 0;; ++attempt) {
        const auto delay = backoff.after(static_cast<std::size_t>(attempt) + 1);
        bool failed = false;
        try {
            co_await fn();
            co_return;
        } catch (const boost::system::system_error& e) {
            // Propagate cancellation (SIGTERM/SIGQUIT) immediately.
            // Treat all other system errors (e.g. "No responders available")
            // as transient and subject to the normal retry/backoff logic.
            if (e.code() == boost::asio::error::operation_aborted)
                throw;
            if (max_retries >= 0 && attempt >= max_retries)
                throw;
            ORES_LOG_SEV(lg, level)
                << operation_name << " failed (attempt " << (attempt + 1) << "): " << e.what()
                << ". Retrying in " << delay.count() << " ms.";
            failed = true;
        } catch (const std::exception& e) {
            if (max_retries >= 0 && attempt >= max_retries)
                throw;

            ORES_LOG_SEV(lg, level)
                << operation_name << " failed (attempt " << (attempt + 1) << "): " << e.what()
                << ". Retrying in " << delay.count() << " ms.";
            failed = true;
        }

        // co_await is not allowed inside a catch handler — do the sleep here.
        if (failed) {
            const auto ex = co_await boost::asio::this_coro::executor;
            boost::asio::steady_timer timer(ex, delay);
            co_await timer.async_wait(boost::asio::use_awaitable);
        }
    }
}

} // namespace ores::nats::service

#endif
