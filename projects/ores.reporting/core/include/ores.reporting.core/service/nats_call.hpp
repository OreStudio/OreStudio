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
#ifndef ORES_REPORTING_CORE_SERVICE_NATS_CALL_HPP
#define ORES_REPORTING_CORE_SERVICE_NATS_CALL_HPP

#include "ores.logging/logger.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.nats/service/timeouts.hpp"
#include "ores.service/messaging/request_retry.hpp"
#include <algorithm>
#include <chrono>
#include <format>
#include <optional>
#include <string>

namespace ores::reporting::service {

namespace detail {

inline auto& nats_call_lg() {
    static auto instance = ores::logging::make_logger("ores.reporting.service.nats_call");
    return instance;
}

}

/**
 * @brief How a call with a deadline is sent again.
 *
 * Only a request no service took is sent again, with a growing and jittered
 * wait. A request that timed out is not: the service may still be doing the
 * work, and a repeat would start it a second time on a service that is
 * already slow. The attempt count bounds the retries of a missing responder to
 * about 90 s of waits; the deadline bounds the wait for a reply.
 */
inline ores::service::messaging::request_retry_policy patient_call_policy() {
    ores::service::messaging::request_retry_policy policy;
    policy.max_attempts = 8;
    policy.first_delay = std::chrono::seconds{1};
    policy.max_delay = std::chrono::seconds{30};
    policy.retry_timeouts = false;
    return policy;
}

/**
 * @brief Calls another service and states how long the call took.
 *
 * Without a deadline the call waits the default request timeout once. With
 * one, it waits for its reply until the deadline, and sends the request again
 * under @p policy only when no service took it.
 *
 * A call that fails says how long it waited, so a timeout reads as a duration and
 * not as a bare refusal. A call that takes more than five seconds is logged as a
 * warning, before it is slow enough to fail.
 *
 * @param nats The client the call is made with, which decides whose authority it
 *             carries.
 * @param request The request, whose subject and response type its own type states.
 * @param out_error What went wrong when the call gives no answer.
 * @param deadline The instant past which the call gives up, when it may take
 *                 longer than the default request timeout.
 * @param policy How the call is sent again when it has a deadline.
 *
 * @return The answer, or nothing; @p out_error then says why.
 */
template <typename Client, typename Req>
std::optional<typename Req::response_type>
nats_call(Client& nats,
          const Req& request,
          std::string& out_error,
          std::optional<std::chrono::steady_clock::time_point> deadline = std::nullopt,
          ores::service::messaging::request_retry_policy policy = patient_call_policy()) {
    using Resp = typename Req::response_type;
    using namespace ores::logging;
    const auto began = std::chrono::steady_clock::now();
    const auto elapsed_ms = [&] {
        return std::chrono::duration_cast<std::chrono::milliseconds>(
                   std::chrono::steady_clock::now() - began)
            .count();
    };
    try {
        const auto& codec = ores::nats::default_wire_codec();
        const auto body = codec.encode(request);
        const auto exchange = [&](std::chrono::milliseconds timeout) {
            return nats.authenticated_request(Req::nats_subject, body, timeout);
        };
        const auto msg = deadline ?
                             ores::service::messaging::call_with_retry(
                                 [&](const ores::service::messaging::retry_attempt& attempt) {
                                     return exchange(std::max(attempt.budget_left,
                                                              std::chrono::milliseconds{1}));
                                 },
                                 {.deadline = *deadline,
                                  .what = std::string(Req::nats_subject),
                                  .policy = std::move(policy)}) :
                             exchange(ores::nats::service::default_request_timeout);
        const auto took = elapsed_ms();
        ORES_LOG_SEV(detail::nats_call_lg(), took > 5000 ? warn : debug)
            << Req::nats_subject << " answered in " << took << " ms";

        const auto err_it = msg.headers.find("X-Error");
        if (err_it != msg.headers.end()) {
            out_error = std::format("Service error on {}: {}", Req::nats_subject, err_it->second);
            return std::nullopt;
        }
        auto result = codec.decode<Resp>(msg.data);
        if (!result) {
            out_error = std::format(
                "Failed to parse response from {}: {}", Req::nats_subject, result.error().what());
            return std::nullopt;
        }
        return *result;
    } catch (const std::exception& e) {
        out_error = std::format(
            "Exception calling {} after {} ms: {}", Req::nats_subject, elapsed_ms(), e.what());
        ORES_LOG_SEV(detail::nats_call_lg(), error) << out_error;
        return std::nullopt;
    }
}

}

#endif
