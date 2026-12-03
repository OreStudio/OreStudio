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
#include "ores.iam.core/service/nats_signup_request_channel.hpp"
#include "ores.iam.core/service/internal_request_client.hpp"
#include "ores.inbox.api/messaging/approval_operations_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <stdexcept>

namespace ores::iam::service {

namespace {

/**
 * @brief Asks @p req as @p token and answers the reply.
 *
 * A request the inbox could not serve throws, because a refusal at that level
 * is not an answer: the inbox says why in an error header and no response body
 * follows.
 */
template <typename Request>
typename Request::response_type
ask(ores::nats::service::client& nats, const std::string& token, const Request& req) {
    if (token.empty())
        throw std::runtime_error("A sign-up approval request carried no session.");
    return internal_request_client(nats, token).request(req);
}

}

std::string caller_token(const ores::nats::message& msg) {
    const auto auth = msg.headers.find(std::string(ores::nats::headers::authorization));
    if (auth == msg.headers.end())
        return {};
    const std::string_view value = auth->second;
    constexpr std::string_view prefix = "Bearer ";
    return value.starts_with(prefix) ? std::string(value.substr(prefix.size())) : auth->second;
}

nats_signup_request_channel::nats_signup_request_channel(ores::nats::service::client& nats)
    : nats_(nats) {}

bool nats_signup_request_channel::approvals_enforced(const std::string& token) {
    const auto answer = ask(nats_, token, ores::inbox::messaging::get_approvals_mode_request{});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The approvals mode could not be read: " + answer.result.message);
    return answer.mode != auto_approved_mode;
}

raised_request nats_signup_request_channel::raise(const std::string& token,
                                                  const std::string& reason) {
    const auto answer = ask(nats_,
                            token,
                            ores::inbox::messaging::raise_approval_request_request{
                                .kind_code = std::string(account_signup_kind), .reason = reason});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The sign-up approval was not raised: " + answer.result.message);
    return raised_request{.id = answer.request.id, .version = answer.request.version};
}

void nats_signup_request_channel::withdraw(const std::string& token,
                                           const boost::uuids::uuid& request_id,
                                           int version,
                                           const std::string& comment) {
    const auto answer = ask(nats_,
                            token,
                            ores::inbox::messaging::withdraw_approval_request_request{
                                .request_id = boost::uuids::to_string(request_id),
                                .version = version,
                                .comment = comment});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The request " + boost::uuids::to_string(request_id) +
                                 " was not withdrawn: " + answer.result.message);
}

std::optional<request_state>
nats_signup_request_channel::state(const std::string& token, const boost::uuids::uuid& request_id) {
    const auto answer = ask(nats_,
                            token,
                            ores::inbox::messaging::get_approval_request{
                                .request_id = boost::uuids::to_string(request_id)});
    if (answer.result.outcome != ores::utility::domain::outcome::ok || !answer.request)
        return std::nullopt;
    return request_state{.state_code = answer.request->state_code,
                         .version = answer.request->version};
}

std::optional<ores::utility::domain::result>
nats_signup_request_channel::decide(const std::string& token,
                                    const boost::uuids::uuid& request_id,
                                    int version,
                                    const std::string& decision,
                                    const std::string& comment) {
    const auto answer = ask(nats_,
                            token,
                            ores::inbox::messaging::decide_approval_request_request{
                                .request_id = boost::uuids::to_string(request_id),
                                .version = version,
                                .decision_code = decision,
                                .comment = comment});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        return answer.result;
    return std::nullopt;
}

}
