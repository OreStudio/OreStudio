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
#include "ores.inbox.api/messaging/approval_operations_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <span>
#include <stdexcept>
#include <unordered_map>

namespace ores::iam::service {

namespace {

/**
 * @brief Sends @p req as @p authorization and reads the answer.
 *
 * A refusal at the protocol level is thrown rather than returned: the inbox
 * answers a request it could not serve with an error header, not with a
 * response whose result says so.
 */
template <typename Request>
typename Request::response_type send(ores::nats::service::client& nats,
                                     const std::string& authorization,
                                     const Request& req) {
    if (authorization.empty())
        throw std::runtime_error("A sign-up approval request carried no session.");
    std::unordered_map<std::string, std::string> headers;
    headers.emplace(std::string(ores::nats::headers::authorization), authorization);

    const auto& codec = ores::nats::default_wire_codec();
    const auto bytes = codec.encode(req);
    const auto answer =
        nats.request_sync(Request::nats_subject, std::span<const std::byte>(bytes), headers);
    if (const auto it = answer.headers.find(std::string(ores::nats::headers::x_error));
        it != answer.headers.end())
        throw std::runtime_error("The inbox refused " + std::string(Request::nats_subject) + ": " +
                                 it->second);
    auto decoded = codec.decode<typename Request::response_type>(answer.data);
    if (!decoded)
        throw std::runtime_error("The inbox's answer to " + std::string(Request::nats_subject) +
                                 " could not be read.");
    return *decoded;
}

}

std::string bearer_authorization(const std::string& token) {
    return std::string(ores::nats::headers::bearer_prefix) + token;
}

std::string caller_authorization(const ores::nats::message& msg) {
    const auto auth = msg.headers.find(std::string(ores::nats::headers::authorization));
    return auth == msg.headers.end() ? std::string{} : auth->second;
}

nats_signup_request_channel::nats_signup_request_channel(ores::nats::service::client& nats)
    : nats_(nats) {}

bool nats_signup_request_channel::approvals_enforced(const std::string& authorization) {
    const auto answer =
        send(nats_, authorization, ores::inbox::messaging::get_approvals_mode_request{});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The approvals mode could not be read: " + answer.result.message);
    return answer.mode != "auto_approved";
}

raised_request nats_signup_request_channel::raise(const std::string& authorization,
                                                  const std::string& reason) {
    const auto answer =
        send(nats_,
             authorization,
             ores::inbox::messaging::raise_approval_request_request{
                 .kind_code = "iam.account_signup", .reason = reason});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The sign-up approval was not raised: " + answer.result.message);
    return raised_request{.id = answer.request.id, .version = answer.request.version};
}

void nats_signup_request_channel::withdraw(const std::string& authorization,
                                           const boost::uuids::uuid& request_id,
                                           int version,
                                           const std::string& comment) {
    const auto answer =
        send(nats_,
             authorization,
             ores::inbox::messaging::withdraw_approval_request_request{
                 .request_id = boost::uuids::to_string(request_id),
                 .version = version,
                 .comment = comment});
    if (answer.result.outcome != ores::utility::domain::outcome::ok)
        throw std::runtime_error("The request " + boost::uuids::to_string(request_id) +
                                 " was not withdrawn: " + answer.result.message);
}

std::optional<request_state> nats_signup_request_channel::state(const std::string& authorization,
                                                                const boost::uuids::uuid& request_id) {
    const auto answer = send(nats_,
                             authorization,
                             ores::inbox::messaging::get_approval_request{
                                 .request_id = boost::uuids::to_string(request_id)});
    if (answer.result.outcome != ores::utility::domain::outcome::ok || !answer.request)
        return std::nullopt;
    return request_state{.state_code = answer.request->state_code,
                         .version = answer.request->version};
}

std::optional<ores::utility::domain::result>
nats_signup_request_channel::decide(const std::string& authorization,
                                    const boost::uuids::uuid& request_id,
                                    int version,
                                    const std::string& decision,
                                    const std::string& comment) {
    const auto answer =
        send(nats_,
             authorization,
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
