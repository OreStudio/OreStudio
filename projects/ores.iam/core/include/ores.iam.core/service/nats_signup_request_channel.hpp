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
#ifndef ORES_IAM_CORE_SERVICE_NATS_SIGNUP_REQUEST_CHANNEL_HPP
#define ORES_IAM_CORE_SERVICE_NATS_SIGNUP_REQUEST_CHANNEL_HPP

#include "ores.iam.core/export.hpp"
#include "ores.iam.core/service/signup_request_channel.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include <string>

namespace ores::iam::service {

/**
 * @brief The Authorization header value @p msg carries, or empty when it
 * carries none.
 */
[[nodiscard]] ORES_IAM_CORE_EXPORT std::string
caller_authorization(const ores::nats::message& msg);

/**
 * @brief Asks the inbox for the request that is about a waiting account.
 *
 * The inbox owns the request, its kinds and its states, so every call is that
 * component's own operation and no table is read here. It states nothing about
 * when a request should be raised or retired: those are the caller's rules, and
 * this only carries them.
 */
class ORES_IAM_CORE_EXPORT nats_signup_request_channel final : public signup_request_channel {
public:
    explicit nats_signup_request_channel(ores::nats::service::client& nats);

    [[nodiscard]] bool approvals_enforced(const std::string& authorization) override;

    [[nodiscard]] raised_request raise(const std::string& authorization,
                                       const std::string& reason) override;

    void withdraw(const std::string& authorization,
                  const boost::uuids::uuid& request_id,
                  int version,
                  const std::string& comment) override;

    [[nodiscard]] std::optional<request_state> state(const std::string& authorization,
                                                     const boost::uuids::uuid& request_id) override;

    [[nodiscard]] std::optional<ores::utility::domain::result>
    decide(const std::string& authorization,
           const boost::uuids::uuid& request_id,
           int version,
           const std::string& decision,
           const std::string& comment) override;

private:
    ores::nats::service::client& nats_;
};

}

#endif
