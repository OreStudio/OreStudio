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
#ifndef ORES_REPORTING_CORE_SERVICE_MARKET_READINESS_READ_SERVICE_HPP
#define ORES_REPORTING_CORE_SERVICE_MARKET_READINESS_READ_SERVICE_HPP

#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.reporting.core/service/market_readiness.hpp"
#include "ores.reporting.core/service/nats_call.hpp"
#include <functional>
#include <optional>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief Answers what the market makes of a book set's trades, at a date.
 *
 * It composes the three owners of the question: trading resolves what each trade
 * needs, market data answers whether it holds it, and this component decides
 * which trades are complete and states the breaks. Nothing is written, so the
 * answer can be asked again after any publication, and the same question a run
 * asks about itself before it decides can be asked by a person instead.
 *
 * The client it is given decides whose authority the answer is read with: the
 * session's, for a person checking a population, or a run's, for a step. Both
 * reach the same owners and get the same answer about the same party.
 */
class ORES_REPORTING_CORE_EXPORT market_readiness_read_service final {
public:
    /**
     * @brief What a caller states so a read can repair an expired authority.
     *
     * A run's authority is exchanged rather than presented, so it can expire
     * between the grant and the read. A caller that can exchange another says so
     * here; one that presents a session token has nothing to repair.
     */
    using renew_client = std::function<std::optional<ores::nats::service::nats_client>()>;

    explicit market_readiness_read_service(ores::nats::service::nats_client nats,
                                           renew_client renew = {});

    /**
     * @brief The readiness of every trade the books hold.
     *
     * @param book_ids The books to judge. A read names them, because which books
     *                 a party holds is a reference data question and a read that
     *                 answered a population the caller did not name would state
     *                 counts about trades nobody asked about.
     * @param as_of    The business date the points are read at, or nothing for
     *                 now.
     *
     * @return The decided readiness: the counts, the trades and the addresses
     *         that stopped them. A book set that holds no trade is an empty
     *         population rather than a failure, because there is nothing to judge
     *         and the counts say so.
     *
     * @throws std::invalid_argument when @p book_ids is empty.
     * @throws std::runtime_error when an owner refuses a read, which is a
     *         failure to ask the question rather than an answer to it.
     */
    [[nodiscard]] market_readiness read(const std::vector<std::string>& book_ids,
                                        const std::optional<std::string>& as_of);

private:
    /**
     * @brief Calls an owner, and once more with a renewed authority when the
     * first call is refused for a token that expired.
     */
    template <typename Req>
    std::optional<typename Req::response_type> call(const Req& request, std::string& error) {
        auto answer = nats_call(nats_, request, error);
        if (answer || !renew_ || !error.contains("token_expired"))
            return answer;
        auto renewed = renew_();
        if (!renewed)
            return answer;
        nats_ = std::move(*renewed);
        error.clear();
        return nats_call(nats_, request, error);
    }

    ores::nats::service::nats_client nats_;
    renew_client renew_;
};

}

#endif
