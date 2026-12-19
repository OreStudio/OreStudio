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
#ifndef ORES_HTTP_ROUTES_REPORTING_RUN_ROUTES_HPP
#define ORES_HTTP_ROUTES_REPORTING_RUN_ROUTES_HPP

#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.refdata.api/domain/book.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.api/messaging/report_trade_market_readiness_protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <map>
#include <memory>
#include <optional>
#include <string>
#include <vector>

namespace ores::http::routes::reporting {

/**
 * @brief The runs a report raises: starting one, the runs of one report, one
 * run's page and the problems it recorded.
 */
class run_routes {
public:
    /// One run as the runs list draws it.
    struct run_view {
        boost::uuids::uuid id;
        std::string name;
        std::string state_name;
        std::optional<std::string> health;
        std::optional<std::chrono::system_clock::time_point> started_at;
        std::optional<std::chrono::system_clock::time_point> completed_at;
        std::optional<std::chrono::system_clock::time_point> priced_at;
        std::optional<std::string> device;
    };

    /**
     * @brief The runs of one report, newest first, with the state each reached.
     *
     * A run with no start sorts after every run that has one, which is where a
     * list newest first draws a run the service has not stamped yet.
     */
    static std::string runs_json(std::vector<run_view> runs);

    /**
     * @brief The books a readiness read found, keyed by the id its rows carry.
     *
     * A read that is refused or fails gives no books, and the names go with them.
     */
    static std::map<std::string, std::string>
    names_of(const std::vector<ores::refdata::domain::book>& books);

    /**
     * @brief What one run left out, book by book: the answer a run's page reads.
     *
     * The three counts are the run's own rows copied. The book's name is read
     * beside them, so a name that cannot be read leaves the book's id standing
     * rather than leaving out the book.
     */
    static std::string
    books_json(const std::vector<ores::reporting::messaging::report_book_trade_readiness>& books,
               const std::map<std::string, std::string>& names);

    /**
     * @brief What the market makes of a book set's trades: the answer a readiness
     * page reads.
     *
     * The counts, the breaks and the trades are the service's own, so a screen
     * draws them and derives none. The books are named beside their counts, and a
     * name that cannot be read leaves the book's id standing.
     */
    static std::string
    market_readiness_json(const ores::reporting::messaging::get_market_readiness_response& reply,
                          const std::map<std::string, std::string>& names);

    /**
     * @brief Register this unit's routes on the router and the registry.
     */
    static void register_routes(std::shared_ptr<ores::http::net::router> router,
                                std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                ores::nats::service::nats_client& session);
};

}

#endif
