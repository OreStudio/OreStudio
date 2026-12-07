/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_HTTP_CORE_ROUTES_ASSISTANT_ROUTES_HPP
#define ORES_HTTP_CORE_ROUTES_ASSISTANT_ROUTES_HPP

#include "ores.http.api/assistant/llama.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/mcp/operation_catalogue.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http.core/export.hpp"
#include "ores.logging/logger.hpp"
#include <cstddef>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <unordered_set>

namespace ores::http::server::routes {

/**
 * @brief The assistant: a question about what a person can do in ORE, answered
 * by a local model from the operations that person may call.
 *
 * The question is searched in the operation catalogue, the matches are handed
 * to the model as numbered passages, and the answer streams back with its
 * citations. Nothing is called: the assistant names operations and holds none
 * of ORE's data.
 *
 * A model answers one question at a time, so the streams are few: a person
 * holds one, and all people together hold @c most_streams.
 */
class ORES_HTTP_CORE_EXPORT assistant_routes final {
public:
    assistant_routes(assistant::settings server,
                     std::shared_ptr<const mcp::operation_catalogue> catalogue,
                     std::size_t most_streams = 2);

    void register_routes(const std::shared_ptr<http::net::router>& router,
                         const std::shared_ptr<http::openapi::endpoint_registry>& registry);

    /// Whether the model server answers.
    boost::asio::awaitable<domain::http_response> status(const domain::http_request& req);

    /// The streamed answer to a question, or why there is none.
    domain::http_response ask(const domain::http_request& req);

private:
    inline static std::string_view logger_name = "ores.http.server.routes.assistant_routes";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

    /**
     * @brief The streams that are open, and who holds each.
     *
     * A handler runs on a worker thread and a stream ends on the io thread, so
     * the places are guarded.
     */
    struct places final {
        std::mutex mutex;
        std::size_t open = 0;
        std::unordered_set<std::string> holders;
    };

    assistant::settings server_;
    std::shared_ptr<const mcp::operation_catalogue> catalogue_;
    std::size_t most_streams_;
    std::shared_ptr<places> places_;
};

}

#endif
