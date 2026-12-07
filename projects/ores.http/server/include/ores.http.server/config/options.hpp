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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_options_header.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_HTTP_SERVER_CONFIG_OPTIONS_HPP
#define ORES_HTTP_SERVER_CONFIG_OPTIONS_HPP

#include "ores.database/domain/database_options.hpp"
#include "ores.http.api/net/http_server_options.hpp"
#include "ores.logging/logging_options.hpp"
#include "ores.nats/config/nats_options.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <cstdint>
#include <iosfwd>
#include <optional>
#include <string>
#include <tuple>

namespace ores::http::server::config {

/**
 * @brief All of the configuration options required by the HTTP server.
 */
struct options final {
    /**
     * @brief Configuration options related to logging, if any.
     */
    std::optional<ores::logging::logging_options> logging;
    /**
     * @brief Configuration related to HTTP server operations.
     */
    http::net::http_server_options server;
    /**
     * @brief Configuration related to database operations.
     */
    ores::database::database_options database;
    /**
     * @brief Configuration related to NATS messaging.
     */
    ores::nats::config::nats_options nats;
    /**
     * @brief Root directory for object storage (all buckets live under this path).
     *
     * Each bucket maps to a subdirectory of this root. The server names no
     * bucket of its own: it creates one on the first write to it, so the
     * callers' bucket and key protocol decides what appears here.
     */
    std::string storage_dir{"/var/ores/http-server/storage"};
    /**
     * @brief The name the session cookie is issued under.
     *
     * Carries this deployment's environment, so two deployments on one host cannot
     * overwrite each other's session. Over TLS the server adds the __Host- prefix a
     * Secure cookie requires.
     */
    std::string web_session_name{"ores_web_session"};
    /**
     * @brief The path the session cookie is scoped to.
     *
     * A screen served under a prefix keeps its own session, so the cookie's path is
     * that prefix. Without it two sessions of one deployment, one from this server and
     * one from the BFF, would be stored under the same name and overwrite each other.
     */
    std::string web_session_path{"/"};
    /**
     * @brief The built browser bundle this server answers for, when there is one.
     *
     * The directory a build wrote: index.html, the assets/ it names, and the
     * prebuilt copies beside them. Empty means the server serves no bundle, and a
     * directory that is not there is logged and skipped rather than served empty.
     */
    std::string web_dir{"/var/ores/http-server/web"};
    /**
     * @brief The site configuration the served client reads, the BFF's environments.json.
     *
     * Empty reads the file ORES_WEB_SITE_CONFIG names. Without one, the server
     * answers no site routes and logs why.
     */
    std::string site_config;
    /**
     * @brief The environment of the site configuration this server serves.
     *
     * Empty chooses it as the BFF does: ORES_WEB_ENV, the checkout's
     * ORES_ENV_NAME, the file's active environment, then its first.
     */
    std::string site_env;
    /**
     * @brief Override for the HTTP base URL advertised via NATS service discovery.
     *
     * If empty, defaults to "http://localhost:{server.port}".
     */
    std::string http_base_url;
    /**
     * @brief Host of the llama.cpp server the assistant asks.
     *
     * The deployment runs that server; this server starts none.
     */
    std::string assistant_host{"127.0.0.1"};
    /**
     * @brief Port of the llama.cpp server the assistant asks.
     */
    std::uint16_t assistant_port{8081};
    /**
     * @brief The model file the llama.cpp server was started with.
     *
     * It is named in the assistant's status and in the command that starts the server.
     */
    std::string assistant_model{"model.gguf"};
    /**
     * @brief The context window, in tokens, the llama.cpp server was started with.
     */
    std::uint32_t assistant_context_tokens{65536};
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<options>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"logging", &options::logging},
        ::ores::utility::codec::field{"server", &options::server},
        ::ores::utility::codec::field{"database", &options::database},
        ::ores::utility::codec::field{"nats", &options::nats},
        ::ores::utility::codec::field{"storage_dir", &options::storage_dir},
        ::ores::utility::codec::field{"web_session_name", &options::web_session_name},
        ::ores::utility::codec::field{"web_session_path", &options::web_session_path},
        ::ores::utility::codec::field{"web_dir", &options::web_dir},
        ::ores::utility::codec::field{"site_config", &options::site_config},
        ::ores::utility::codec::field{"site_env", &options::site_env},
        ::ores::utility::codec::field{"http_base_url", &options::http_base_url},
        ::ores::utility::codec::field{"assistant_host", &options::assistant_host},
        ::ores::utility::codec::field{"assistant_port", &options::assistant_port},
        ::ores::utility::codec::field{"assistant_model", &options::assistant_model},
        ::ores::utility::codec::field{"assistant_context_tokens",
                                      &options::assistant_context_tokens},
    };
}

static_assert(::ores::utility::codec::names_every_member<options>(),
              "options has a member its wire shape does not name");

std::ostream& operator<<(std::ostream& s, const options& v);


}

#endif
