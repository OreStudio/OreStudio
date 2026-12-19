/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.http.server/config/parser.hpp"
#include "ores.database/config/database_configuration.hpp"
#include "ores.http.server/config/parser_exception.hpp"
#include "ores.logging/logging_configuration.hpp"
#include "ores.nats/config/nats_configuration.hpp"
#include "ores.utility/program_options/environment_mapper_factory.hpp"
#include "ores.utility/version/version.hpp"
#include <boost/program_options.hpp>
#include <boost/throw_exception.hpp>
#include <cstdint>
#include <ostream>

namespace {

const std::string more_information("Try '--help' for more information.");
const std::string product_version("OreStudio HTTP Server v" ORES_VERSION);
const std::string build_info(ores::utility::version::build_info());
const std::string usage_error_msg("Usage error: ");

const std::string help_arg("help");
const std::string version_arg("version");

const std::string server_address_arg("address");
const std::string server_port_arg("port");
const std::string server_max_connections_arg("max-connections");
const std::string server_disable_cors_arg("disable-cors");
const std::string server_cors_origins_arg("cors-origins");
const std::string server_identifier_arg("identifier");
const std::string storage_dir_arg("storage-dir");
const std::string web_dir_arg("web-dir");
const std::string site_config_arg("site-config");
const std::string site_env_arg("site-env");
const std::string web_session_name_arg("web-session-name");
const std::string web_session_path_arg("web-session-path");
const std::string http_base_url_arg("http-base-url");
const std::string assistant_host_arg("assistant-host");
const std::string assistant_port_arg("assistant-port");
const std::string assistant_model_arg("assistant-model");
const std::string assistant_context_tokens_arg("assistant-context-tokens");

using boost::program_options::value;
using boost::program_options::variables_map;
using boost::program_options::parsed_options;
using boost::program_options::options_description;

using ores::http::net::http_server_options;
using ores::http::server::config::options;
using ores::http::server::config::parser_exception;

/**
 * @brief Creates the option descriptions.
 */
options_description make_options_description() {
    using ores::database::database_configuration;
    using ores::logging::logging_configuration;
    using ores::nats::config::nats_configuration;

    options_description god("General");
    god.add_options()("help,h", "Display usage and exit.")("version,v",
                                                           "Output version information and exit.");

    const auto lod(logging_configuration::make_options_description("ores.http.server.log"));

    options_description sod("HTTP Server");
    sod.add_options()("address,a",
                      value<std::string>()->default_value("0.0.0.0"),
                      "Address to bind to. Defaults to '0.0.0.0'.")(
        "port,p",
        value<std::uint16_t>()->default_value(8080),
        "Port to listen on. Defaults to 8080.")(
        "max-connections,m",
        value<std::uint32_t>()->default_value(100),
        "Maximum number of concurrent connections. Defaults to 100.")(
        "disable-cors", "Disable CORS support. Enabled by default.")(
        "cors-origins",
        value<std::string>()->default_value("*"),
        "Origins a browser may call from, comma separated. '*' answers any origin "
        "without credentials; naming origins allows credentials to those only. "
        "Defaults to '*'.")("identifier,i",
                            value<std::string>()->default_value("ores-http-server-v1"),
                            "Server identifier for responses.")(
        "worker-threads",
        value<std::uint32_t>()->default_value(0),
        "Threads that run a route handler. Defaults to 0, which selects eight.")(
        "max-inflight-requests",
        value<std::uint32_t>()->default_value(1024),
        "Handlers the pool accepts at once; past it a request is refused 503. "
        "Defaults to 1024.")("bytes-flush-interval",
                             value<std::uint32_t>()->default_value(5),
                             "Seconds between writes of a session's byte totals. Defaults to 5.");

    options_description rod("Rate limits");
    rod.add_options()(
        "open-requests-per-minute",
        value<std::uint32_t>()->default_value(300),
        "Requests one client address may make in a minute to a route that needs no session. "
        "Defaults to 300.")("authenticated-requests-per-minute",
                            value<std::uint32_t>()->default_value(1200),
                            "Requests one account may make in a minute to a route that needs a "
                            "session. Defaults to 1200.")(
        "credential-attempts-per-minute",
        value<std::uint32_t>()->default_value(10),
        "Sign-in and sign-up attempts one client address may make in a minute. Defaults to 10.")(
        "registration-policy-reads-per-minute",
        value<std::uint32_t>()->default_value(120),
        "Registration policy reads one client address may make in a minute. Defaults to 120.")(
        "rate-limit-max-keys",
        value<std::uint32_t>()->default_value(65536),
        "The most clients and accounts tracked at once. Defaults to 65536.")(
        "trusted-proxies",
        value<std::string>()->default_value(""),
        "Comma separated networks whose X-Forwarded-For names the client, such as "
        "127.0.0.1/32. Defaults to none.");

    options_description cod("Object Storage");
    cod.add_options()(storage_dir_arg.c_str(),
                      value<std::string>()->default_value("/var/ores/http-server/storage"),
                      "Root directory for object storage (all buckets live under this path).")(
        web_dir_arg.c_str(),
        value<std::string>()->default_value("/var/ores/http-server/web"),
        "Root directory of the built browser bundle. Empty serves no bundle.")(
        site_config_arg.c_str(),
        value<std::string>()->default_value(""),
        "Site configuration the served client reads. Empty reads ORES_WEB_SITE_CONFIG.")(
        site_env_arg.c_str(),
        value<std::string>()->default_value(""),
        "Environment of the site configuration to serve. Empty takes ORES_WEB_ENV, then the "
        "checkout's environment, then the file's active one.")(
        web_session_name_arg.c_str(),
        value<std::string>()->default_value("ores_web_session"),
        "Name of the session cookie, which carries the deployment's environment.")(
        web_session_path_arg.c_str(),
        value<std::string>()->default_value("/"),
        "Path the session cookie is scoped to, which is the prefix this server is "
        "served under.");

    options_description nod("HTTP service discovery");
    nod.add_options()(http_base_url_arg.c_str(),
                      value<std::string>()->default_value(""),
                      "HTTP base URL advertised via service discovery. "
                      "Defaults to 'http://localhost:{port}'.");

    options_description aod("Assistant");
    aod.add_options()(assistant_host_arg.c_str(),
                      value<std::string>()->default_value("127.0.0.1"),
                      "Host of the llama.cpp server the assistant asks. This server starts none.")(
        assistant_port_arg.c_str(),
        value<std::uint16_t>()->default_value(8081),
        "Port of the llama.cpp server. Defaults to 8081.")(
        assistant_model_arg.c_str(),
        value<std::string>()->default_value("model.gguf"),
        "Model file the llama.cpp server was started with, named in the assistant's status.")(
        assistant_context_tokens_arg.c_str(),
        value<std::uint32_t>()->default_value(65536),
        "Context window, in tokens, the llama.cpp server was started with.");

    const auto natsd(nats_configuration::make_options_description());
    nats_configuration::register_shared_domain();
    const auto dod(database_configuration::make_options_description());

    options_description r;
    r.add(god).add(lod).add(sod).add(rod).add(nod).add(natsd).add(cod).add(aod).add(dod);
    return r;
}

/**
 * @brief Print help text.
 */
void print_help(const options_description& od, std::ostream& info) {
    info << "ORES HTTP Server is the REST API backend for OreStudio." << std::endl
         << "Provides HTTP/REST endpoints with JWT authentication and OpenAPI support." << std::endl
         << std::endl
         << "Usage: ores.http.server [options]" << std::endl
         << std::endl
         << od << std::endl;
}

/**
 * @brief Print the program's version details.
 */
void version(std::ostream& info) {
    info << product_version << std::endl
         << "Copyright (C) 2025 Marco Craveiro." << std::endl
         << "License GPLv3: GNU GPL version 3 or later " << "<http://gnu.org/licenses/gpl.html>."
         << std::endl
         << "This is free software: you are free to change and redistribute it." << std::endl
         << "There is NO WARRANTY, to the extent permitted by law." << std::endl;

    if (!build_info.empty()) {
        info << build_info << std::endl;
        info << "IMPORTANT: build details are NOT for security purposes." << std::endl;
    }
}

/**
 * @brief Reads the server configuration from the variables map.
 */
http_server_options read_server_configuration(const variables_map& vm) {
    http_server_options r;

    r.address = vm[server_address_arg].as<std::string>();
    r.port = vm[server_port_arg].as<std::uint16_t>();
    r.max_connections = vm[server_max_connections_arg].as<std::uint32_t>();
    r.enable_cors = (vm.count(server_disable_cors_arg) == 0);
    r.cors_allowed_origins = vm[server_cors_origins_arg].as<std::string>();
    r.server_identifier = vm[server_identifier_arg].as<std::string>();
    r.worker_threads = vm["worker-threads"].as<std::uint32_t>();
    r.max_inflight_requests = vm["max-inflight-requests"].as<std::uint32_t>();
    r.bytes_flush_interval = std::chrono::seconds(vm["bytes-flush-interval"].as<std::uint32_t>());
    r.open_requests_per_minute = vm["open-requests-per-minute"].as<std::uint32_t>();
    r.authenticated_requests_per_minute =
        vm["authenticated-requests-per-minute"].as<std::uint32_t>();
    r.credential_attempts_per_minute = vm["credential-attempts-per-minute"].as<std::uint32_t>();
    r.registration_policy_reads_per_minute =
        vm["registration-policy-reads-per-minute"].as<std::uint32_t>();
    r.rate_limit_max_keys = vm["rate-limit-max-keys"].as<std::uint32_t>();
    r.trusted_proxies = vm["trusted-proxies"].as<std::string>();

    return r;
}

/**
 * @brief Parses the arguments supplied in the command line and converts them
 * into a configuration object.
 */
std::optional<options> parse_arguments(const std::vector<std::string>& arguments,
                                       std::ostream& info) {
    using ores::database::database_configuration;

    const auto od(make_options_description());
    using ores::utility::program_options::environment_mapper_factory;
    const auto name_mapper(environment_mapper_factory::make_mapper("HTTP_SERVER"));

    variables_map vm;
    boost::program_options::store(
        boost::program_options::command_line_parser(arguments).options(od).run(), vm);
    boost::program_options::store(boost::program_options::parse_environment(od, name_mapper), vm);

    const bool has_version(vm.count(version_arg) != 0);
    const bool has_help(vm.count(help_arg) != 0);

    // Handle help and version
    if (has_help) {
        print_help(od, info);
        return {};
    }

    if (has_version) {
        version(info);
        return {};
    }

    // Parse configuration
    using ores::logging::logging_configuration;
    using ores::nats::config::nats_configuration;

    options r;
    r.logging = logging_configuration::read_options(vm);
    r.server = read_server_configuration(vm);
    r.database = database_configuration::read_options(vm);
    r.nats = nats_configuration::read_options(vm);
    r.http_base_url = vm[http_base_url_arg].as<std::string>();
    r.assistant_host = vm[assistant_host_arg].as<std::string>();
    r.assistant_port = vm[assistant_port_arg].as<std::uint16_t>();
    r.assistant_model = vm[assistant_model_arg].as<std::string>();
    r.assistant_context_tokens = vm[assistant_context_tokens_arg].as<std::uint32_t>();
    r.storage_dir = vm[storage_dir_arg].as<std::string>();
    r.web_dir = vm[web_dir_arg].as<std::string>();
    r.site_config = vm[site_config_arg].as<std::string>();
    r.site_env = vm[site_env_arg].as<std::string>();
    r.web_session_name = vm[web_session_name_arg].as<std::string>();

    return r;
}

}

namespace ores::http::server::config {

std::optional<options> parser::parse(const std::vector<std::string>& arguments,
                                     std::ostream& info,
                                     std::ostream& err) const {

    try {
        return parse_arguments(arguments, info);
    } catch (const parser_exception& e) {
        err << usage_error_msg << e.what() << std::endl << more_information << std::endl;
        BOOST_THROW_EXCEPTION(e);
    } catch (const boost::program_options::error& e) {
        err << usage_error_msg << e.what() << std::endl << more_information << std::endl;
        BOOST_THROW_EXCEPTION(parser_exception(e.what()));
    }
}

}
