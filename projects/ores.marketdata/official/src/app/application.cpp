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
#include "ores.marketdata.official/app/application.hpp"
#include "ores.http.client/net/transport.hpp"
#include "ores.iam.client/client/service_token_provider.hpp"
#include "ores.marketdata.official/app/official_adapter.hpp"
#include "ores.marketdata.official/domain/banxico.hpp"
#include "ores.marketdata.official/domain/bcb.hpp"
#include "ores.marketdata.official/domain/bcch.hpp"
#include "ores.marketdata.official/domain/boc.hpp"
#include "ores.marketdata.official/domain/boe.hpp"
#include "ores.marketdata.official/domain/boj.hpp"
#include "ores.marketdata.official/domain/cnb.hpp"
#include "ores.marketdata.official/domain/ecb.hpp"
#include "ores.marketdata.official/domain/frankfurter.hpp"
#include "ores.marketdata.official/domain/fred.hpp"
#include "ores.marketdata.official/domain/mas.hpp"
#include "ores.marketdata.official/domain/norges_bank.hpp"
#include "ores.marketdata.official/domain/nyfed.hpp"
#include "ores.marketdata.official/domain/rba.hpp"
#include "ores.marketdata.official/domain/riksbank.hpp"
#include "ores.marketdata.official/domain/secret.hpp"
#include "ores.marketdata.official/domain/stoppable_transport.hpp"
#include "ores.marketdata.official/domain/treasury.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/environment/real_environment_provider.hpp"
#include "ores.service/service/domain_service_runner.hpp"
#include "ores.service/service/heartbeat_publisher.hpp"
#include "ores.utility/version/version.hpp"
#include "ores.vault.client/client/service_password.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <cstdlib>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

namespace ores::marketdata::official::app {

using namespace ores::logging;

namespace {

constexpr std::string_view service_name = "ores.marketdata.official";
constexpr std::string_view service_version = ORES_VERSION;

/**
 * The process environment, which a ref of the =env:= form reads.
 *
 * Every publisher that needs a key names a vault secret today. This stands for
 * the publisher whose key no vault holds, and for a checkout that states it in
 * the environment file.
 */
domain::environment_lookup process_environment() {
    return [](const char* name) {
        return ores::platform::environment::real_environment_provider().get(name);
    };
}

/**
 * How this unit asks the vault for a publisher's key.
 *
 * The deployment places a key pair for the consumer the unit runs as, and the
 * keys are sealed to the account that consumer acts for. A checkout places no
 * key pair, and then every ref that names the vault reports that rather than
 * reading a variable of the same name.
 */
std::optional<domain::vault_lookup>
vault_from_placed_key(const ores::nats::config::nats_options& nats) {
    const auto consumer = ores::vault::client::consumer_from_environment();
    if (!consumer)
        return std::nullopt;

    return [&nats, consumer = *consumer](
               std::string_view name) -> std::expected<std::string, std::string> {
        try {
            const auto value = ores::vault::client::resolve_placed_secret(nats, consumer, name);
            if (!value)
                return std::unexpected("the platform placed no key pair for " + consumer +
                                       ", so no secret can be asked for");
            return *value;
        } catch (const std::exception& e) {
            return std::unexpected(e.what());
        }
    };
}

/**
 * The account the deployment states for this unit.
 *
 * The environment file carries the account the adapter signs in as, and the
 * unit's EnvironmentFile hands the whole file to the process. A hand-stated
 * environment may name none, and then the adapter reads the store without a
 * session.
 */
std::string deployment_account() {
    const auto* name = std::getenv("ORES_DB_MARKETDATA_OFFICIAL_USER");
    return name ? name : "";
}

/// The account the BCCH adapter signs in with.
std::expected<domain::bcch_account, std::string>
read_bcch_account(const domain::vault_lookup& vault) {
    auto user = domain::resolve_secret("vault:publishers/bcch_user", process_environment(), vault);
    if (!user)
        return std::unexpected(user.error());
    auto password =
        domain::resolve_secret("vault:publishers/bcch_password", process_environment(), vault);
    if (!password)
        return std::unexpected(password.error());
    return domain::bcch_account{std::move(*user), std::move(*password)};
}

}

boost::asio::awaitable<void> application::run(boost::asio::io_context& io_ctx,
                                              const config::options& cfg) const {
    ORES_LOG_SEV(lg(), info) << ores::utility::version::format_startup_message(
        std::string(service_name), 0, 1);
    ORES_LOG_SEV(lg(), info) << "Frankfurter : " << cfg.frankfurter_url;
    ORES_LOG_SEV(lg(), info) << "New York Fed: " << cfg.nyfed_url;
    ORES_LOG_SEV(lg(), info) << "ECB         : " << cfg.ecb_url;
    ORES_LOG_SEV(lg(), info) << "BoE         : " << cfg.boe_url;
    ORES_LOG_SEV(lg(), info) << "BoC         : " << cfg.boc_url;
    ORES_LOG_SEV(lg(), info) << "BoJ         : " << cfg.boj_url;
    ORES_LOG_SEV(lg(), info) << "Norges Bank : " << cfg.norges_bank_url;
    ORES_LOG_SEV(lg(), info) << "Riksbank    : " << cfg.riksbank_url;
    ORES_LOG_SEV(lg(), info) << "RBA         : " << cfg.rba_url;
    ORES_LOG_SEV(lg(), info) << "BCB         : " << cfg.bcb_url;
    ORES_LOG_SEV(lg(), info) << "Banxico     : " << cfg.banxico_url;
    ORES_LOG_SEV(lg(), info) << "BCCh        : " << cfg.bcch_url;
    ORES_LOG_SEV(lg(), info) << "CNB         : " << cfg.cnb_url;
    ORES_LOG_SEV(lg(), info) << "MAS         : " << cfg.mas_url;
    ORES_LOG_SEV(lg(), info) << "Treasury    : " << cfg.treasury_url;
    ORES_LOG_SEV(lg(), info) << "FRED        : " << cfg.fred_url;
    ORES_LOG_SEV(lg(), info) << "Sources     : " << cfg.sources.size();
    ORES_LOG_SEV(lg(), info) << "Backfill    : " << cfg.backfill_days << " days";
    ORES_LOG_SEV(lg(), info) << "Poll        : every " << cfg.poll_minutes << " minutes";

    ores::nats::service::client nats(cfg.nats);
    nats.connect();

    // The store's two verbs demand a session, and the deployment places this
    // unit's password as a secret its own account owns. Without a placed key pair
    // there is no session to build: the adapter says so once and every source
    // fetches its backfill window.
    const auto account = cfg.account.empty() ? deployment_account() : cfg.account;
    std::optional<ores::nats::service::nats_client> session;
    constexpr std::string_view no_session =
        "so the cache horizon is read without a session and every source fetches its backfill "
        "window.";
    if (account.empty()) {
        ORES_LOG_SEV(lg(), warn) << "The environment states no account, " << no_session;
    } else if (const auto placed = ores::vault::client::placed_credential_from_environment()) {
        if (const auto password = ores::vault::client::resolve_placed_password(cfg.nats, *placed)) {
            try {
                session.emplace(
                    nats, ores::iam::client::make_service_token_provider(nats, account, *password));
            } catch (const std::exception& e) {
                // A deployment that placed a key pair expects this unit to ask
                // the store, so a refused sign-in names what it tried and stops
                // rather than reading without a session.
                ORES_LOG_SEV(lg(), error)
                    << "Signing in as " << account << ", proving itself to be " << placed->consumer
                    << " with the password in " << placed->secret << ", was refused: " << e.what();
                throw;
            }
            ORES_LOG_SEV(lg(), info)
                << "Signs in as " << account << ", proving itself to be " << placed->consumer;
        } else {
            ORES_LOG_SEV(lg(), warn)
                << "No key pair is placed for " << placed->consumer << ", " << no_session;
        }
    } else {
        ORES_LOG_SEV(lg(), warn) << "The deployment states no consumer, " << no_session;
    }

    // The keys a public publisher asks for live in the vault, sealed to the
    // account this unit acts for. The keys go to the fetchers and never to the
    // log: a refusal names the ref, and a resolved key is not printed at all.
    const auto placed_vault = vault_from_placed_key(cfg.nats);
    const domain::vault_lookup vault = placed_vault ? *placed_vault : domain::vault_lookup{};

    // Every fetcher reads through one transport that a shutdown closes, so a stop does not
    // wait for the rest of a window's requests.
    http::client::net::beast_transport network;
    domain::stoppable_transport transport(network);
    domain::frankfurter_fetcher frankfurter(transport, cfg.frankfurter_url);
    domain::nyfed_fetcher nyfed(transport, cfg.nyfed_url);
    domain::ecb_fetcher ecb(transport, cfg.ecb_url);
    domain::boe_fetcher boe(transport, cfg.boe_url);
    domain::boc_fetcher boc(transport, cfg.boc_url);
    domain::boc_fx_fetcher boc_fx(transport, cfg.boc_url);
    domain::boj_fetcher boj(transport, cfg.boj_url);
    domain::norges_bank_fetcher norges_bank(transport, cfg.norges_bank_url);
    auto riksbank_key =
        domain::resolve_secret("vault:publishers/riksbank_api_key", process_environment(), vault);
    if (!riksbank_key)
        ORES_LOG_SEV(lg(), info) << "The Riksbank is read without a key, at its lower quota: "
                                 << riksbank_key.error();
    domain::riksbank_fetcher riksbank(
        transport,
        cfg.riksbank_url,
        riksbank_key ? std::optional<std::string>(std::move(*riksbank_key)) : std::nullopt);
    domain::rba_fetcher rba(transport, cfg.rba_url);
    domain::bcb_fetcher bcb(transport, cfg.bcb_url);
    domain::banxico_fetcher banxico(
        transport,
        cfg.banxico_url,
        domain::resolve_secret("vault:publishers/banxico_api_key", process_environment(), vault));
    domain::bcch_fetcher bcch(transport, cfg.bcch_url, read_bcch_account(vault));
    domain::cnb_fetcher cnb(transport, cfg.cnb_url);
    domain::mas_fetcher mas(transport, cfg.mas_url);
    domain::treasury_fetcher treasury(transport, cfg.treasury_url, cfg.treasury_format);
    domain::fred_cmt_fetcher fred_cmt(
        transport,
        cfg.fred_url,
        domain::resolve_secret("vault:publishers/fred_api_key", process_environment(), vault));
    adapter_timing timing;
    timing.poll_interval = std::chrono::minutes(cfg.poll_minutes);
    official_adapter adapter(nats,
                             cfg.sources,
                             {&frankfurter,
                              &nyfed,
                              &ecb,
                              &boe,
                              &boc,
                              &boc_fx,
                              &boj,
                              &norges_bank,
                              &riksbank,
                              &rba,
                              &bcb,
                              &banxico,
                              &bcch,
                              &cnb,
                              &mas,
                              &treasury,
                              &fred_cmt},
                             static_cast<int>(cfg.backfill_days),
                             timing,
                             session ? &*session : nullptr);

    // Bound before the await, so no lambda of the call lives in this frame; see run().
    auto service_run = ores::service::service::run(
        io_ctx,
        nats,
        service_name,
        [&adapter](auto& /*n*/, auto /*verifier*/) { return adapter.subscribe(); },
        [&](boost::asio::io_context& ioc) {
            auto hb = std::make_shared<ores::service::service::heartbeat_publisher>(
                std::string(service_name), std::string(service_version), nats, std::string());
            boost::asio::co_spawn(ioc, [hb]() { return hb->run(); }, boost::asio::detached);
            adapter.start();
        },
        [&]() {
            transport.stop();
            adapter.stop();
        });
    co_await std::move(service_run);
    co_return;
}

}
