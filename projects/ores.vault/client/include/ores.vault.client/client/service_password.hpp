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
#ifndef ORES_VAULT_CLIENT_CLIENT_SERVICE_PASSWORD_HPP
#define ORES_VAULT_CLIENT_CLIENT_SERVICE_PASSWORD_HPP

#include "ores.vault.client/export.hpp"
#include <optional>
#include <string>
#include <string_view>

namespace ores::nats::config {
struct nats_options;
}

namespace ores::vault::client {

/// The variable a unit's deployment sets to the consumer the unit runs as.
inline constexpr std::string_view consumer_variable = "ORES_VAULT_CONSUMER";

/// The variable it sets to the name of the secret holding the unit's password.
inline constexpr std::string_view secret_variable = "ORES_VAULT_PASSWORD_SECRET";

/**
 * @brief The two names a deployment states for a unit that resolves its own
 * password.
 *
 * Both are stated rather than derived from the database user: a unit's database
 * user is a role, and the consumer it runs as is an account, and one is not
 * spelled out of the other.
 */
struct placed_credential final {
    std::string consumer;
    std::string secret;
};

/**
 * @brief The names the platform states for this process.
 *
 * @return The pair, or nothing when the platform states no password secret,
 * which is the case for a process that takes its password from the
 * configuration. Such a process may still state a consumer, as its identity for
 * the other secrets it reads.
 *
 * @throws std::runtime_error When the platform states a password secret and no
 * consumer: the request names what to read and not whom to read it as.
 */
[[nodiscard]] ORES_VAULT_CLIENT_EXPORT std::optional<placed_credential>
placed_credential_from_environment();

/**
 * @brief The consumer this unit runs as, when its deployment states one.
 *
 * Stated without the password's name, because a unit that holds no database
 * still holds a key pair: a publisher's API key is sealed to the account such a
 * unit acts for, and asking for it is the same exchange its password would be.
 *
 * @return The consumer, or nothing when the platform states none, which is the
 * case for a process that asks the vault for nothing.
 */
[[nodiscard]] ORES_VAULT_CLIENT_EXPORT std::optional<std::string> consumer_from_environment();

/**
 * @brief Resolves the password the deployment provisioned for this unit.
 *
 * The first secret a workload resolves is its own database password, and it
 * resolves it before any pool exists, so this is the exchange used exactly
 * where secret zero bites: the platform placed a key pair, the vault holds the
 * public half, and a challenge sealed to it proves which consumer is calling.
 *
 * @param nats The transport the request is made over.
 * @param placed The consumer and the secret its deployment named.
 * @return The plaintext password, or nothing when the platform placed no key
 * for this unit, which is what a checkout with no deployment looks like.
 *
 * @throws std::runtime_error When a key is placed and the vault refuses, so a
 * deployment whose vault is unreachable is seen rather than mistaken for one
 * that never provisioned anything.
 */
[[nodiscard]] ORES_VAULT_CLIENT_EXPORT std::optional<std::string>
resolve_placed_password(const ores::nats::config::nats_options& nats,
                        const placed_credential& placed);

/**
 * @brief Resolves any secret the deployment placed for this unit, by name.
 *
 * The exchange of @ref resolve_placed_password, for the secrets a unit needs
 * beyond the password that opens its own pool: a public publisher's API key is
 * one, sealed to the account the unit acts for. The vault answers only what that
 * account owns, so the name buys no secret the unit was not given.
 *
 * @param nats The transport the request is made over.
 * @param consumer The consumer the deployment placed a key pair for.
 * @param secret The secret's name in the vault, such as
 * =publishers/banxico_api_key=.
 * @return The plaintext, or nothing when the platform placed no key for this
 * unit.
 *
 * @throws std::runtime_error When a key is placed and the vault refuses.
 */
[[nodiscard]] ORES_VAULT_CLIENT_EXPORT std::optional<std::string>
resolve_placed_secret(const ores::nats::config::nats_options& nats,
                      std::string_view consumer,
                      std::string_view secret);

}

#endif
