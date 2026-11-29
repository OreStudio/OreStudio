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
#ifndef ORES_MARKETDATA_OFFICIAL_DOMAIN_SECRET_HPP
#define ORES_MARKETDATA_OFFICIAL_DOMAIN_SECRET_HPP

#include "ores.marketdata.official/export.hpp"
#include <expected>
#include <functional>
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::official::domain {

/**
 * @brief Reads one variable of the process environment, or gives nothing when it is not set.
 *
 * "Not set" is @c std::nullopt. A lookup that answers a null @c const @c char* instead is
 * building a @c std::string from a null pointer, which throws rather than reading as unset, so
 * a stand-in for a missing variable returns the optional and never a pointer.
 */
using environment_lookup = std::function<std::optional<std::string>(const char*)>;

/**
 * @brief Reads the value of the secret a =vault:= ref names, or says why it cannot.
 *
 * The callback is how this component asks the vault without linking it: the
 * application holds the consumer's key pair and hands over one function.
 */
using vault_lookup = std::function<std::expected<std::string, std::string>(std::string_view name)>;

/**
 * @brief The secret that @p ref names, such as the API key of a publisher.
 *
 * A ref has one of two forms. =env:NAME= names a variable of the process
 * environment, such as =env:ORES_MARKETDATA_BANXICO_API_KEY=, which is the form a
 * checkout without a vault uses. =vault:NAME= names a secret in the vault, such as
 * =vault:publishers/banxico_api_key=, which is the form a deployment uses: the key
 * lives sealed on the server and leaves it only to the consumer that asks.
 *
 * A provider's =credential_ref= holds the same ref, never the secret.
 *
 * An unknown form of ref, or a value that is not set or is empty, is an error. The
 * error names the ref and never holds a value.
 */
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT std::expected<std::string, std::string>
resolve_secret(std::string_view ref,
               const environment_lookup& lookup,
               const vault_lookup& vault = {});

/// The secret that @p ref names, read from the environment of this process.
///
/// A =vault:= ref cannot be resolved this way, because a process that holds no
/// consumer key has no way to ask: it answers that the ref needs the vault rather
/// than reading an environment variable of the same name.
[[nodiscard]] ORES_MARKETDATA_OFFICIAL_EXPORT std::expected<std::string, std::string>
resolve_secret(std::string_view ref);

}

#endif
