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
#ifndef ORES_TRADING_CORE_SERVICE_BUS_INDEX_CONVENTIONS_HPP
#define ORES_TRADING_CORE_SERVICE_BUS_INDEX_CONVENTIONS_HPP

#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/domain/ibor_index_convention.hpp"
#include "ores.refdata.api/domain/overnight_index_convention.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/index_convention_port.hpp"
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/// The conventions one request to refdata asks for.
inline constexpr std::uint32_t index_convention_page = 1000;

/**
 * @brief The conventions of indexes, asked of the refdata service as the
 * caller.
 *
 * The term and the overnight conventions are listed whole, in pages of
 * @c index_convention_page, with the caller's own token in
 * `X-Delegated-Authorization`, and matched by @c index_conventions_of. They
 * are reference data of a few hundred rows, so a list costs less than a
 * request per index. A list that fails gives each address a reason and no
 * convention.
 */
class ORES_TRADING_CORE_EXPORT bus_index_conventions final : public index_convention_port {
public:
    explicit bus_index_conventions(ores::nats::service::client& nats)
        : nats_(nats) {}

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> index_addresses,
                                         std::string_view actor_token) const override;

private:
    ores::nats::service::client& nats_;
};

/**
 * @brief The convention each address names, among @p term and @p overnight.
 *
 * A convention answers the address it states. A convention of an index
 * family states an address with no tenor, and answers every tenor of the
 * family: an address is looked up as it stands, and then with its @c tenor
 * parameter removed. A convention of the party is read before one of the
 * platform under the same address.
 *
 * The table that holds the convention says how the index fixes: a term
 * convention once per period, an overnight convention daily. The address
 * does not say it, because both tables write @c index=ibor.
 *
 * An address that neither table answers has a reason and no convention.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT std::vector<index_convention_port::answer>
index_conventions_of(std::span<const std::string> index_addresses,
                     std::span<const ores::refdata::domain::ibor_index_convention> term,
                     std::span<const ores::refdata::domain::overnight_index_convention> overnight);

} // namespace ores::trading::service

#endif
