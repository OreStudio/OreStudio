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
#include "ores.trading.core/service/bus_index_conventions.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.refdata.api/messaging/ibor_index_convention_fixing_calendar_protocol.hpp"
#include "ores.refdata.api/messaging/ibor_index_convention_protocol.hpp"
#include "ores.refdata.api/messaging/overnight_index_convention_protocol.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <algorithm>
#include <cstddef>
#include <exception>
#include <optional>
#include <stdexcept>
#include <unordered_map>

namespace ores::trading::service {

namespace {

using ores::analytics::quant::domain::fixing_observation;

auto& bus_index_conventions_lg() {
    static auto instance = ores::logging::make_logger("ores.trading.service.bus_index_conventions");
    return instance;
}

constexpr std::string_view tenor_parameter = "tenor=";

/// The address with its tenor parameter removed, or unset when it has none.
std::optional<std::string> without_tenor(const std::string& address) {
    const auto query = address.find('?');
    if (query == std::string::npos)
        return std::nullopt;
    auto begin = query + 1;
    while (begin < address.size()) {
        auto end = address.find('&', begin);
        if (end == std::string::npos)
            end = address.size();
        if (std::string_view{address}.substr(begin, end - begin).starts_with(tenor_parameter)) {
            // The separator before the parameter goes with it, or the one
            // after it when the parameter is the first.
            if (end < address.size() && address[begin - 1] == '?')
                return address.substr(0, begin) + address.substr(end + 1);
            return address.substr(0, begin - 1) + address.substr(end);
        }
        begin = end + 1;
    }
    return std::nullopt;
}

using conventions_by_address = std::unordered_map<std::string, index_fixing_convention>;

/// Adds the conventions of @p rows under the addresses they state, those of
/// the platform first so that one of the party replaces it.
template <typename Row, typename CalendarOf>
void add(conventions_by_address& known,
         std::span<const Row> rows,
         fixing_observation observation,
         CalendarOf calendar_of) {
    for (const auto platform : {true, false}) {
        for (const auto& row : rows) {
            if (!row.oresmd_uri || row.oresmd_uri->empty() ||
                (row.tenant_id == ores::utility::uuid::tenant_id::system()) != platform)
                continue;
            known.insert_or_assign(*row.oresmd_uri,
                                   index_fixing_convention{.observation = observation,
                                                           .fixing_calendar = calendar_of(row),
                                                           .fixing_days = row.settlement_days});
        }
    }
}

/// Every row a list request answers, read page by page.
template <typename Request, typename Row>
std::vector<Row> list_all(ores::nats::service::client& nats,
                          const std::unordered_map<std::string, std::string>& headers,
                          std::vector<Row> Request::response_type::* rows) {
    const auto& codec = ores::nats::default_wire_codec();
    return all_pages<Row>(index_convention_page, [&](std::uint32_t offset, std::uint32_t limit) {
        Request request;
        request.offset = offset;
        request.limit = limit;
        const auto body = codec.encode(request);
        const auto reply = nats.request_sync(std::string(Request::nats_subject),
                                             std::span<const std::byte>(body.data(), body.size()),
                                             headers);
        if (reply.headers.find(std::string(ores::nats::headers::x_error)) != reply.headers.end())
            throw std::runtime_error("the list was refused");
        auto decoded = codec.decode<typename Request::response_type>(reply.data);
        if (!decoded || decoded->result.outcome != ores::utility::domain::outcome::ok)
            throw std::runtime_error(decoded ? decoded->result.message :
                                               std::string{"the answer cannot be read"});
        return std::pair{std::move((*decoded).*rows), decoded->total};
    });
}

} // namespace

std::vector<index_convention_port::answer> index_conventions_of(
    std::span<const std::string> index_addresses,
    std::span<const ores::refdata::domain::ibor_index_convention> term,
    std::span<const ores::refdata::domain::ibor_index_convention_fixing_calendar> term_calendars,
    std::span<const ores::refdata::domain::overnight_index_convention> overnight) {
    conventions_by_address known;
    add(known, overnight, fixing_observation::daily, [](const auto& row) {
        return row.fixing_calendar;
    });
    // A term convention's fixing calendar is its member rows of the same
    // tenant, joined by commas in code order.
    add(known, term, fixing_observation::per_period, [&](const auto& row) {
        std::vector<std::string> codes;
        for (const auto& m : term_calendars)
            if (m.convention_id == row.id && m.tenant_id == row.tenant_id)
                codes.push_back(m.calendar_code);
        std::ranges::sort(codes);
        std::string joined;
        for (const auto& code : codes)
            joined += (joined.empty() ? "" : ",") + code;
        return joined;
    });

    std::vector<index_convention_port::answer> answers;
    answers.reserve(index_addresses.size());
    for (const auto& address : index_addresses) {
        auto found = known.find(address);
        if (found == known.end()) {
            if (const auto family = without_tenor(address))
                found = known.find(*family);
        }
        if (found == known.end())
            answers.emplace_back(
                std::unexpected{"no index convention states the address '" + address + "'"});
        else
            answers.emplace_back(found->second);
    }
    return answers;
}

std::vector<index_convention_port::answer>
bus_index_conventions::of(std::span<const std::string> index_addresses,
                          std::string_view actor_token) const {
    namespace logging = ores::logging;
    namespace messaging = ores::refdata::messaging;

    std::unordered_map<std::string, std::string> headers;
    if (!actor_token.empty()) {
        headers.emplace(std::string(ores::nats::headers::delegated_authorization),
                        "Bearer " + std::string(actor_token));
    }

    try {
        const auto term = list_all<messaging::list_ibor_index_conventions_request>(
            nats_,
            headers,
            &messaging::list_ibor_index_conventions_response::ibor_index_conventions);
        const auto overnight = list_all<messaging::list_overnight_index_conventions_request>(
            nats_,
            headers,
            &messaging::list_overnight_index_conventions_response::overnight_index_conventions);
        const auto term_calendars =
            list_all<messaging::list_ibor_index_convention_fixing_calendars_request>(
                nats_,
                headers,
                &messaging::list_ibor_index_convention_fixing_calendars_response::
                    ibor_index_convention_fixing_calendars);
        return index_conventions_of(index_addresses, term, term_calendars, overnight);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(bus_index_conventions_lg(), logging::warn)
            << "Reading the index conventions failed: " << e.what();
        return std::vector<answer>(
            index_addresses.size(),
            std::unexpected{std::string{"the index conventions could not be read"}});
    }
}

} // namespace ores::trading::service
