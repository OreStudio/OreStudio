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
#ifndef ORES_MARKETDATA_CLIENT_MARKET_DATA_CLIENT_HPP
#define ORES_MARKETDATA_CLIENT_MARKET_DATA_CLIENT_HPP

#include "ores.marketdata.api/domain/feed.hpp"
#include "ores.marketdata.api/domain/feed_scope.hpp"
#include "ores.marketdata.api/domain/market_data_vendor_instrument.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/messaging/fixing_read_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/market_fixing_protocol.hpp"
#include "ores.marketdata.api/messaging/market_observation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/observation_read_operations_protocol.hpp"
#include "ores.marketdata.client/export.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <cstddef>
#include <expected>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::client {

/**
 * @brief Typed, authenticated facade over the marketdata NATS protocol.
 *
 * Centralises request/response (de)serialisation and service authentication
 * so callers never hand-roll request_sync, the wire codec and auth headers. Every
 * call is issued through an authenticated nats_client, so the caller must
 * supply one backed by a valid token provider (e.g. a service-token provider
 * for service-to-service calls, or a user session for the GUI).
 *
 * Each method returns std::expected: the decoded response on success, or a
 * human-readable error string on transport, authorisation, or decode failure.
 *
 * @pre The @p nats client must be connected and must outlive this object.
 */
class ORES_MARKETDATA_CLIENT_EXPORT market_data_client {
public:
    explicit market_data_client(ores::nats::service::nats_client& nats);

    /**
     * @brief List market series, optionally filtered by series type.
     *
     * Sends marketdata.v1.market_series.list for a generous page. The canonical
     * request carries no series-type filter, so @p series_type is accepted for
     * call-site compatibility and ignored.
     *
     * @param series_type ORE key type component (e.g. "FX"); empty = all types.
     */
    [[nodiscard]] std::expected<std::vector<domain::market_series>, std::string>
    list_series(const std::string& series_type = {});

    /**
     * @brief Persist (insert or update) market series.
     *
     * Sends one marketdata.v1.market_series.put per item, stating the
     * precondition that lets the write replace whatever is current.
     *
     * @return The number of series saved on success.
     */
    [[nodiscard]] std::expected<int, std::string>
    save_series(const std::vector<domain::market_series>& series);

    /**
     * @brief Persist market observations.
     *
     * Sends one marketdata.v1.market_observations.put per item, stating the
     * precondition that lets the write replace whatever is current.
     *
     * @return The number of observations saved on success.
     */
    [[nodiscard]] std::expected<int, std::string>
    save_observations(const std::vector<domain::market_observation>& observations);

    /**
     * @brief Find an existing market series by its identity.
     *
     * The canonical key for this resource is the surrogate UUID, and the natural
     * key is the series' oresmd identity, which the list request does not
     * filter on, so the identity is matched client-side against a generous page of
     * marketdata.v1.market_series.list (limit 10000).
     *
     * When @p party_id is non-empty the scan is restricted to that party's
     * series. One identity can hold several series, one for each provider and
     * party (the imported data of one provider and the ticks of another), so every match
     * is returned.
     *
     * @return The matching series, empty if none found, or an error.
     */
    [[nodiscard]] std::expected<std::vector<domain::market_series>, std::string>
    find_series_by_uri(const std::string& oresmd_uri, const std::string& party_id = {});

    /**
     * @brief The latest durable fixing of an item on or before a date.
     *
     * Sends marketdata.v1.ops.get_fixing. A refusal of the service, such as an
     * item no series carries, is an error; an item with no fixing on or before the
     * date is a reply with no fixing date.
     */
    [[nodiscard]] std::expected<messaging::get_fixing_response, std::string>
    get_fixing(const messaging::get_fixing_request& request);

    /**
     * @brief Every durable fixing of an item in a window of days.
     *
     * Sends marketdata.v1.ops.get_fixing_window. A refusal of the service is an
     * error.
     */
    [[nodiscard]] std::expected<messaging::get_fixing_window_response, std::string>
    get_fixing_window(const messaging::get_fixing_window_request& request);

    /**
     * @brief A pair's daily levels over a window of days, composed from a party's fixings.
     *
     * Sends marketdata.v1.ops.get_pair_levels. A refusal of the service, such as a pair no
     * source of the party can express, is in the response's result rather than an error, so
     * the caller can tell a pair that cannot be served from one whose fixings have not
     * arrived. Only a request that gets no answer is an error.
     */
    [[nodiscard]] std::expected<messaging::get_pair_levels_response, std::string>
    get_pair_levels(const messaging::get_pair_levels_request& request);

    /**
     * @brief The observations of a series over a window of days, every point each day.
     *
     * Sends marketdata.v1.ops.get_observation_window. A refusal of the service is an
     * error.
     */
    [[nodiscard]] std::expected<messaging::get_observation_window_response, std::string>
    get_observation_window(const messaging::get_observation_window_request& request);

    /**
     * @brief List observations for a series (limit 10000, first page).
     *
     * Sends marketdata.v1.market_observations.list_by_series_id, which returns
     * observations newest first.
     *
     * Prefer list_observations_page() for callers that don't genuinely
     * need the whole series in one go -- a series with a long tick
     * history can produce a response larger than NATS's max payload,
     * which fails silently (the handler completes but the reply never
     * arrives, so the caller just sees a timeout).
     */
    [[nodiscard]] std::expected<std::vector<domain::market_observation>, std::string>
    list_observations(const std::string& series_id);

    /**
     * @brief List one bounded page of observations for a series, newest
     * first (matches the repository's own observation_datetime desc
     * ordering) -- for callers scanning for a specific observation (e.g.
     * an observation date) who only need a handful of rows, not the whole
     * history.
     *
     * Sends marketdata.v1.market_observations.list_by_series_id.
     */
    [[nodiscard]] std::expected<std::vector<domain::market_observation>, std::string>
    list_observations_page(const std::string& series_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief The sources of the catalogue, every kind and every provider.
     *
     * Sends marketdata.v1.feeds.list. The catalogue belongs to marketdata, so an
     * adapter that needs to know its sources asks here and reads no table of marketdata.
     */
    [[nodiscard]] std::expected<std::vector<domain::feed>, std::string> list_feeds();

    /**
     * @brief The vendor instruments of one provider.
     *
     * Sends marketdata.v1.market_data_vendor_instruments.list filtered to the provider,
     * so an adapter whose universe is what the catalogue holds for it reads it here.
     */
    [[nodiscard]] std::expected<std::vector<domain::market_data_vendor_instrument>, std::string>
    list_vendor_instruments(const std::string& provider_code);

    /**
     * @brief The items one feed serves.
     *
     * Sends marketdata.v1.feed_scopes.list filtered to the feed. A feed's scopes are the items
     * it carries, so an adapter reads which notation a feed is written in from them rather than
     * from its name.
     */
    [[nodiscard]] std::expected<std::vector<domain::feed_scope>, std::string>
    list_feed_scopes(const boost::uuids::uuid& feed_id);

    /// The series of one provider. Sends marketdata.v1.market_series.list.
    [[nodiscard]] std::expected<std::vector<domain::market_series>, std::string>
    list_series_of_provider(const std::string& provider_code);

    /// Writes a series and returns it as stored. Sends marketdata.v1.market_series.put.
    [[nodiscard]] std::expected<domain::market_series, std::string>
    put_series(const messaging::market_series_write& write,
               const ores::utility::domain::change_intent& intent);

    /**
     * @brief Writes observations; one at a key already held is stored as its new version.
     *
     * Sends marketdata.v1.market_observations.put_many.
     */
    [[nodiscard]] std::expected<std::size_t, std::string>
    put_observations(const std::vector<messaging::market_observation_write>& writes,
                     const ores::utility::domain::change_intent& intent);

    /**
     * @brief Writes fixings; one at a date the series already holds is stored as its new
     * version.
     *
     * Sends marketdata.v1.market_fixings.put_many. A fixing is a durable fact of a date, so a
     * caller that must not replace a value reads the days the series holds first.
     *
     * @return The number of fixings written on success.
     */
    [[nodiscard]] std::expected<std::size_t, std::string>
    put_fixings(const std::vector<messaging::market_fixing_write>& writes,
                const ores::utility::domain::change_intent& intent);

private:
    ores::nats::service::nats_client& nats_;
};

}

#endif
