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
#ifndef ORES_MARKETDATA_SERVICE_APP_TICK_PLAN_HPP
#define ORES_MARKETDATA_SERVICE_APP_TICK_PLAN_HPP

#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <expected>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief Why the ingest loop drops a tick rather than storing it.
 */
enum class tick_drop {
    /// The catalogue names no feed for the tick's source.
    unknown_source,
    /// The tick's URI names no datum the oresmd URI codec can read and write.
    unnameable_datum,
    /// The tick's value is not a number.
    not_a_number
};

/**
 * @brief What the URI of a tick names: the datum, its canonical spelling and the URI of its
 * series.
 *
 * Reading and writing a URI costs far more than storing the tick it came on, and a feed repeats
 * the same few URIs. The loop therefore reads each distinct URI once and shares this result.
 */
struct named_datum final {
    datum::market_datum datum;
    /// The canonical spelling of the datum, which the tick and the meter carry.
    std::string uri;
    /// The URI of the series the datum belongs to.
    std::string series_uri;
};

/**
 * @brief Reads @p uri into the datum it names.
 *
 * @return tick_drop::unnameable_datum when the codec cannot read the URI or write it back.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::expected<std::shared_ptr<const named_datum>, tick_drop>
name_datum(std::string_view uri);

/**
 * @brief One consumer of a tick: the route that makes a party consume a source.
 */
struct consumer final {
    /// The id of the route.
    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    boost::uuids::uuid party_id;
    std::string provider_code;
    boost::uuids::uuid feed_id;
    std::string source_name;

    bool operator==(const consumer& other) const = default;
};

/**
 * @brief One consumer of a tick: the party that receives it, and the route that makes the party
 * a consumer of the source. The party watches the feed's subject; the target is what the store
 * and the meter count against.
 */
struct tick_target final {
    consumer owner;
    /// The tenant and the party of the consumer as text, written once so the loop writes none
    /// for each tick.
    std::string tenant_text;
    std::string party_text;
    /// The source of the consumer as text, for the same reason.
    std::string source_text;
};

/**
 * @brief A source as the ingest sees it: the feed of the catalogue it is, and the consumers its
 * routes make. A feed that no route names has no consumers, and its ticks are published and not
 * stored.
 */
struct source_feed final {
    std::string provider_code;
    /// The cadence of the feed's service, which says how often the source must produce.
    std::string service;
    boost::uuids::uuid feed_id;
    std::vector<consumer> consumers;
};

/**
 * @brief Where a tick of one datum from one source goes: once on the subject of the source's
 * feed, and to each consumer the routes name.
 */
struct tick_delivery final {
    /// The subject of the feed, which carries the tick once for every party that may watch it.
    std::string feed_subject;
    std::vector<tick_target> targets;
};

/**
 * @brief The delivery of a tick of @p named from @p source: the feed subject, and one target for
 * each consumer.
 *
 * The delivery depends on the source and the datum alone, so the loop builds it once for each
 * source and datum and shares it. It is a delivery plan: the store writes one row for each tick
 * that has a target, whatever the number of targets.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::shared_ptr<const tick_delivery>
make_delivery(const source_feed& source, const named_datum& named);

/**
 * @brief What the ingest loop does with a tick it accepts: the datum it names,
 * its value, and one target per consumer of its source, which is whom to
 * deliver it to. The store writes the tick once, not once for each target.
 */
struct tick_plan final {
    std::shared_ptr<const named_datum> named;
    double value = 0;
    std::shared_ptr<const tick_delivery> delivery;
};

/**
 * @brief Decides what happens to @p tick, given its source.
 *
 * The checks run in the order the loop reports them: a null @p source is a source
 * the catalogue does not name, then the URI must name a datum, then the value must
 * be a number. A tick that passes gets the feed subject and one target per
 * consumer.
 *
 * A caller that has read the URI already passes @p named, and the URI is not read again. A
 * caller that has built the delivery for this source and datum passes @p delivery.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::expected<tick_plan, tick_drop>
plan_tick(const messaging::market_tick& tick,
          const source_feed* source,
          std::shared_ptr<const named_datum> named = nullptr,
          std::shared_ptr<const tick_delivery> delivery = nullptr);

}

#endif
