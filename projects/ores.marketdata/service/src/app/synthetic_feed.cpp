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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.marketdata.service/app/synthetic_feed.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/feed.hpp"
#include "ores.marketdata.core/repository/feed_repository.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <stdexcept>
#include <string>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace synthetic_feeds {

[[nodiscard]] auto& synthetic_feed_lg() {
    static auto instance = make_logger("ores.marketdata.service.synthetic_feed");
    return instance;
}

/**
 * @brief The catalogue row for a source name, which a name and a provider state.
 *
 * The name alone is not enough: the catalogue is keyed by the pair, so a source
 * that another provider also publishes under is a different feed.
 */
[[nodiscard]] std::optional<ores::marketdata::domain::feed>
row_for(const std::vector<ores::marketdata::domain::feed>& feeds, const std::string& name) {
    const auto found = std::ranges::find_if(feeds, [&name](const auto& feed) {
        return feed.name == name && feed.publisher_code == std::string(synthetic_feed_provider);
    });
    if (found == feeds.end())
        return std::nullopt;
    return *found;
}

}

boost::uuids::uuid feed_for_synthetic_source(const ores::database::context& ctx,
                                             const std::string& source_name) {
    if (source_name.empty())
        throw std::invalid_argument("A synthetic feed needs the source name it publishes under.");

    ores::marketdata::repository::feed_repository repo;
    const auto known = repo.read_latest(ctx);
    if (const auto found = synthetic_feeds::row_for(known, source_name))
        return found->id;

    ores::marketdata::domain::feed feed;
    feed.id = boost::uuids::random_generator{}();
    feed.name = source_name;
    feed.publisher_code = std::string(synthetic_feed_provider);
    // A feed states the session it publishes in and the service that writes it.
    // The synthetic sources publish continuously, as the derived one does, and the
    // store refuses a feed whose session it does not hold.
    feed.session_code = "synthetic-local";
    // The latent feeds publish as they are computed, so they are a real-time source
    // and not an end-of-day one. The catalogue holds the five classes a feed may be.
    feed.service = "real_time";
    feed.description = "The synthetic feed a party runs, registered by its subscription.";
    // The catalogue is the installation's, and the step that writes this row acts
    // as the service: a system context carries no person, so the service account
    // stands in the audit columns it would otherwise leave empty.
    const auto& actor = ctx.actor().empty() ? ctx.service_account() : ctx.actor();
    feed.modified_by = actor;
    feed.performed_by = actor;
    feed.change_reason_code = "system.initial_load";
    feed.change_commentary = "The synthetic feed a party runs, registered by its subscription.";
    repo.write(ctx, feed);

    ORES_LOG_SEV(synthetic_feeds::synthetic_feed_lg(), info)
        << "Registered the synthetic feed " << source_name << " as " << feed.id;
    return feed.id;
}

}
