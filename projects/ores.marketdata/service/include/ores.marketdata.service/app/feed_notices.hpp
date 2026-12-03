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
#ifndef ORES_MARKETDATA_SERVICE_APP_FEED_NOTICES_HPP
#define ORES_MARKETDATA_SERVICE_APP_FEED_NOTICES_HPP

#include "ores.database/domain/context.hpp"
#include "ores.inbox.api/messaging/notification_operations_protocol.hpp"
#include "ores.marketdata.service/app/feed_health.hpp"
#include "ores.marketdata.service/export.hpp"
#include <map>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief One feed as the two reads of it describe: what the registry says the
 * adapter is doing, and what the ingest says has arrived.
 */
struct feed_state final {
    /// The name of the source, which is the id of its adapter.
    std::string source_name;
    std::string provider_code;
    /// The cadence the feed's service states.
    std::string service;
    feed_cause cause{feed_cause::delivering};
    /// How long the source has been quiet, counted from when the platform first expected it to
    /// produce, which the health read always states.
    std::chrono::milliseconds quiet_for{};
    /// The longest silence its service allows.
    std::chrono::milliseconds allowed{};
    /// Demanded ids the adapter did not accept, when the cause is a refused id.
    std::uint32_t refused{};
};

/// The notice a change of cause calls for.
enum class feed_notice_kind {
    /// Nothing changed, or the change is not news.
    none,
    /// A feed that was delivering has stopped.
    stopped,
    /// A feed that had stopped is delivering again.
    resumed
};

/**
 * @brief Which notice a change of cause calls for, from the cause now and the one before it.
 *
 * A fault is news when it starts and a recovery is news when it ends, so a feed
 * that stays quiet sends one notice and not one a check. A feed whose cause changes
 * from one fault to another -- its terms are accepted and the adapter then refuses
 * an id -- is still one fault, and the notice says the new cause rather than a
 * recovery that did not happen.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT feed_notice_kind
notice_for(feed_cause now, std::optional<feed_cause> before);

/**
 * @brief Whether @p cause is a fault worth telling a person about.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT bool is_a_fault(feed_cause cause);

/**
 * @brief Tells the platform's feed administrators when a feed stops delivering,
 * and when it delivers again.
 *
 * The notice names the feed, its provider, the cause and the numbers behind it,
 * and never the values: a feed that stopped does not make the fixings it already
 * sent wrong. It is raised to every holder of a permission in the system tenant,
 * resolved when it is raised, so a change of staff does not change who hears.
 *
 * The class holds the cause it last announced for each feed, so one fault is one
 * notice. It is not thread-safe on its own; its caller holds it to one thread.
 */
class ORES_MARKETDATA_SERVICE_EXPORT feed_notices final {
public:
    /// The notice raised when a feed stops, and its arguments.
    static constexpr std::string_view stopped_kind_code = "marketdata.feed_stopped";
    /// The notice raised when a feed delivers again.
    static constexpr std::string_view resumed_kind_code = "marketdata.feed_resumed";
    /// The permission whose holders administer the feeds.
    static constexpr std::string_view audience_permission = "marketdata::feeds:read";
    /// Where a notice opens: the board that states the same thing.
    static constexpr std::string_view link_route = "operations/market-data-feeds";

    explicit feed_notices(const ores::database::context& ctx);

    /**
     * @brief Raises what changed since the last call, and remembers the rest.
     *
     * A notice that cannot be raised is logged and does not stop the others:
     * telling is never the act, and a feed's state is read from the board either
     * way.
     */
    void announce(const std::vector<feed_state>& feeds);

private:
    void raise(std::string_view kind_code, const feed_state& feed);

    ores::database::context ctx_;
    std::map<std::string, feed_cause> announced_;
};

}

#endif
