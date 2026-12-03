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
#include "ores.marketdata.service/app/feed_notices.hpp"
#include "ores.inbox.core/service/notification_center.hpp"
#include "ores.logging/logger.hpp"
#include <format>
#include <string>
#include <utility>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

auto& feed_notices_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.service.feed_notices");
    return instance;
}

/// The silence as a person reads it, such as "6 days".
std::string spell(std::chrono::milliseconds span) {
    using namespace std::chrono;
    const auto days = duration_cast<std::chrono::days>(span).count();
    if (days > 0)
        return std::format("{} day(s)", days);
    const auto hours = duration_cast<std::chrono::hours>(span).count();
    if (hours > 0)
        return std::format("{} hour(s)", hours);
    return std::format("{} minute(s)", duration_cast<minutes>(span).count());
}

}

bool is_a_fault(feed_cause cause) {
    return cause != feed_cause::delivering;
}

feed_notice_kind notice_for(feed_cause now, std::optional<feed_cause> before) {
    if (!before)
        return is_a_fault(now) ? feed_notice_kind::stopped : feed_notice_kind::none;
    if (is_a_fault(*before) && !is_a_fault(now))
        return feed_notice_kind::resumed;
    if (!is_a_fault(*before) && is_a_fault(now))
        return feed_notice_kind::stopped;
    // One fault giving way to another is still the same fault; the notice for a
    // changed cause is not a recovery, and the board states the cause as it stands.
    return feed_notice_kind::none;
}

std::string_view the_ask(feed_cause cause) {
    switch (cause) {
        case feed_cause::terms_not_accepted:
            return "ask the platform to accept the publisher's terms";
        case feed_cause::ids_refused:
            return "ask the platform to reconcile the catalogue's ids with the provider's adapter";
        case feed_cause::quiet_source:
            return "ask the platform why the publisher has stopped publishing";
        case feed_cause::delivering:
            return {};
    }
    return {};
}

std::vector<tenant_feed_state>
tenant_states_of(const std::vector<feed_state>& feeds,
                 const std::map<std::string, std::map<std::string, std::uint32_t>>& consumers) {
    std::vector<tenant_feed_state> out;
    for (const auto& feed : feeds) {
        // A tenant hears about a fault and not about a recovery of a fault it never had, so
        // only the feeds that are not delivering produce a state here; the recovery is
        // stated by the same tenant leaving the set, which announce_tenants sees.
        if (!is_a_fault(feed.cause))
            continue;
        for (const auto& [tenant, sources] : consumers) {
            const auto found = sources.find(feed.source_name);
            if (found == sources.end() || found->second == 0)
                continue;
            out.push_back(
                tenant_feed_state{.tenant_id = tenant, .feed = feed, .parties = found->second});
        }
    }
    return out;
}

feed_notices::feed_notices(const ores::database::context& ctx)
    : ctx_(ctx) {}

void feed_notices::announce(const std::vector<feed_state>& feeds) {
    for (const auto& feed : feeds) {
        const auto before = announced_.find(feed.source_name);
        const auto kind = notice_for(
            feed.cause,
            before == announced_.end() ? std::nullopt : std::optional<feed_cause>(before->second));
        switch (kind) {
            case feed_notice_kind::stopped:
                raise(stopped_kind_code, feed);
                announced_.insert_or_assign(feed.source_name, feed.cause);
                break;
            case feed_notice_kind::resumed:
                raise(resumed_kind_code, feed);
                announced_.insert_or_assign(feed.source_name, feed.cause);
                break;
            case feed_notice_kind::none:
                announced_.insert_or_assign(feed.source_name, feed.cause);
                break;
        }
    }
}

void feed_notices::announce_tenants(const std::vector<tenant_feed_state>& feeds) {
    std::set<std::string> current;
    for (const auto& state : feeds) {
        const auto key = state.tenant_id + "/" + state.feed.source_name;
        current.insert(key);
        if (tenant_announced_.find(key) == tenant_announced_.end())
            raise_tenant(tenant_stopped_kind_code, state);
        tenant_announced_.insert_or_assign(key, state);
    }

    // A tenant that heard a fault and no longer has one hears that the feed delivers again.
    for (auto it = tenant_announced_.begin(); it != tenant_announced_.end();) {
        if (current.contains(it->first)) {
            ++it;
            continue;
        }
        raise_tenant(tenant_resumed_kind_code, it->second);
        it = tenant_announced_.erase(it);
    }
}

void feed_notices::raise_tenant(std::string_view kind_code, const tenant_feed_state& state) {
    try {
        const auto tenant = ores::utility::uuid::tenant_id::from_string(state.tenant_id);
        if (!tenant)
            throw std::runtime_error("'" + state.tenant_id + "' is not a tenant id");
        // The notice belongs to the tenant that reads the feed, so it is raised in that
        // tenant's context: the holders are resolved within the tenant and nobody else's
        // people are told. The raiser is the platform's own account, which is found where it
        // lives, in the system tenant.
        ores::inbox::service::notification_center service_center(ctx_);
        const auto raiser = service_center.actor_account_id();
        if (!raiser)
            throw std::runtime_error("the service's own account was not found");
        ores::inbox::service::notification_center center(ctx_.with_tenant(*tenant, ctx_.actor()));
        const auto readers = center.holders_of(std::string(audience_permission));
        if (readers.empty()) {
            ORES_LOG_SEV(feed_notices_lg(), warn)
                << "No holder of '" << audience_permission << "' in tenant '" << state.tenant_id
                << "' to tell that '" << state.feed.source_name << "' has stopped";
            return;
        }

        const bool stopped = kind_code == tenant_stopped_kind_code;
        std::vector<ores::inbox::messaging::notification_argument_value> arguments{
            {.name = "source", .value = state.feed.source_name},
            {.name = "provider", .value = state.feed.provider_code},
            {.name = "parties", .value = std::to_string(state.parties)},
            {.name = "since", .value = spell(state.feed.quiet_for)},
            {.name = "ask",
             .value = stopped ? std::string(the_ask(state.feed.cause)) : std::string{}},
        };
        ores::inbox::messaging::raise_notification_request request{
            .kind_code = std::string(kind_code),
            .link_route = std::string(link_route),
            .link_id = {},
            .arguments = std::move(arguments),
            .account_ids = {},
            .audience_permission_code = {},
        };
        const auto result = center.raise(request, readers, *raiser);
        ORES_LOG_SEV(feed_notices_lg(), info)
            << "Raised " << kind_code << " notice " << result.notification_id << " for tenant '"
            << state.tenant_id << "' and feed '" << state.feed.source_name << "' to "
            << result.recipient_count << " reader(s)";
    } catch (const std::exception& e) {
        ORES_LOG_SEV(feed_notices_lg(), warn)
            << "A " << kind_code << " notice for tenant '" << state.tenant_id << "' and feed '"
            << state.feed.source_name << "' was not raised: " << e.what();
    }
}

void feed_notices::raise(std::string_view kind_code, const feed_state& feed) {
    try {
        ores::inbox::service::notification_center center(ctx_);
        const auto raiser = center.actor_account_id();
        if (!raiser)
            throw std::runtime_error("the service's own account was not found");
        const auto readers = center.holders_of(std::string(audience_permission));
        if (readers.empty()) {
            // Nobody administers the feeds of this deployment: the board and the
            // log still state the fault, and there is no one to tell.
            ORES_LOG_SEV(feed_notices_lg(), warn)
                << "No holder of '" << audience_permission << "' to tell that '" << feed.source_name
                << "' is " << to_string(feed.cause);
            return;
        }

        // The notice says one sentence when a feed stops, so the numbers a cause is
        // read from are stated as the sentence for that cause and not as a row of
        // columns a reader has to assemble.
        const auto detail = [&feed]() -> std::string {
            switch (feed.cause) {
                case feed_cause::terms_not_accepted:
                    return "its provider's terms are not accepted, so the platform may not "
                           "fetch its data";
                case feed_cause::ids_refused:
                    return std::format("its adapter refused {} id(s) the catalogue demanded",
                                       feed.refused);
                case feed_cause::quiet_source:
                    return std::format("nothing has arrived for {}, and its service allows {}",
                                       spell(feed.quiet_for),
                                       spell(feed.allowed));
                case feed_cause::delivering:
                    return "it is delivering";
            }
            return {};
        }();
        std::vector<ores::inbox::messaging::notification_argument_value> arguments{
            {.name = "source", .value = feed.source_name},
            {.name = "provider", .value = feed.provider_code},
            {.name = "cause", .value = std::string(to_string(feed.cause))},
            {.name = "detail", .value = detail},
        };
        ores::inbox::messaging::raise_notification_request request{
            .kind_code = std::string(kind_code),
            .link_route = std::string(link_route),
            .link_id = {},
            .arguments = std::move(arguments),
            .account_ids = {},
            .audience_permission_code = {},
        };
        const auto result = center.raise(request, readers, *raiser);
        ORES_LOG_SEV(feed_notices_lg(), info)
            << "Raised " << kind_code << " notice " << result.notification_id << " for '"
            << feed.source_name << "' to " << result.recipient_count << " reader(s)";
    } catch (const std::exception& e) {
        // Telling is never the act: the feed's state is read from the board either way.
        ORES_LOG_SEV(feed_notices_lg(), warn)
            << "A " << kind_code << " notice for '" << feed.source_name
            << "' was not raised: " << e.what();
    }
}

}
