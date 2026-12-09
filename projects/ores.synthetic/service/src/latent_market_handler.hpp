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
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_MARKET_HANDLER_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_MARKET_HANDLER_HPP

#include "feed_kind_registry.hpp"
#include "generator_fleet.hpp"
#include "latent_monitor.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include "source_control.hpp"
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/**
 * @brief The latent objects as the wire states them, from what the monitor holds.
 *
 * An object the service runs now is running. A derived source is no feed of
 * the fleet, so it is running while its samples arrive within its own limit.
 * The health of an object is the worst grade among its checks.
 *
 * A node of the graph that holds no sample is an object too, so a person sees that it is
 * missing and why. It has no health, no values and no checks: its reason says what its node
 * says, or that the generator runs it and waits for its first sample. A node that is not
 * expected to run, and that no stop or starved input holds, is a feed nobody asked for, and
 * is left out.
 *
 * @param running The source names of the feeds the service runs now.
 * @param kind The kind wanted, or empty for every kind.
 * @param nodes The nodes of the feed graph that state latent samples when they run.
 */
[[nodiscard]] inline std::vector<ores::synthetic::messaging::latent_object>
latent_objects_of(std::span<const latent_reading> readings,
                  const std::set<std::string>& running,
                  const std::string& kind,
                  std::chrono::system_clock::time_point now,
                  std::span<const latent_node> nodes = {}) {
    std::vector<ores::synthetic::messaging::latent_object> objects;
    std::set<std::string> sampled;
    for (const auto& reading : readings)
        sampled.insert(reading.sample.object);
    for (const auto& node : nodes) {
        if (sampled.contains(node.name) || (!kind.empty() && node.kind != kind))
            continue;
        const bool held = node.state != "running";
        const bool runs = !held && running.contains(node.name);
        if (!held && !runs && !node.expected)
            continue;
        ores::synthetic::messaging::latent_object object;
        object.name = node.name;
        object.kind = node.kind;
        object.state = held ? node.state : runs ? "running" : "stopped";
        object.health = "none";
        object.reason = held ? node.reason :
                        runs ? "The generator runs it, and it has stated no sample yet." :
                               "The generator does not run it: no source demands its values.";
        objects.push_back(std::move(object));
    }
    for (const auto& reading : readings) {
        const auto& sample = reading.sample;
        if (!kind.empty() && sample.kind != kind)
            continue;
        const bool derived = sample.kind == feed::latent_derived_fx_kind ||
                             sample.kind == feed::latent_derived_ir_kind;
        const std::chrono::duration<double> age = now - sample.at;
        const bool runs =
            derived ? age.count() <= sample.stale_after_seconds : running.contains(sample.object);
        ores::synthetic::messaging::latent_object object;
        object.name = sample.object;
        object.kind = sample.kind;
        object.state = runs ? "running" : "stopped";
        object.health = std::string(feed::to_string(feed::worst_of(reading.checks)));
        object.observed_at = sample.at;
        object.watched_since = reading.since;
        for (const auto& value : sample.values)
            object.values.push_back({.label = value.label, .value = value.value});
        for (const auto& view : sample.views)
            object.views.push_back({.name = view.name,
                                    .expected = static_cast<std::uint32_t>(view.expected),
                                    .delivered = static_cast<std::uint32_t>(view.delivered),
                                    .stale = static_cast<std::uint32_t>(view.stale),
                                    .distance = view.distance,
                                    .allowed = view.allowed});
        for (const auto& check : reading.checks)
            object.checks.push_back({.code = check.code,
                                     .grade = std::string(feed::to_string(check.grade)),
                                     .reason = check.reason,
                                     .where = check.where});
        for (const auto& change : reading.changes)
            object.changes.push_back({.at = change.at,
                                      .code = change.check.code,
                                      .grade = std::string(feed::to_string(change.check.grade)),
                                      .reason = change.check.reason,
                                      .from = std::string(feed::to_string(change.from))});
        objects.push_back(std::move(object));
    }
    std::ranges::sort(objects, {}, &ores::synthetic::messaging::latent_object::name);
    return objects;
}

/**
 * @brief Answers how every latent object of the generator is doing.
 *
 * The answer depends on no party and on no use of an object. The latent market
 * is the installation's, so only the system tenant reads it, and a caller
 * needs to read the feeds of at least one kind. Nothing is stored.
 */
class latent_market_handler {
public:
    latent_market_handler(ores::nats::service::client& nats,
                          generator_fleet& generators,
                          const ores::database::context& ctx,
                          std::optional<ores::security::jwt::jwt_authenticator> verifier,
                          const feed_kind_registry& registry,
                          const source_control& sources)
        : nats_(nats)
        , generators_(generators)
        , ctx_(ctx)
        , verifier_(verifier)
        , registry_(registry)
        , sources_(sources) {}

    void get(ores::nats::message msg) {
        using namespace ores::synthetic::messaging;
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;

        auto ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx) {
            error_reply(nats_, msg, ctx.error());
            return;
        }
        const auto& kinds = registry_.all();
        const bool may = std::ranges::any_of(
            kinds, [&](const auto* k) { return has_permission(*ctx, k->config_permission); });
        if (!may || !feed_kind_registry::is_system_caller(*ctx)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        const auto req = decode<get_latent_market_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        const auto now = std::chrono::system_clock::now();
        const auto names = generators_.running_source_names();
        const std::set<std::string> running(names.begin(), names.end());
        get_latent_market_response resp;
        resp.as_of = now;
        const auto nodes = sources_.latent_nodes();
        resp.objects = latent_objects_of(
            generators_.latent()->readings(now, running), running, req->kind, now, nodes);
        resp.success = true;
        reply(nats_, msg, resp);
    }

private:
    ores::nats::service::client& nats_;
    generator_fleet& generators_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    const feed_kind_registry& registry_;
    const source_control& sources_;
};

}

#endif
