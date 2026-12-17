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
#include "latent_record.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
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
#include <exception>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

namespace {
inline auto& latent_market_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.synthetic.service.latent_market_handler");
    return instance;
}
}

/**
 * @brief The latent objects as the wire states them, from their record and the watch.
 *
 * The record states the health, the checks, the changes of the hour, the values and the
 * views of an object, so a restart of the service loses none of them. The watch states only
 * what is live: whether an object runs, and since when the watch has graded it.
 *
 * An object the service runs now is running. A derived source is no feed of the fleet, so it
 * is running while its samples arrive within its own limit; one the watch does not hold yet is
 * running while the record grades it. The health of an object is the worst grade among its
 * checks. An object whose inputs are red produced nothing, so it states no values and no views.
 *
 * An object the watch holds and the record lacks is a gap of the record, and says so: the watch
 * grades every object it holds, so it is not a silent feed. A node of the graph that holds no
 * sample is an object too, so a person sees that it is missing and why. It has no health, no
 * values and no checks: its reason says what its node says, or that the generator runs it and
 * waits for its first sample. A node that is not expected to run, and that no stop or starved
 * input holds, is a feed nobody asked for, and is left out.
 *
 * @param running The source names of the feeds the service runs now.
 * @param kind The kind wanted, or empty for every kind.
 * @param nodes The nodes of the feed graph that state latent samples when they run.
 */
[[nodiscard]] inline std::vector<ores::synthetic::messaging::latent_object>
latent_objects_of(std::span<const latent_record> records,
                  std::span<const latent_reading> readings,
                  const std::set<std::string>& running,
                  const std::string& kind,
                  std::chrono::system_clock::time_point now,
                  std::span<const latent_node> nodes = {}) {
    using ores::synthetic::messaging::latent_object;
    const auto is_derived = [](const std::string& k) {
        return k == feed::latent_derived_fx_kind || k == feed::latent_derived_ir_kind;
    };
    std::map<std::string, const latent_reading*> held;
    for (const auto& reading : readings)
        held.emplace(reading.sample.object, &reading);
    std::set<std::string> recorded;
    for (const auto& record : records)
        recorded.insert(record.name);

    std::vector<latent_object> objects;
    for (const auto& node : nodes) {
        if (recorded.contains(node.name) || held.contains(node.name) ||
            (!kind.empty() && node.kind != kind))
            continue;
        const bool stopped = node.state != "running";
        const bool runs = !stopped && running.contains(node.name);
        if (!stopped && !runs && !node.expected)
            continue;
        latent_object object;
        object.name = node.name;
        object.kind = node.kind;
        object.state = stopped ? node.state : runs ? "running" : "stopped";
        object.health = "none";
        object.reason = stopped ? node.reason :
                        runs    ? "The generator runs it, and it has stated no sample yet." :
                                  "The generator does not run it: no source demands its values.";
        objects.push_back(std::move(object));
    }

    const auto runs_now =
        [&](const std::string& name, const std::string& k, const latent_reading* r) {
            if (!is_derived(k))
                return running.contains(name);
            if (!r)
                return true;
            const std::chrono::duration<double> age = now - r->sample.at;
            return age.count() <= r->sample.stale_after_seconds;
        };

    for (const auto& [name, reading] : held) {
        const auto& sample = reading->sample;
        if (recorded.contains(name) || (!kind.empty() && sample.kind != kind))
            continue;
        latent_object object;
        object.name = name;
        object.kind = sample.kind;
        object.state = runs_now(name, sample.kind, reading) ? "running" : "stopped";
        object.health = "none";
        object.reason = "The generator grades it, and the record of the last minute holds none "
                        "of its gradings.";
        object.observed_at = sample.at;
        object.watched_since = reading->since;
        objects.push_back(std::move(object));
    }

    for (const auto& record : records) {
        if (!kind.empty() && record.kind != kind)
            continue;
        const auto found = held.find(record.name);
        const latent_reading* reading = found == held.end() ? nullptr : found->second;
        latent_object object;
        object.name = record.name;
        object.kind = record.kind;
        object.state = runs_now(record.name, record.kind, reading) ? "running" : "stopped";
        object.health = std::string(feed::to_string(feed::worst_of(record.checks)));
        object.observed_at = record.observed_at;
        object.watched_since = reading ? reading->since : record.graded_at;
        const auto inputs = std::ranges::find(record.checks, "inputs", &feed::latent_check::code);
        const bool produced =
            inputs == record.checks.end() || inputs->grade != feed::latent_grade::red;
        if (produced) {
            // The law's numbers are kept for the trace; the object states its law whole.
            for (const auto& value : record.values)
                if (!feed::is_law_value(value.label))
                    object.values.push_back({.label = value.label, .value = value.value});
            for (const auto& view : record.views)
                object.views.push_back({.name = view.name,
                                        .expected = static_cast<std::uint32_t>(view.expected),
                                        .delivered = static_cast<std::uint32_t>(view.delivered),
                                        .stale = static_cast<std::uint32_t>(view.stale),
                                        .distance = view.distance,
                                        .allowed = view.allowed,
                                        .noise = view.profile.noise,
                                        .wing_widening = view.profile.wing_widening,
                                        .expiry_widening = view.profile.expiry_widening,
                                        .quote_step = view.profile.quote_step,
                                        .missing_probability = view.profile.missing_probability,
                                        .stale_probability = view.profile.stale_probability,
                                        .outlier_probability = view.profile.outlier_probability,
                                        .outlier_size = view.profile.outlier_size,
                                        .bias = view.profile.bias});
        }
        for (const auto& check : record.checks)
            object.checks.push_back({.code = check.code,
                                     .grade = std::string(feed::to_string(check.grade)),
                                     .reason = check.reason,
                                     .where = check.where});
        for (const auto& change : record.changes)
            object.changes.push_back({.at = change.at,
                                      .code = change.check.code,
                                      .grade = std::string(feed::to_string(change.check.grade)),
                                      .reason = change.check.reason,
                                      .from = std::string(feed::to_string(change.from))});
        if (reading)
            object.law = reading->sample.law;
        objects.push_back(std::move(object));
    }
    std::ranges::sort(objects, {}, &latent_object::name);
    return objects;
}

/// The trace of one latent object as the wire states it.
[[nodiscard]] inline ores::synthetic::messaging::get_latent_trace_response
latent_trace_response_of(const latent_trace& trace) {
    namespace wire = ores::synthetic::messaging;
    const auto values_of = [](const std::vector<feed::latent_value>& values) {
        std::vector<wire::latent_value_point> out;
        for (const auto& value : values)
            if (!feed::is_law_value(value.label))
                out.push_back({.label = value.label, .value = value.value});
        return out;
    };
    wire::get_latent_trace_response resp;
    for (const auto& path : trace.paths) {
        wire::latent_point_path out{.label = path.label};
        for (const auto& point : path.points)
            out.points.push_back({.at = point.at, .value = point.value});
        resp.paths.push_back(std::move(out));
    }
    if (trace.turn) {
        wire::latent_turn turn{.last_good_at = trace.turn->last_good_at,
                               .first_bad_at = trace.turn->first_bad_at,
                               .last_good = values_of(trace.turn->last_good),
                               .first_bad = values_of(trace.turn->first_bad)};
        for (const auto& check : trace.turn->failed)
            turn.failed.push_back({.code = check.code,
                                   .grade = std::string(feed::to_string(check.grade)),
                                   .reason = check.reason,
                                   .where = check.where});
        resp.turn = std::move(turn);
    }
    return resp;
}

/**
 * @brief Answers how every latent object of the generator is doing.
 *
 * The answer depends on no party and on no use of an object. The latent market
 * is the installation's, so only the system tenant reads it, and a caller
 * needs to read the feeds of at least one kind. The answer is read from the
 * record of the latent market, and the watch adds what is live.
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
        using ores::service::messaging::reply;

        if (!admitted(msg))
            return;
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
        try {
            const auto nodes = sources_.latent_nodes();
            const auto records = latent_record_reader(ctx_).read(now);
            resp.objects = latent_objects_of(records,
                                             generators_.latent()->readings(now, running),
                                             running,
                                             req->kind,
                                             now,
                                             nodes);
            resp.success = true;
        } catch (const std::exception& e) {
            resp.message = "The request failed. The service log says why.";
            using namespace ores::logging;
            ORES_LOG_SEV(latent_market_handler_lg(), error)
                << "get_latent_market failed: " << e.what();
        }
        reply(nats_, msg, resp);
    }

    void trace(ores::nats::message msg) {
        using namespace ores::synthetic::messaging;
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;

        if (!admitted(msg))
            return;
        const auto req = decode<get_latent_trace_request>(msg);
        if (!req || req->name.empty()) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        const auto now = std::chrono::system_clock::now();
        get_latent_trace_response resp;
        try {
            resp = latent_trace_response_of(latent_record_reader(ctx_).trace(req->name, now));
            resp.success = true;
        } catch (const std::exception& e) {
            resp.message = "The request failed. The service log says why.";
            using namespace ores::logging;
            ORES_LOG_SEV(latent_market_handler_lg(), error)
                << "get_latent_trace failed: " << e.what();
        }
        resp.as_of = now;
        reply(nats_, msg, resp);
    }

private:
    /// Whether the caller may read the latent market; a refusal is answered here.
    [[nodiscard]] bool admitted(const ores::nats::message& msg) {
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        auto ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx) {
            error_reply(nats_, msg, ctx.error());
            return false;
        }
        const bool may = std::ranges::any_of(registry_.all(), [&](const auto* k) {
            return has_permission(*ctx, k->config_permission);
        });
        if (!may || !feed_kind_registry::is_system_caller(*ctx)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return false;
        }
        return true;
    }

    ores::nats::service::client& nats_;
    generator_fleet& generators_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    const feed_kind_registry& registry_;
    const source_control& sources_;
};

}

#endif
