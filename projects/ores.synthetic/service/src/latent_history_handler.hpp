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
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_HISTORY_HANDLER_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_HISTORY_HANDLER_HPP

#include "feed_kind_registry.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/// The rows of a history read: the instant kept, the instant sampled, the grade, a label and a
/// value, one row for each value and one row with no value for a sample that states none.
using latent_history_rows_t = std::vector<std::vector<std::optional<std::string>>>;

/**
 * @brief The samples of one latent object, from the rows of its history, the oldest first.
 *
 * The rows come in the order of the instants and, within one, in the order the object stated
 * its values, so consecutive rows of one instant are one sample.
 */
[[nodiscard]] inline std::vector<ores::synthetic::messaging::latent_history_sample>
latent_history_samples(const latent_history_rows_t& rows) {
    using ores::platform::time::datetime;
    std::vector<ores::synthetic::messaging::latent_history_sample> out;
    std::string current;
    for (const auto& row : rows) {
        if (row.size() < 5 || !row[0] || !row[1])
            continue;
        if (out.empty() || *row[0] != current) {
            current = *row[0];
            out.push_back({.sampled_at = datetime::from_iso8601_utc(current),
                           .observed_at = datetime::from_iso8601_utc(*row[1]),
                           .health = row[2].value_or(""),
                           .values = {}});
        }
        if (row[3] && row[4])
            out.back().values.push_back({.label = *row[3], .value = std::stod(*row[4])});
    }
    return out;
}

/**
 * @brief The changes of settings, from the instants their rows began, the oldest first.
 *
 * One save writes a feed's row and each of its expiries' rows a moment apart, and the history
 * keeps one sample a minute, so an instant less than a minute after the one before it belongs
 * to the same change, which is dated by the first instant of the run.
 */
[[nodiscard]] inline std::vector<std::chrono::system_clock::time_point>
settings_changes(std::vector<std::chrono::system_clock::time_point> instants) {
    std::ranges::sort(instants);
    std::vector<std::chrono::system_clock::time_point> out;
    for (std::size_t i = 0; i < instants.size(); ++i)
        if (i == 0 || instants[i] - instants[i - 1] >= std::chrono::minutes{1})
            out.push_back(instants[i]);
    return out;
}

/// A sample the history kept: the minute it was kept, as the store states it, and the instant
/// it was graded from.
struct latent_history_kept {
    std::string sampled_at;
    std::chrono::system_clock::time_point observed_at;
};

/**
 * @brief The samples a comparison draws, by the minute each was kept, the oldest first.
 *
 * A comparison at a change draws the last sample graded at or before it against the last one
 * graded before the next change, or the latest; a comparison at the oldest sample draws it
 * against the last one before the first change. So the samples it needs are the oldest, the
 * latest, and the last one graded at or before each change, whatever the length of the history.
 */
[[nodiscard]] inline std::vector<std::string>
latent_history_picks(const std::vector<latent_history_kept>& kept,
                     const std::vector<std::chrono::system_clock::time_point>& changes) {
    if (kept.empty())
        return {};
    std::vector<std::size_t> picked{0, kept.size() - 1};
    for (const auto change : changes) {
        const auto after = std::ranges::find_if(
            kept, [change](const latent_history_kept& k) { return k.observed_at > change; });
        if (after != kept.begin())
            picked.push_back(static_cast<std::size_t>(std::distance(kept.begin(), after)) - 1);
    }
    std::ranges::sort(picked);
    const auto [first, last] = std::ranges::unique(picked);
    picked.erase(first, last);
    std::vector<std::string> out;
    out.reserve(picked.size());
    for (const auto i : picked)
        out.push_back(kept[i].sampled_at);
    return out;
}

/**
 * @brief Answers the history of one latent object, and when the settings of its feed changed.
 *
 * The history is the short one the recorder keeps, one sample a minute for two days at most. A
 * setting changed when a version of the feed's settings began, so the instants are the starts
 * of the versions of the rows the object's source name keys, and of a surface's expiries. The
 * answer holds only the samples a comparison draws, so its size follows the number of changes,
 * not the length of the history. Like the latent market, the history depends on no party, and
 * only the system tenant reads it.
 */
class latent_history_handler {
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.latent_history_handler");
        return instance;
    }

public:
    latent_history_handler(ores::nats::service::client& nats,
                           const ores::database::context& ctx,
                           std::optional<ores::security::jwt::jwt_authenticator> verifier,
                           const feed_kind_registry& registry)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier))
        , registry_(registry) {}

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
        const auto req = decode<get_latent_history_request>(msg);
        if (!req || req->object.empty()) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        const auto hours = std::to_string(std::clamp<std::uint32_t>(req->hours, 1, 48));
        get_latent_history_response resp;
        try {
            using ores::database::query_builder::execute_parameterized_multi_column_query;
            using ores::platform::time::datetime;
            std::vector<std::chrono::system_clock::time_point> instants;
            for (const auto& at : ores::database::query_builder::execute_parameterized_string_query(
                     *ctx,
                     changes_sql,
                     {req->object, hours},
                     lg(),
                     "Reading when the settings of a latent object changed"))
                instants.push_back(datetime::from_iso8601_utc(at));
            resp.settings_changed = settings_changes(std::move(instants));

            std::vector<latent_history_kept> kept;
            for (const auto& row : execute_parameterized_multi_column_query(
                     *ctx, kept_sql, {req->object, hours}, lg(), "Reading a latent history"))
                if (row.size() == 2 && row[0] && row[1])
                    kept.push_back({*row[0], datetime::from_iso8601_utc(*row[1])});
            const auto picks = latent_history_picks(kept, resp.settings_changed);
            if (!picks.empty()) {
                // The minutes go back as kept_sql wrote them, to the microsecond and with no
                // space or comma, so they need no quoting in the array literal and match exactly.
                std::string minutes = "{";
                for (const auto& at : picks)
                    minutes += (minutes.size() > 1 ? "," : "") + at;
                minutes += '}';
                resp.samples = latent_history_samples(execute_parameterized_multi_column_query(
                    *ctx,
                    samples_sql,
                    {req->object, minutes},
                    lg(),
                    "Reading the samples of a latent comparison"));
            }
            resp.success = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "The history of " << req->object << " was not read: " << e.what();
            resp.message = "The history of the latent object could not be read.";
        }
        reply(nats_, msg, resp);
    }

private:
    static constexpr const char* iso_of = "'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"'";

    inline static const std::string kept_sql =
        std::string("select to_char(sampled_at at time zone 'UTC', ") + iso_of +
        "), to_char(observed_at at time zone 'UTC', " + iso_of +
        ") from ores_synthetic_latent_samples_tbl"
        " where object_name = $1 and sampled_at >= now() - make_interval(hours => $2::int)"
        " order by sampled_at";

    inline static const std::string samples_sql =
        std::string("select to_char(s.sampled_at at time zone 'UTC', ") + iso_of +
        "), to_char(s.observed_at at time zone 'UTC', " + iso_of +
        "), s.health, e.item ->> 'label', e.item ->> 'value'"
        " from ores_synthetic_latent_samples_tbl s"
        " left join lateral jsonb_array_elements(s.latent_values) with ordinality as e(item, n)"
        " on true"
        " where s.object_name = $1 and s.sampled_at = any($2::timestamptz[])"
        " order by s.sampled_at, e.n";

    inline static const std::string changes_sql =
        std::string("select distinct to_char(c.valid_from at time zone 'UTC', ") + iso_of +
        ") from ("
        " select valid_from from ores_synthetic_fx_spot_generation_configs_tbl"
        "  where source_name = $1"
        " union all select valid_from from ores_synthetic_ir_curve_generation_configs_tbl"
        "  where source_name = $1"
        " union all select valid_from from ores_synthetic_fx_vol_surface_feeds_tbl"
        "  where source_name = $1"
        " union all select e.valid_from from ores_synthetic_fx_vol_surface_feed_expiries_tbl e"
        "  join ores_synthetic_fx_vol_surface_feeds_tbl f on f.id = e.feed_id"
        "  where f.source_name = $1"
        ") c where c.valid_from >= now() - make_interval(hours => $2::int)"
        " order by 1";

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    const feed_kind_registry& registry_;
};

}

#endif
