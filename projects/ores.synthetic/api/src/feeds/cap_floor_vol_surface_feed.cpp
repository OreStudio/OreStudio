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
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_feed.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <algorithm>
#include <cctype>
#include <charconv>
#include <cmath>
#include <format>
#include <limits>
#include <ranges>
#include <set>
#include <stdexcept>

namespace ores::synthetic::feed {

using ores::analytics::quant::math::rng_stream;
using ores::analytics::quant::math::series_key;
using ores::analytics::quant::math::stream_key;
using ores::analytics::quant::service::contributor_noise_profile;
using ores::analytics::quant::service::run_market;
using ores::analytics::quant::service::tick_context;

namespace {

/// The range a cap's normal volatility may take: a hundredth of a basis point a year to a
/// thousand basis points.
constexpr double least_cap_volatility = 1e-6;
constexpr double most_cap_volatility = 0.1;

auto& cap_floor_vol_surface_feed_lg() {
    static auto instance =
        ores::logging::make_logger("ores.synthetic.api.cap_floor_vol_surface_feed");
    return instance;
}

/// The labels of a comma list, each trimmed, empty ones dropped.
std::vector<std::string> cap_labels_of(std::string_view list) {
    std::vector<std::string> out;
    for (const auto part : std::views::split(list, ',')) {
        std::string label(part.begin(), part.end());
        std::erase_if(label, [](unsigned char c) { return std::isspace(c) != 0; });
        if (!label.empty())
            out.push_back(std::move(label));
    }
    return out;
}

std::string lower_dotted(std::string_view s) {
    std::string out(s);
    std::ranges::transform(out, out.begin(), [](unsigned char c) {
        return c == '-' ? '.' : static_cast<char>(std::tolower(c));
    });
    return out;
}

}

std::expected<cap_floor_vol_grid, std::string>
cap_floor_vol_grid_of(const domain::cap_floor_vol_surface_feed& row) {
    cap_floor_vol_grid grid;
    // A caplet's period is the rate computation period: an overnight index's tenor is a day,
    // and its caplet compounds the fixings of the whole period.
    const auto period = derived_ir_tenor_years(row.rate_computation_period);
    if (!period || !(*period > 0.0))
        return std::unexpected(std::format("The rate computation period '{}' is not a count and a "
                                           "unit.",
                                           row.rate_computation_period));
    grid.index_years = *period;
    // An overnight index's tenor is a day, and only an overnight index compounds its fixings over
    // the caplet's period: a term index fixes once, at the period's start.
    const auto index = derived_ir_tenor_years(row.index_tenor);
    if (!index || !(*index > 0.0))
        return std::unexpected(
            std::format("The index tenor '{}' is not a count and a unit.", row.index_tenor));
    grid.rate = row.index_tenor.ends_with('D') ?
                    ores::analytics::quant::math::caplet_rate::compounded_overnight :
                    ores::analytics::quant::math::caplet_rate::term;

    for (auto& label : cap_labels_of(row.maturities)) {
        const auto years = derived_ir_tenor_years(label);
        if (!years || !(*years > 0.0))
            return std::unexpected(
                std::format("The maturity '{}' is not a count and a unit.", label));
        grid.maturities.push_back({.maturity_id = std::move(label), .years = *years});
    }
    if (grid.maturities.empty())
        return std::unexpected(std::string("The surface lists no maturity."));
    std::ranges::sort(grid.maturities, {}, &cap_maturity::years);
    for (std::size_t i = 1; i < grid.maturities.size(); ++i)
        if (!(grid.maturities[i].years > grid.maturities[i - 1].years))
            return std::unexpected(std::format("The maturities '{}' and '{}' are one length.",
                                               grid.maturities[i - 1].maturity_id,
                                               grid.maturities[i].maturity_id));

    for (auto& label : cap_labels_of(row.strikes)) {
        if (label == "ATM") {
            grid.strikes.push_back({.strike_id = std::move(label), .rate = std::nullopt});
            continue;
        }
        double rate = 0.0;
        const auto* end = label.data() + label.size();
        const auto [at, error] = std::from_chars(label.data(), end, rate);
        if (error != std::errc{} || at != end || !std::isfinite(rate))
            return std::unexpected(
                std::format("The strike '{}' is neither ATM nor a rate.", label));
        grid.strikes.push_back({.strike_id = std::move(label), .rate = rate});
    }
    if (grid.strikes.empty())
        return std::unexpected(std::string("The surface lists no strike."));
    return grid;
}

std::expected<cap_floor_vol_surface_emitter, std::string>
make_cap_floor_vol_surface_emitter(const cap_floor_vol_surface_feed_build_input& input,
                                   std::uint64_t run_seed) {
    const auto& row = input.config;
    if (!input.contributor_profiles.empty() &&
        input.contributor_profiles.size() != input.contributors.size())
        return std::unexpected(
            std::format("The surface names {} contributor(s) and {} noise profile(s).",
                        input.contributors.size(),
                        input.contributor_profiles.size()));
    auto grid = cap_floor_vol_grid_of(row);
    if (!grid)
        return std::unexpected(grid.error());

    std::vector<latent_contributor_spec> contributors;
    contributors.reserve(input.contributors.size());
    for (std::size_t c = 0; c < input.contributors.size(); ++c) {
        const auto& name = input.contributors[c];
        contributors.push_back(
            {.source_name = name,
             .profile = input.contributor_profiles.empty() ? contributor_noise_profile{} :
                                                             input.contributor_profiles[c],
             .stream = rng_stream(
                 stream_key{.run_seed = run_seed,
                            .series = series_key(std::format("{}/{}", row.source_name, name)),
                            .purpose = ores::analytics::quant::math::draw_purpose::price})});
    }
    return cap_floor_vol_surface_emitter::make(std::move(grid->maturities),
                                               std::move(grid->strikes),
                                               grid->index_years,
                                               grid->rate,
                                               std::move(contributors));
}

std::string cap_floor_quote_uri(const domain::cap_floor_vol_surface_feed& row,
                                const cap_maturity& maturity,
                                const cap_strike& strike) {
    auto out = "oresmd://ir/" + row.currency_code +
               "?type=quote&instrument=capfloor&quote=" + std::string(derived_ir_field) +
               "&index_name=" + row.index_name + "&term=" + maturity.maturity_id +
               "&index_tenor=" + row.index_tenor;
    if (!strike.rate)
        return out + "&atm=1&relative=1&strike_level=0";
    return out + std::format("&atm=0&relative=0&strike_level={}", *strike.rate);
}

std::string cap_floor_view_name(std::string_view provider_code, std::string_view index_name) {
    return "synthetic." + lower_dotted(provider_code) + ".ir.cap_floor." + lower_dotted(index_name);
}

cap_floor_vol_surface_feed::cap_floor_vol_surface_feed(
    ores::nats::service::client& nats,
    std::string source_name,
    std::string nats_subject,
    cap_floor_vol_surface_feed_build_input input,
    std::uint64_t run_seed,
    run_market& market,
    double sensitivity,
    const ores::analytics::quant::domain::arrival_spec& arrival)
    : nats_(nats)
    , source_name_(std::move(source_name))
    , nats_subject_(std::move(nats_subject))
    , input_(std::move(input))
    , arrival_(arrival)
    , sensitivity_(sensitivity)
    , market_(market) {
    if (input_.contributors.empty())
        throw std::invalid_argument("Feed " + source_name_ + " names no contributor");
    auto made = make_cap_floor_vol_surface_emitter(input_, run_seed);
    if (!made)
        throw std::invalid_argument("Feed " + source_name_ + " did not start: " + made.error());
    emitter_ = std::move(*made);

    // The swaption surface publishes its shortest tenor under the curve's name, and the curve's
    // feed its volatility state, so the caps read the curve their row names and no other.
    using ores::analytics::quant::domain::market_member_kind;
    auto& values = market_.values();
    board_ = {
        .latent = values.member_of(market_member_kind::latent_surface, input_.config.curve_name),
        .volatility =
            values.member_of(market_member_kind::volatility_state, input_.config.curve_name),
        .index_curve = values.member_of(market_member_kind::curve, input_.config.index_curve_name)};

    const auto grid = cap_floor_vol_grid_of(input_.config);
    if (!grid)
        throw std::invalid_argument("Feed " + source_name_ + " did not start: " + grid.error());
    for (const auto& maturity : grid->maturities)
        for (const auto& strike : grid->strikes)
            series_uris_.push_back(cap_floor_quote_uri(input_.config, maturity, strike));
}

void cap_floor_vol_surface_feed::start() {
    if (handle_)
        return;
    handle_ = market_.loop().add({.series = series_key(source_name_),
                                  .arrival = arrival_,
                                  .sensitivity = sensitivity_,
                                  .name = source_name_,
                                  .group = "ir",
                                  .driver_count = 0},
                                 [this](const tick_context& context) { return tick(context); });
}

void cap_floor_vol_surface_feed::stop() {
    if (handle_) {
        market_.loop().remove(*handle_);
        handle_.reset();
    }
}

std::string cap_floor_vol_surface_feed::refuse(std::string reason,
                                               std::chrono::system_clock::time_point at) {
    if (watch_ && watch_->due(source_name_, at))
        watch_->observe(
            {.object = source_name_,
             .kind = std::string(cap_floor_vol_surface_feed_kind),
             .at = at,
             .refusal = reason,
             .stale_after_seconds = latent_stale_after_seconds(arrival_.ticks_per_hour)});
    if (reason != refusal_) {
        ORES_LOG_SEV(cap_floor_vol_surface_feed_lg(), ores::logging::warn)
            << "Synthetic cap and floor surface '" << source_name_
            << "' publishes nothing: " << reason;
        refusal_ = reason;
        if (journal_)
            journal_->raise(source_name_, "no market: " + reason);
    }
    return "no market: " + reason;
}

bool cap_floor_vol_surface_feed::serves(const sink_map& sinks, const std::string& contributor) {
    return std::ranges::any_of(
        sinks, [&](const auto& entry) { return entry.second.contributor == contributor; });
}

std::string cap_floor_vol_surface_feed::tick(const tick_context& context) {
    const auto& values = market_.values();
    const auto latent = values.view(board_.latent);
    if (!latent.published)
        return refuse(std::format("latent:{}", latent.code), context.observed_at);
    const auto state = values.view(board_.volatility);
    if (!state.published)
        return refuse(std::format("volatility:{}", state.code), context.observed_at);
    const auto curve = values.view(board_.index_curve);
    if (!curve.published)
        return refuse(std::format("curve:{}", curve.code), context.observed_at);

    const auto stepped = emitter_->step({.swaption = latent.surface,
                                         .state = state.volatility,
                                         .curve = curve.points,
                                         .spot_date = curve.spot_date});
    if (!stepped)
        return refuse(std::move(stepped.error()), context.observed_at);
    if (!refusal_.empty() || !published_once_) {
        ORES_LOG_SEV(cap_floor_vol_surface_feed_lg(), ores::logging::info)
            << "Synthetic cap and floor surface '" << source_name_ << "' publishes from the "
            << "swaption state of '" << input_.config.curve_name << "'";
        refusal_.clear();
        published_once_ = true;
        if (journal_)
            journal_->clear(source_name_);
    }

    const auto points = *stepped;
    const auto& codec = ores::nats::default_wire_codec();
    const auto now = context.observed_at;
    const auto per_contributor = emitter_->points_per_contributor();
    std::shared_ptr<const sink_map> sinks;
    {
        const std::lock_guard lock(sinks_mu_);
        sinks = sinks_;
    }
    std::size_t sent = 0;
    for (std::size_t c = 0; c < emitter_->contributor_count(); ++c) {
        const auto& who = emitter_->contributor_name(c);
        // A contributor no adapter serves, such as the clean one, quotes nothing.
        if (!serves(*sinks, who))
            continue;
        for (const auto& point : points.subspan(c * per_contributor, per_contributor)) {
            if (!point.value)
                continue;
            const auto key = std::pair{point.maturity_id, point.strike_id};
            for (const auto& [adapter, sink] : *sinks) {
                if (sink.contributor != who)
                    continue;
                const auto target = sink.targets.find(key);
                if (target == sink.targets.end())
                    continue;
                ores::marketdata::messaging::adapter_tick message;
                message.id_scheme = target->second.id.id_scheme;
                message.external_id = target->second.id.external_id;
                message.field = target->second.id.field;
                message.value = std::format("{}", *point.value);
                message.vendor_time = now;
                message.sequence = published_.load(std::memory_order_relaxed) + sent;
                nats_.publish(target->second.subject, codec.encode(message));
                ++sent;
            }
        }
    }
    published_.fetch_add(sent, std::memory_order_relaxed);
    state_sample(now, *sinks);
    return std::format("{} point(s)", sent);
}

void cap_floor_vol_surface_feed::state_sample(std::chrono::system_clock::time_point at,
                                              const sink_map& sinks) {
    if (!watch_ || !watch_->due(source_name_, at) || !emitter_)
        return;
    latent_sample sample{.object = source_name_,
                         .kind = std::string(cap_floor_vol_surface_feed_kind),
                         .at = at,
                         .low = least_cap_volatility,
                         .high = most_cap_volatility,
                         .stale_after_seconds =
                             latent_stale_after_seconds(arrival_.ticks_per_hour)};
    const auto points = emitter_->points();
    const auto clean = emitter_->clean();
    const auto per_contributor = emitter_->points_per_contributor();
    for (std::size_t i = 0; i < per_contributor; ++i)
        if (points[i].strike_id == "ATM" && clean[i])
            sample.values.push_back({.label = points[i].maturity_id + " ATM", .value = *clean[i]});
    if (auto law = latent_law_of(*emitter_, input_.config.curve_name)) {
        sample.law_values = latent_law_values(*law);
        sample.law = std::move(law);
    }
    // Each caplet is an option on a forward rate of its own, so no calendar bound links two
    // expiries: only a butterfly is a fault of the shape.
    for (const auto& violation :
         ores::analytics::quant::service::essvi_violations(emitter_->caplet_surface()))
        if (violation.kind == ores::analytics::quant::service::essvi_arbitrage_kind::butterfly)
            sample.shape_faults.push_back({.kind = "butterfly", .where = violation.expiry_id});

    const auto wings = emitter_->wings();
    const auto years = emitter_->years();
    for (std::size_t c = 0; c < emitter_->contributor_count(); ++c) {
        const auto& who = emitter_->contributor_name(c);
        if (!serves(sinks, who))
            continue;
        const auto profile = input_.contributor_profiles.empty() ?
                                 ores::analytics::quant::service::contributor_noise_profile{} :
                                 input_.contributor_profiles[c];
        latent_view view{.name = who, .expected = per_contributor, .profile = profile};
        double worst_excess = -std::numeric_limits<double>::infinity();
        for (std::size_t i = 0; i < per_contributor; ++i) {
            const auto& point = points[c * per_contributor + i];
            // A cap no market quotes this step is not expected of anyone.
            if (!clean[i]) {
                --view.expected;
                continue;
            }
            if (!point.value)
                continue;
            ++view.delivered;
            if (point.stale) {
                ++view.stale;
                continue;
            }
            // Four deviations of the point's noise, beside its bias, outlier and half a step.
            const double noise = profile.noise * (1.0 + profile.wing_widening * wings[i]) *
                                 (1.0 + profile.expiry_widening * std::max(0.0, years[i] - 1.0));
            const double allowed = std::abs(profile.bias) + profile.outlier_size +
                                   0.5 * profile.quote_step + 4.0 * noise;
            const double distance = std::abs(*point.value - *clean[i]);
            if (distance - allowed > worst_excess) {
                worst_excess = distance - allowed;
                view.distance = distance;
                view.allowed = allowed;
            }
        }
        sample.views.push_back(std::move(view));
    }
    watch_->observe(std::move(sample));
}

void cap_floor_vol_surface_feed::attach(const std::string& adapter_id,
                                        const std::string& contributor,
                                        point_targets targets) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->insert_or_assign(adapter_id,
                           sink{.contributor = contributor, .targets = std::move(targets)});
    sinks_ = std::move(next);
}

std::size_t cap_floor_vol_surface_feed::detach(const std::string& adapter_id) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->erase(adapter_id);
    sinks_ = std::move(next);
    return sinks_->size();
}

}
