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
#include "ores.synthetic.api/feeds/swaption_vol_surface_feed.hpp"
#include "ores.analytics.quant/math/forward_swap_rate.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <algorithm>
#include <cctype>
#include <chrono>
#include <cmath>
#include <format>
#include <limits>
#include <ranges>
#include <span>
#include <stdexcept>
#include <utility>

namespace ores::synthetic::feed {

using ores::analytics::quant::math::rng_stream;
using ores::analytics::quant::math::series_key;
using ores::analytics::quant::math::stream_key;
using ores::analytics::quant::service::contributor_noise_profile;
using ores::analytics::quant::service::latent_surface_dynamics;
using ores::analytics::quant::service::latent_surface_expiry;
using ores::analytics::quant::service::run_market;
using ores::analytics::quant::service::tick_context;

namespace {

auto& swaption_vol_surface_feed_lg() {
    static auto instance =
        ores::logging::make_logger("ores.synthetic.api.swaption_vol_surface_feed");
    return instance;
}

constexpr double swaption_step_years = 1.0 / 365.0;

/// The labels of a comma list, each in its years, sorted by length.
std::expected<std::vector<std::pair<double, std::string>>, std::string>
read_tenor_list(std::string_view list, std::string_view what) {
    std::vector<std::pair<double, std::string>> out;
    for (const auto part : std::views::split(list, ',')) {
        std::string label(part.begin(), part.end());
        std::erase_if(label, [](unsigned char c) { return std::isspace(c) != 0; });
        if (label.empty())
            continue;
        const auto years = derived_ir_tenor_years(label);
        if (!years || !(*years > 0.0))
            return std::unexpected(
                std::format("The {} '{}' is not a count and a unit.", what, label));
        out.emplace_back(*years, std::move(label));
    }
    if (out.empty())
        return std::unexpected(std::format("The surface lists no {}.", what));
    std::ranges::sort(out, [](const auto& a, const auto& b) { return a.first < b.first; });
    for (std::size_t i = 1; i < out.size(); ++i)
        if (!(out[i].first > out[i - 1].first))
            return std::unexpected(std::format(
                "The {}s '{}' and '{}' are one length.", what, out[i - 1].second, out[i].second));
    return out;
}

}

std::expected<swaption_vol_grid, std::string>
swaption_vol_grid_of(const domain::swaption_vol_surface_feed& row) {
    const auto expiries = read_tenor_list(row.expiries, "expiry");
    if (!expiries)
        return std::unexpected(expiries.error());
    const auto terms = read_tenor_list(row.terms, "term");
    if (!terms)
        return std::unexpected(terms.error());
    swaption_vol_grid grid;
    for (const auto& [years, label] : *expiries)
        grid.expiries.push_back({.expiry_id = label, .years = years});
    for (const auto& [years, label] : *terms)
        grid.terms.push_back({.term_id = label, .years = years});
    return grid;
}

std::size_t swaption_vol_driver_count(const swaption_vol_grid& grid) {
    return grid.terms.size() * (grid.expiries.size() + 2);
}

std::expected<std::vector<double>, std::string>
swaption_forwards(std::span<const ores::analytics::quant::domain::curve_point> curve,
                  std::chrono::year_month_day spot_date,
                  const swaption_vol_grid& grid) {
    std::vector<double> out;
    out.reserve(grid.terms.size() * grid.expiries.size());
    for (const auto& term : grid.terms)
        for (const auto& expiry : grid.expiries) {
            const auto rate = ores::analytics::quant::math::forward_swap_rate(
                curve, spot_date, expiry.years, term.years);
            if (!rate)
                return std::unexpected(std::format(
                    "the {}x{} forward: {}", expiry.expiry_id, term.term_id, rate.error()));
            out.push_back(*rate);
        }
    return out;
}

std::expected<swaption_vol_surface_emitter, std::string>
make_swaption_vol_surface_emitter(const swaption_vol_surface_feed_build_input& input,
                                  std::uint64_t run_seed,
                                  const ores::analytics::quant::domain::volatility_state& state,
                                  std::span<const double> forwards) {
    const auto& row = input.config;
    if (!input.contributor_profiles.empty() &&
        input.contributor_profiles.size() != input.contributors.size())
        return std::unexpected(
            std::format("The surface names {} contributor(s) and {} noise profile(s).",
                        input.contributors.size(),
                        input.contributor_profiles.size()));
    auto grid = swaption_vol_grid_of(row);
    if (!grid)
        return std::unexpected(grid.error());

    latent_surface_dynamics dynamics;
    dynamics.variance_reversion.assign(grid->expiries.size(), row.variance_reversion);
    dynamics.variance_volatility.assign(grid->expiries.size(), row.variance_volatility);
    dynamics.skew_reversion = row.skew_reversion;
    dynamics.skew_volatility = row.skew_volatility;
    dynamics.curvature_reversion = row.curvature_reversion;
    dynamics.curvature_volatility = row.curvature_volatility;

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
    return swaption_vol_surface_emitter::make(std::move(grid->expiries),
                                              std::move(grid->terms),
                                              std::move(dynamics),
                                              std::move(contributors),
                                              swaption_step_years,
                                              state,
                                              forwards);
}

std::string swaption_view_name(std::string_view provider_code, std::string_view currency) {
    auto lower = [](std::string_view s) {
        std::string out(s);
        std::ranges::transform(
            out, out.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        return out;
    };
    return "synthetic." + lower(provider_code) + ".ir.swaption." + lower(currency);
}

swaption_vol_surface_feed::swaption_vol_surface_feed(
    ores::nats::service::client& nats,
    std::string source_name,
    std::string nats_subject,
    swaption_vol_surface_feed_build_input input,
    std::uint64_t run_seed,
    run_market& market,
    double sensitivity,
    const ores::analytics::quant::domain::arrival_spec& arrival)
    : nats_(nats)
    , source_name_(std::move(source_name))
    , nats_subject_(std::move(nats_subject))
    , input_(std::move(input))
    , run_seed_(run_seed)
    , arrival_(arrival)
    , sensitivity_(sensitivity)
    , market_(market) {
    if (input_.contributors.empty())
        throw std::invalid_argument("Feed " + source_name_ + " names no contributor");
    auto grid = swaption_vol_grid_of(input_.config);
    if (!grid)
        throw std::invalid_argument("Feed " + source_name_ + " did not start: " + grid.error());
    grid_ = std::move(*grid);
    driver_count_ = swaption_vol_driver_count(grid_);
    if (!input_.contributor_profiles.empty() &&
        input_.contributor_profiles.size() != input_.contributors.size())
        throw std::invalid_argument(std::format("Feed {} names {} contributor(s) and {} noise "
                                                "profile(s)",
                                                source_name_,
                                                input_.contributors.size(),
                                                input_.contributor_profiles.size()));
    profiles_.reserve(input_.contributors.size());
    for (std::size_t c = 0; c < input_.contributors.size(); ++c)
        profiles_.push_back(input_.contributor_profiles.empty() ? contributor_noise_profile{} :
                                                                  input_.contributor_profiles[c]);

    // The curve and its volatility state are the members the curve's feed publishes under its
    // own source name, so the surface reads the curve its row names and no other.
    using ores::analytics::quant::domain::market_member_kind;
    auto& values = market_.values();
    board_ = {.curve = values.member_of(market_member_kind::curve, input_.config.curve_name),
              .volatility =
                  values.member_of(market_member_kind::volatility_state, input_.config.curve_name),
              .latent =
                  values.member_of(market_member_kind::latent_surface, input_.config.curve_name)};
    latent_points_.resize(grid_.expiries.size());

    for (const auto& term : grid_.terms)
        for (const auto& expiry : grid_.expiries)
            for (const auto level : derived_ir_strike_levels)
                series_uris_.push_back(derived_ir_quote_uri({.ccy = input_.config.currency_code,
                                                             .expiry = expiry.expiry_id,
                                                             .term = term.term_id,
                                                             .strike = std::string(level)}));
}

void swaption_vol_surface_feed::start() {
    if (handle_)
        return;
    handle_ = market_.loop().add({.series = series_key(source_name_),
                                  .arrival = arrival_,
                                  .sensitivity = sensitivity_,
                                  .name = source_name_,
                                  .group = "ir",
                                  .driver_count = driver_count_},
                                 [this](const tick_context& context) { return tick(context); });
}

void swaption_vol_surface_feed::stop() {
    if (handle_) {
        market_.loop().remove(*handle_);
        handle_.reset();
    }
}

std::expected<void, std::string> swaption_vol_surface_feed::follow_curve() {
    const auto& values = market_.values();
    const auto curve = values.view(board_.curve);
    if (!curve.published)
        return std::unexpected(std::format("curve:{}", curve.code));
    const auto state = values.view(board_.volatility);
    if (!state.published)
        return std::unexpected(std::format("volatility:{}", state.code));

    // A normal short rate reads no forward, so a curve too short to price the longest swap holds
    // the surface back only when the backbone is not zero.
    std::span<const double> forwards;
    if (auto read = swaption_forwards(curve.points, curve.spot_date, grid_); read) {
        forwards_ = std::move(*read);
        forwards = forwards_;
    } else if (state.volatility.backbone != 0.0) {
        return std::unexpected(read.error());
    } else {
        forwards_.clear();
    }

    if (!emitter_) {
        auto made =
            make_swaption_vol_surface_emitter(input_, run_seed_, state.volatility, forwards);
        if (!made)
            return std::unexpected("the curve's law gives no start: " + made.error());
        emitter_ = std::move(*made);
        ORES_LOG_SEV(swaption_vol_surface_feed_lg(), ores::logging::info)
            << "SYNTHETIC SWAPTION SURFACE START: '" << source_name_ << "' from the law of '"
            << input_.config.curve_name << "', " << grid_.terms.size() << " tenor(s) of "
            << grid_.expiries.size() << " expiries";
        return {};
    }
    if (auto followed = emitter_->follow(state.volatility, forwards); !followed)
        return std::unexpected("the curve's law refuses its state: " + followed.error());
    return {};
}

std::string swaption_vol_surface_feed::refuse(std::string reason,
                                              std::chrono::system_clock::time_point at) {
    if (watch_ && watch_->due(source_name_, at))
        watch_->observe(
            {.object = source_name_,
             .kind = std::string(swaption_vol_surface_feed_kind),
             .at = at,
             .refusal = reason,
             .stale_after_seconds = latent_stale_after_seconds(arrival_.ticks_per_hour)});
    if (reason != refusal_) {
        ORES_LOG_SEV(swaption_vol_surface_feed_lg(), ores::logging::warn)
            << "Synthetic swaption surface '" << source_name_ << "' publishes nothing: " << reason;
        refusal_ = reason;
        if (journal_)
            journal_->raise(source_name_, "no market: " + reason);
    }
    return "no market: " + reason;
}

bool swaption_vol_surface_feed::serves(const sink_map& sinks, const std::string& contributor) {
    return std::ranges::any_of(
        sinks, [&](const auto& entry) { return entry.second.contributor == contributor; });
}

void swaption_vol_surface_feed::state_sample(std::chrono::system_clock::time_point at,
                                             const sink_map& sinks) {
    if (!watch_ || !watch_->due(source_name_, at) || !emitter_)
        return;
    // A normal volatility from a hundredth of a basis point a year to a thousand basis points.
    latent_sample sample{.object = source_name_,
                         .kind = std::string(swaption_vol_surface_feed_kind),
                         .at = at,
                         .low = 1e-6,
                         .high = 0.1,
                         .stale_after_seconds =
                             latent_stale_after_seconds(arrival_.ticks_per_hour)};
    const auto points = emitter_->points();
    const auto clean = emitter_->clean();
    const auto per_contributor = emitter_->points_per_contributor();
    for (std::size_t i = 0; i < per_contributor; ++i)
        if (points[i].strike == "ATM")
            sample.values.push_back(
                {.label = points[i].term_id + " " + points[i].expiry_id + " ATM",
                 .value = clean[i]});
    if (auto law = latent_law_of(*emitter_, input_.config.curve_name)) {
        sample.law_values = latent_law_values(*law);
        sample.law = std::move(law);
    }
    // A tenor's expiries are options on different forward swaps, so no calendar bound links them:
    // only a butterfly is a fault of its shape.
    for (std::size_t t = 0; t < grid_.terms.size(); ++t)
        for (const auto& violation :
             ores::analytics::quant::service::essvi_violations(emitter_->surface(t)))
            if (violation.kind == ores::analytics::quant::service::essvi_arbitrage_kind::butterfly)
                sample.shape_faults.push_back(
                    {.kind = "butterfly",
                     .where = grid_.terms[t].term_id + " " + violation.expiry_id});

    const auto levels = derived_ir_strike_levels.size();
    const auto expiries = grid_.expiries.size();
    for (std::size_t c = 0; c < emitter_->contributor_count(); ++c) {
        const auto& who = emitter_->contributor_name(c);
        if (!serves(sinks, who))
            continue;
        const auto& profile = profiles_[c];
        latent_view view{.name = who, .expected = per_contributor, .profile = profile};
        double worst_excess = -std::numeric_limits<double>::infinity();
        for (std::size_t i = 0; i < per_contributor; ++i) {
            const auto& point = points[c * per_contributor + i];
            if (!point.value)
                continue;
            ++view.delivered;
            if (point.stale) {
                ++view.stale;
                continue;
            }
            // Four deviations of the point's noise, beside its bias, outlier and half a step. The
            // emitter orders a contributor's points by term, then expiry, then strike level.
            const double years = grid_.expiries[(i / levels) % expiries].years;
            const double wing = 0.5 * std::erf(std::abs(point.distance) / std::sqrt(2.0));
            const double noise = profile.noise * (1.0 + profile.wing_widening * wing) *
                                 (1.0 + profile.expiry_widening * std::max(0.0, years - 1.0));
            const double allowed = std::abs(profile.bias) + profile.outlier_size +
                                   0.5 * profile.quote_step + 4.0 * noise;
            const double distance = std::abs(*point.value - clean[i]);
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

std::string swaption_vol_surface_feed::tick(const tick_context& context) {
    if (context.drivers.size() != driver_count_)
        return refuse(std::format("{} of {} driver(s)", context.drivers.size(), driver_count_),
                      context.observed_at);
    if (auto followed = follow_curve(); !followed)
        return refuse(std::move(followed.error()), context.observed_at);
    if (!refusal_.empty() || !published_once_) {
        if (!refusal_.empty())
            ORES_LOG_SEV(swaption_vol_surface_feed_lg(), ores::logging::info)
                << "Synthetic swaption surface '" << source_name_ << "' publishes again";
        refusal_.clear();
        published_once_ = true;
        if (journal_)
            journal_->clear(source_name_);
    }

    const auto points = emitter_->step(context.drivers);
    const auto& codec = ores::nats::default_wire_codec();
    const auto now = context.observed_at;
    publish_latent(now);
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
        for (std::size_t i = 0; i < per_contributor; ++i) {
            const auto& point = points[c * per_contributor + i];
            if (!point.value)
                continue;
            const auto key = std::tuple{point.term_id, point.expiry_id, point.strike};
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

void swaption_vol_surface_feed::publish_latent(std::chrono::system_clock::time_point at) {
    // The grid sorts the tenors by length, so the first is the shortest: the swap nearest a
    // caplet's single period, whose state the caps of the curve share.
    const auto& surface = emitter_->surface(0).expiries;
    const auto law = emitter_->law(0).expiries();
    for (std::size_t e = 0; e < latent_points_.size(); ++e)
        latent_points_[e] = {.years = surface[e].years,
                             .theta = surface[e].slice.theta,
                             .rho = surface[e].slice.rho,
                             .psi = surface[e].slice.psi,
                             .law_theta = law[e].slice.theta,
                             .law_rho = law[e].slice.rho,
                             .law_psi = law[e].slice.psi};
    market_.values().publish_latent_surface(
        board_.latent, emitter_->terms().front().years, latent_points_, at);
}

void swaption_vol_surface_feed::attach(const std::string& adapter_id,
                                       const std::string& contributor,
                                       point_targets targets) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->insert_or_assign(adapter_id,
                           sink{.contributor = contributor, .targets = std::move(targets)});
    sinks_ = std::move(next);
}

std::size_t swaption_vol_surface_feed::detach(const std::string& adapter_id) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->erase(adapter_id);
    sinks_ = std::move(next);
    return sinks_->size();
}

}
