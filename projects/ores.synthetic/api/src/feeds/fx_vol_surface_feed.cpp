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
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.analytics.quant/math/fx_pair_market.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.refdata.core/mapping/fx_option_convention_mapping.hpp"
#include "ores.synthetic.api/feeds/generator_outputs.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cctype>
#include <chrono>
#include <cmath>
#include <format>
#include <limits>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::synthetic::feed {

using ores::analytics::quant::math::fx_market;
using ores::analytics::quant::math::fx_quote_convention;
using ores::analytics::quant::math::rng_stream;
using ores::analytics::quant::math::series_key;
using ores::analytics::quant::math::stream_key;
using ores::analytics::quant::service::fx_vol_slice_market;
using ores::analytics::quant::service::fx_vol_tenor_years;
using ores::analytics::quant::service::latent_surface_dynamics;
using ores::analytics::quant::service::tick_context;
using ores::analytics::quant::service::run_market;

namespace {

auto& fx_vol_surface_feed_lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.api.fx_vol_surface_feed");
    return instance;
}

constexpr int days_in_a_year = 365;

/// The emitter a row describes, or the exception a feed cannot start without.
fx_vol_surface_emitter surface_or_throw(const fx_vol_surface_feed_build_input& input,
                                        std::uint64_t run_seed,
                                        const std::string& source_name) {
    auto built = make_fx_vol_surface_emitter(input, run_seed);
    if (!built)
        throw std::invalid_argument("Feed " + source_name + " did not start: " + built.error());
    return std::move(*built);
}

}

std::expected<latent_surface_spec, std::string> fx_vol_latent_surface(
    const fx_vol_surface_feed_build_input& input,
    std::uint64_t run_seed,
    const std::optional<ores::analytics::quant::domain::volatility_state>& underlying_state) {
    if (input.expiries.empty())
        return std::unexpected(std::string("A surface has no expiry."));
    if (!input.contributor_profiles.empty() &&
        input.contributor_profiles.size() != input.contributors.size())
        return std::unexpected(
            std::format("The surface names {} contributor(s) and {} noise profile(s).",
                        input.contributors.size(),
                        input.contributor_profiles.size()));

    // The expiries in year fraction order, because a segment is the gap between two of
    // them and the generator reads them in order.
    std::vector<std::pair<double, const domain::fx_vol_surface_feed_expiry*>> ordered;
    ordered.reserve(input.expiries.size());
    for (const auto& expiry : input.expiries) {
        const auto years = fx_vol_tenor_years(expiry.tenor);
        if (!years)
            return std::unexpected(
                std::format("The tenor '{}' is not a count and a unit.", expiry.tenor));
        ordered.emplace_back(*years, &expiry);
    }
    std::ranges::sort(ordered, [](const auto& a, const auto& b) { return a.first < b.first; });

    const auto& config = input.config;
    latent_surface_spec spec;
    spec.underlying = {input.spot_source_name, config.base_curve_name, config.quote_curve_name};
    spec.correlation = {.underlying_skew = config.spot_skew_correlation,
                        .neighbour = config.segment_correlation};
    auto& start = spec.law;
    auto& dynamics = spec.state;
    dynamics.skew_reversion = config.skew_reversion;
    dynamics.skew_volatility = config.skew_volatility;
    dynamics.curvature_reversion = config.curvature_reversion;
    dynamics.curvature_volatility = config.curvature_volatility;

    double previous_years = 0.0;
    double previous_theta = 0.0;
    for (const auto& [years, expiry] : ordered) {
        if (!(years > previous_years))
            return std::unexpected(
                std::format("Two expiries share the tenor '{}'.", expiry->tenor));
        const double theta = expiry->atm_vol * expiry->atm_vol * years;
        if (!(theta > previous_theta))
            return std::unexpected(std::format(
                "The ATM total variance of {} does not rise from the expiry before it, so its "
                "forward variance would not be positive.",
                expiry->tenor));
        // The row states SSVI's skew and curvature at an exponent of one half, so each slice's psi
        // is eta sqrt(theta).
        start.expiries.push_back({.expiry_id = expiry->tenor,
                                  .years = years,
                                  .slice = {.theta = theta,
                                            .rho = config.start_skew,
                                            .psi = config.start_curvature * std::sqrt(theta)}});
        dynamics.variance_reversion.push_back(expiry->variance_reversion);
        dynamics.variance_volatility.push_back(expiry->variance_volatility);
        previous_years = years;
        previous_theta = theta;
    }
    if (underlying_state) {
        std::vector<ores::analytics::quant::service::latent_surface_expiry> expiries;
        expiries.reserve(start.expiries.size());
        for (const auto& expiry : start.expiries)
            expiries.push_back({.expiry_id = expiry.expiry_id, .years = expiry.years});
        auto law = ores::analytics::quant::service::start_from_law(*underlying_state, expiries);
        if (!law)
            return std::unexpected("The underlying's law gives no start: " + law.error());
        start = std::move(*law);
    }

    // The latent market correlates the shocks, so the surface's own matrix is the identity.
    const auto size = static_cast<Eigen::Index>(ordered.size() + 3);
    dynamics.correlation = Eigen::MatrixXd::Identity(size, size);

    spec.contributors.reserve(input.contributors.size());
    for (const auto& name : input.contributors)
        spec.contributors.push_back(
            {.source_name = name,
             .profile = input.contributor_profiles.empty() ?
                            ores::analytics::quant::service::contributor_noise_profile{} :
                            input.contributor_profiles[spec.contributors.size()],
             .stream = rng_stream(
                 stream_key{.run_seed = run_seed,
                            .series = series_key(std::format("{}/{}", config.source_name, name)),
                            .purpose = ores::analytics::quant::math::draw_purpose::price})});
    if (const auto fits = check_latent_surface(spec); !fits)
        return std::unexpected(fits.error());
    return spec;
}

std::expected<fx_vol_surface_emitter, std::string> make_fx_vol_surface_emitter(
    const fx_vol_surface_feed_build_input& input,
    std::uint64_t run_seed,
    const std::optional<ores::analytics::quant::domain::volatility_state>& underlying_state) {
    if (input.deltas.empty())
        return std::unexpected(std::string("A surface quotes no delta besides ATM."));
    auto spec = fx_vol_latent_surface(input, run_seed, underlying_state);
    if (!spec)
        return std::unexpected(spec.error());

    // The quoting is the pair's: each expiry in the convention its tenor states.
    std::vector<fx_quote_convention> conventions;
    conventions.reserve(spec->law.expiries.size());
    for (const auto& expiry : spec->law.expiries) {
        const auto convention =
            ores::refdata::mapping::parse_tenor_text(expiry.expiry_id)
                .and_then([&](ores::analytics::quant::domain::date_period period) {
                    return ores::refdata::mapping::to_quote_convention(input.convention, period);
                });
        if (!convention)
            return std::unexpected(
                std::format("The convention at {}: {}", expiry.expiry_id, convention.error()));
        conventions.push_back(*convention);
    }
    return fx_vol_surface_emitter::make(
        std::move(*spec), 1.0 / days_in_a_year, std::move(conventions), input.deltas);
}

std::string spot_member_code(std::string_view spot_source_name) {
    return std::string(spot_source_name);
}

std::string curve_member_code(std::string_view curve_source_name) {
    return std::string(curve_source_name);
}

std::string
fx_option_view_name(std::string_view provider_code, std::string_view base, std::string_view quote) {
    auto lower = [](std::string_view s) {
        std::string out(s);
        std::ranges::transform(
            out, out.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        return out;
    };
    return "synthetic." + lower(provider_code) + ".fx.fx_option." + lower(base) + lower(quote);
}

std::expected<fx_vol_market_inputs, std::string>
fx_vol_board_inputs(const ores::analytics::quant::domain::market_board& values,
                    ores::analytics::quant::domain::market_board::member_id base_curve,
                    ores::analytics::quant::domain::market_board::member_id quote_curve,
                    ores::analytics::quant::domain::market_board::member_id spot) {
    // The base currency first, then the quote, then the pair's spot: the order a reader of the
    // run would look in, so the member a stopped curve left behind is the one named.
    const auto base = values.view(base_curve);
    if (!base.published)
        return std::unexpected(std::format("curve:{}", base.code));
    const auto quote = values.view(quote_curve);
    if (!quote.published)
        return std::unexpected(std::format("curve:{}", quote.code));
    const auto level = values.view(spot);
    if (!level.published)
        return std::unexpected(std::format("spot:{}", level.code));
    return fx_vol_market_inputs{.spot = fx_market{.spot = level.spot},
                                .base = base.points,
                                .quote = quote.points,
                                .spot_date = base.spot_date};
}

std::expected<void, std::string>
fx_vol_expiry_markets(const fx_vol_market_inputs& inputs,
                      std::span<const ores::analytics::quant::domain::date_period> periods,
                      const ores::analytics::quant::service::fx_expiry_date_rule& rule,
                      std::vector<ores::analytics::quant::math::fx_market>& out) {
    // A rule with no calendar dates nothing: the arithmetic refuses rather than treat an unread
    // calendar as one closed only at weekends. A surface built that way is named here, because
    // the exception's own message says more about indexes than about the pair.
    if (rule.calendar_count() == 0)
        return std::unexpected(std::string("the pair's expiry date rule names no calendar"));
    out.clear();
    out.reserve(periods.size());
    for (const auto& period : periods) {
        // The date the ladder publishes for this tenor, because both call the same rule.
        const auto value_date = rule.expiry(inputs.spot_date, period);
        auto resolved = ores::analytics::quant::math::pair_market_at(
            inputs.spot.spot, inputs.spot_date, inputs.base, inputs.quote, value_date, {});
        if (!resolved)
            return std::unexpected(resolved.error());
        out.push_back(*resolved);
    }
    return {};
}

fx_vol_surface_feed::fx_vol_surface_feed(
    ores::nats::service::client& nats,
    std::string source_name,
    std::string nats_subject,
    const fx_vol_surface_feed_build_input& input,
    std::uint64_t run_seed,
    run_market& market,
    double sensitivity,
    const ores::analytics::quant::domain::arrival_spec& arrival)
    : expiry_{.periods = {}, .rule = input.expiry_rule, .markets = {}}
    , pending_start_(fx_vol_surface_pending_start{.input = input, .run_seed = run_seed})
    , nats_(nats)
    , source_name_(std::move(source_name))
    , nats_subject_(std::move(nats_subject))
    , emitter_(surface_or_throw(input, run_seed, source_name_))
    , pace_{.arrival = arrival, .sensitivity = sensitivity}
    , market_(market) {

    const auto& base = input.config.base_currency_code;
    const auto& quote = input.config.quote_currency_code;
    // The three values this surface reads, resolved once, off the loop. Each is the feed the
    // config names, under the one function that feed publishes it by, so the two agree.
    {
        auto& values = market_.values();
        using ores::analytics::quant::domain::market_member_kind;
        board_ = {.base_curve = values.member_of(market_member_kind::curve,
                                                 curve_member_code(input.config.base_curve_name)),
                  .quote_curve = values.member_of(market_member_kind::curve,
                                                  curve_member_code(input.config.quote_curve_name)),
                  .spot = values.member_of(market_member_kind::spot,
                                           spot_member_code(input.spot_source_name))};
    }
    // The expiry each market is solved at, in the order the emitter quotes them: the emitter
    // sorted the expiries, so the periods are taken from its order rather than sorted again,
    // which two equal-year tenors could order differently.
    {
        std::map<std::string, ores::analytics::quant::domain::date_period> periods;
        for (const auto& expiry : input.expiries) {
            const auto period = ores::refdata::mapping::parse_tenor_text(expiry.tenor);
            if (!period)
                throw std::invalid_argument("fx_vol_surface_feed: the expiry '" + expiry.tenor +
                                            "' does not read as a tenor");
            periods[expiry.tenor] = *period;
        }
        for (const auto& expiry : emitter_.surface().expiries) {
            const auto found = periods.find(expiry.expiry_id);
            if (found == periods.end())
                throw std::invalid_argument("fx_vol_surface_feed: the emitter quotes an expiry '" +
                                            expiry.expiry_id + "' the row does not carry");
            expiry_.periods.push_back(found->second);
        }
        expiry_.markets.reserve(expiry_.periods.size());
    }
    // The points repeat for every contributor, so one contributor's block names them all.
    for (std::size_t i = 0; i < emitter_.points_per_contributor(); ++i) {
        const auto& point = emitter_.points()[i];
        series_uris_.push_back(fx_vol_point_uri(base, quote, point.expiry_id, point.label));
    }
}

void fx_vol_surface_feed::start() {
    if (handle_)
        return;
    handle_ = market_.loop().add(
        {.series = series_key(source_name_),
         .arrival = pace_.arrival,
         .sensitivity = pace_.sensitivity,
         .name = source_name_,
         .group = "fx",
         .driver_count = static_cast<std::size_t>(emitter_.surface().expiries.size() + 2)},
        [this](const tick_context& context) { return tick(context); });
}

std::expected<void, std::string> fx_vol_surface_feed::start_from_underlying() {
    using ores::analytics::quant::domain::market_member_kind;
    const auto spot = pending_start_->input.spot_source_name;
    const auto& values = market_.values();
    const auto member = values.find(market_member_kind::volatility_state, spot);
    if (!member) {
        ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::info)
            << "Synthetic surface '" << source_name_ << "' keeps its row's start: its spot '"
            << spot << "' states no volatility";
        pending_start_.reset();
        return {};
    }
    const auto state = values.view(*member);
    if (!state.published)
        return std::unexpected(
            std::format("the volatility state of '{}' is not published yet", spot));

    auto restarted = make_fx_vol_surface_emitter(
        pending_start_->input, pending_start_->run_seed, state.volatility);
    pending_start_.reset();
    if (!restarted) {
        ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::warn)
            << "Synthetic surface '" << source_name_
            << "' keeps its row's start: " << restarted.error();
        return {};
    }
    emitter_ = std::move(*restarted);
    board_.volatility = *member;
    const auto& law = emitter_.surface();
    std::string slices;
    for (const auto& expiry : law.expiries)
        slices += std::format(" {}=(atm {:.4f} rho {:.3f} psi {:.4f})",
                              expiry.expiry_id,
                              std::sqrt(expiry.slice.theta / expiry.years),
                              expiry.slice.rho,
                              expiry.slice.psi);
    ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::info)
        << "SYNTHETIC SURFACE START: '" << source_name_ << "' from the law of '" << spot
        << "':" << slices;
    return {};
}

void fx_vol_surface_feed::follow_underlying() {
    if (!board_.volatility)
        return;
    const auto state = market_.values().view(*board_.volatility);
    if (!state.published)
        return;
    if (auto followed = emitter_.follow(state.volatility); !followed) {
        if (followed.error() != status_.follow_refusal)
            ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::warn)
                << "Synthetic surface '" << source_name_
                << "' keeps the law it last followed: " << followed.error();
        status_.follow_refusal = std::move(followed.error());
        return;
    }
    status_.follow_refusal.clear();
    // The surface logged is the one the last tick published: this tick's step comes after.
    const auto& shortest = emitter_.surface().expiries.front();
    const double forecast =
        ores::analytics::quant::service::forecast_variance(state.volatility, shortest.years);
    ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::info)
        << "SYNTHETIC SURFACE FOLLOW: '" << source_name_ << "' spot variance "
        << state.volatility.variance() << " forecast " << shortest.expiry_id << " "
        << std::sqrt(forecast) << " atm " << shortest.expiry_id << " "
        << std::sqrt(shortest.slice.theta / shortest.years) << " rho " << shortest.slice.rho;
}

std::string fx_vol_surface_feed::refuse(std::string reason,
                                        std::chrono::system_clock::time_point at) {
    if (watch_ && watch_->due(source_name_, at))
        watch_->observe(
            {.object = source_name_,
             .kind = std::string(latent_surface_kind),
             .at = at,
             .refusal = reason,
             .stale_after_seconds = latent_stale_after_seconds(pace_.arrival.ticks_per_hour)});
    if (reason != status_.refusal) {
        ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::warn)
            << "Synthetic surface '" << source_name_ << "' publishes nothing: " << reason;
        status_.refusal = reason;
        status_.cleared_after_refusal = true;
        if (journal_)
            journal_->raise(source_name_, "no market: " + reason);
    }
    return "no market: " + reason;
}

bool fx_vol_surface_feed::serves(const sink_map& sinks, const std::string& contributor) {
    return std::ranges::any_of(
        sinks, [&](const auto& entry) { return entry.second.contributor == contributor; });
}

void fx_vol_surface_feed::state_sample(std::chrono::system_clock::time_point at) {
    if (!watch_ || !watch_->due(source_name_, at))
        return;
    // The lowest and the highest an ATM volatility may be: a tenth of a percent and five hundred.
    latent_sample sample{.object = source_name_,
                         .kind = std::string(latent_surface_kind),
                         .at = at,
                         .low = 0.001,
                         .high = 5.0,
                         .stale_after_seconds =
                             latent_stale_after_seconds(pace_.arrival.ticks_per_hour)};
    const auto& surface = emitter_.surface();
    std::vector<std::string> expiry_ids;
    expiry_ids.reserve(surface.expiries.size());
    for (const auto& expiry : surface.expiries)
        expiry_ids.push_back(expiry.expiry_id);
    sample.values = fx_vol_smile_values(expiry_ids, emitter_.deltas(), emitter_.clean());
    const auto underlying = board_.volatility ?
                                std::string(market_.values().view(*board_.volatility).code) :
                                std::string();
    if (auto law = latent_law_of(emitter_, underlying)) {
        sample.law_values = latent_law_values(*law);
        sample.law = std::move(law);
    }
    for (const auto& violation : ores::analytics::quant::service::essvi_violations(surface)) {
        const bool calendar =
            violation.kind == ores::analytics::quant::service::essvi_arbitrage_kind::calendar;
        sample.shape_faults.push_back(
            {.kind = calendar ? "calendar" : "butterfly", .where = violation.expiry_id});
    }
    const auto points = emitter_.points();
    const auto clean = emitter_.clean();
    const auto per_contributor = emitter_.points_per_contributor();
    // A point departs from its clean value by the bias, an outlier, half a quote step and the
    // noise of its profile. Four deviations of the noise bound it: one point in thirty thousand
    // goes farther by chance.
    const std::size_t per_expiry =
        surface.expiries.empty() ? per_contributor : per_contributor / surface.expiries.size();
    std::shared_ptr<const sink_map> sinks;
    {
        const std::lock_guard lock(sinks_mu_);
        sinks = sinks_;
    }
    for (std::size_t c = 0; c < emitter_.contributor_count(); ++c) {
        // A contributor no adapter serves quotes nothing, so it is no view that could deliver.
        const auto& who = emitter_.contributor_name(c);
        if (!serves(*sinks, who))
            continue;
        const auto& profile = emitter_.profile(c);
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
            const double years = surface.expiries[i / per_expiry].years;
            const double noise = profile.noise *
                                 (1.0 + profile.wing_widening * (0.5 - point.delta)) *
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

std::string fx_vol_surface_feed::tick(const tick_context& context) {
    // The normals come from the market, one for each forward variance and one for each driver.
    // A surface the market does not drive publishes nothing: its block was never in the market
    // the run built, and stepping it on nothing would move it on noise nobody chose.
    const auto wanted = static_cast<std::size_t>(emitter_.surface().expiries.size() + 2);
    if (context.drivers.size() != wanted)
        return refuse(std::format("{} of {} driver(s)", context.drivers.size(), wanted),
                      context.observed_at);
    // The market of each expiry, from the three values this surface reads: the pair's spot
    // and its two currencies' curves. A curve moves when its feed ticks, so a strike moves
    // with it and no restart is needed.
    const auto inputs =
        fx_vol_board_inputs(market_.values(), board_.base_curve, board_.quote_curve, board_.spot);
    if (!inputs)
        return refuse(inputs.error(), context.observed_at);
    if (const auto built =
            fx_vol_expiry_markets(*inputs, expiry_.periods, expiry_.rule, expiry_.markets);
        !built)
        return refuse(built.error(), context.observed_at);
    if (pending_start_)
        if (auto started = start_from_underlying(); !started)
            return refuse(std::move(started.error()), context.observed_at);
    follow_underlying();
    if (!status_.refusal.empty()) {
        ORES_LOG_SEV(fx_vol_surface_feed_lg(), ores::logging::info)
            << "Synthetic surface '" << source_name_ << "' publishes again";
        status_.refusal.clear();
    }
    // The first tick that publishes clears too: a surface built again after a halt starts with no
    // refusal of its own, and the diagnostic an earlier build raised would otherwise stay.
    if (journal_ && (!status_.published_once || status_.cleared_after_refusal)) {
        journal_->clear(source_name_);
        status_.published_once = true;
        status_.cleared_after_refusal = false;
    }
    const auto points = emitter_.step(context.drivers, expiry_.markets);
    const auto& codec = ores::nats::default_wire_codec();
    const auto now = context.observed_at;
    std::size_t sent = 0;
    const auto per_contributor = emitter_.points_per_contributor();
    std::shared_ptr<const sink_map> sinks;
    {
        const std::lock_guard lock(sinks_mu_);
        sinks = sinks_;
    }
    for (std::size_t c = 0; c < emitter_.contributor_count(); ++c) {
        const auto& who = emitter_.contributor_name(c);
        // A contributor no adapter serves, such as the clean one no tenant subscribes to, quotes
        // nothing: the store names a feed for a vendor's adapter and none for a contributor, so
        // a tick under the contributor's own name would be made and then dropped.
        if (!serves(*sinks, who))
            continue;
        for (std::size_t i = 0; i < per_contributor; ++i) {
            const auto& point = points[c * per_contributor + i];
            if (!point.value)
                continue;
            // Each adapter that serves this contributor gets the point under the vendor's id, as
            // an adapter of a live vendor sends it; the service finds the parties from the id.
            const auto key = std::pair{emitter_.points()[i].expiry_id, emitter_.points()[i].label};
            for (const auto& [adapter, sink] : *sinks) {
                if (sink.contributor != who)
                    continue;
                const auto target = sink.targets.find(key);
                if (target == sink.targets.end())
                    continue;
                ores::marketdata::messaging::adapter_tick tick;
                tick.id_scheme = target->second.id.id_scheme;
                tick.external_id = target->second.id.external_id;
                tick.field = target->second.id.field;
                tick.value = std::format("{}", *point.value);
                tick.vendor_time = now;
                tick.sequence = published_.load(std::memory_order_relaxed) + sent;
                nats_.publish(target->second.subject, codec.encode(tick));
                ++sent;
            }
        }
    }
    published_.fetch_add(sent, std::memory_order_relaxed);
    state_sample(now);
    return std::format("{} point(s)", sent);
}

void fx_vol_surface_feed::attach(const std::string& adapter_id,
                                 const std::string& contributor,
                                 point_targets targets) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->insert_or_assign(adapter_id,
                           sink{.contributor = contributor, .targets = std::move(targets)});
    sinks_ = std::move(next);
}

std::size_t fx_vol_surface_feed::detach(const std::string& adapter_id) {
    const std::lock_guard lock(sinks_mu_);
    auto next = std::make_shared<sink_map>(*sinks_);
    next->erase(adapter_id);
    sinks_ = std::move(next);
    return sinks_->size();
}

void fx_vol_surface_feed::stop() {
    if (handle_) {
        market_.loop().remove(*handle_);
        handle_.reset();
    }
}

}
