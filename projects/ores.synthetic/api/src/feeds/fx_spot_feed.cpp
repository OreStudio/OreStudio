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
#include "ores.synthetic.api/feeds/fx_spot_feed.hpp"
#include "ores.analytics.quant/domain/process_parameter_validation.hpp"
#include "ores.analytics.quant/service/process_factory.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/domain/tick_subjects.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/ir_curve_feed.hpp"
#include "ores.synthetic.api/feeds/producer_subject.hpp"
#include "ores.synthetic.api/feeds/variance_calibration.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <charconv>
#include <chrono>
#include <cmath>
#include <expected>
#include <format>
#include <optional>
#include <stdexcept>

namespace ores::synthetic::feed {

using namespace ores::logging;

namespace {

auto& lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.api.fx_spot_feed");
    return instance;
}

std::optional<double> number_of(const std::string& text) {
    double out = 0.0;
    const auto [end, ec] = std::from_chars(text.data(), text.data() + text.size(), out);
    if (ec != std::errc{} || end != text.data() + text.size() || !std::isfinite(out) || out <= 0.0)
        return std::nullopt;
    return out;
}

/// The date a fixing item's policy reads on or before, or why the policy cannot be read.
std::expected<std::chrono::year_month_day, std::string>
policy_date(const std::string& policy, const ores::marketdata::domain::market_clock* clock) {
    using namespace std::chrono;
    if (policy == "latest_on_or_before_clock")
        return year_month_day(clock ? clock->today() :
                                      ores::marketdata::domain::system_market_clock{}.today());
    constexpr std::string_view exact = "exact:";
    if (policy.starts_with(exact)) {
        const auto text = policy.substr(exact.size());
        int y = 0;
        unsigned m = 0, d = 0;
        if (text.size() == 10 &&
            std::from_chars(text.data(), text.data() + 4, y).ec == std::errc{} &&
            std::from_chars(text.data() + 5, text.data() + 7, m).ec == std::errc{} &&
            std::from_chars(text.data() + 8, text.data() + 10, d).ec == std::errc{}) {
            const year_month_day date{year{y}, month{m}, day{d}};
            if (date.ok())
                return date;
        }
    }
    return std::unexpected("policy '" + policy +
                           "' is not latest_on_or_before_clock or exact:<date>");
}

resolved_start
resolve_fx_start_from(ores::nats::service::nats_client& auth_nats,
                      const ores::synthetic::domain::fx_spot_generation_config& cfg,
                      const std::vector<ores::synthetic::domain::gmm_component>& components,
                      std::vector<ores::synthetic::domain::fx_spot_fixing_item> items,
                      const calibration_policy& policy,
                      const ores::marketdata::domain::market_clock* clock,
                      const series_listing* listed) {
    resolved_start out;
    out.level = cfg.gmm_initial_price;

    auto delegated = auth_nats.with_delegation({});
    ores::marketdata::client::market_data_client md(delegated);

    // A config that names no items is calibrated from its class policy: every series that
    // covers the pair from a provider the policy keeps becomes an item, in the policy's order.
    if (items.empty() && cfg.price_source == "fixing") {
        const auto series = listed != nullptr ? *listed : md.list_series();
        if (!series) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "Feed " << cfg.source_name
                << " could not read the series that cover its pair: " << series.error();
            out.source.note = "The series that cover the pair could not be read: " + series.error();
            out.refused = policy.fallback_code == "refuse";
            return out;
        }
        std::vector<calibration_candidate> candidates;
        candidates.reserve(series->size());
        for (const auto& s : *series) {
            const auto pair = pair_of_item(s.oresmd_uri);
            if (!pair)
                continue;
            candidates.push_back({.item = s.oresmd_uri,
                                  .provider_code = s.provider_code,
                                  .base_currency = pair->first,
                                  .quote_currency = pair->second});
        }
        items = derive_fixing_items(
            policy, cfg.base_currency_code, cfg.quote_currency_code, candidates);
    }

    std::ranges::sort(items, {}, &ores::synthetic::domain::fx_spot_fixing_item::rank);
    std::vector<std::string> skipped;
    for (std::size_t index = 0; index < items.size(); ++index) {
        const auto& item = items[index];
        const auto orientation =
            orientation_of(item.item, cfg.base_currency_code, cfg.quote_currency_code);
        const bool item_inverted = orientation && *orientation == item_orientation::inverted;
        const auto skip = [&](const std::string& reason) {
            skipped.push_back(item.item + ": " + reason);
            out.candidates.push_back({.item = item.item,
                                      .provider_code = item.provider_code,
                                      .inverted = item_inverted,
                                      .rank = item.rank,
                                      .state = candidate_state::skipped,
                                      .reason = reason});
        };
        if (!orientation) {
            skip(orientation.error());
            continue;
        }
        const auto date = policy_date(item.policy, clock);
        if (!date) {
            skip(date.error());
            continue;
        }
        // The feed reads fixings for the party that owns its config: a fixing is entitled by
        // party, and the service that starts the feed holds no party of its own.
        const auto party_id = boost::uuids::to_string(cfg.party_id);
        const auto latest = md.get_fixing({.item = item.item,
                                           .provider_code = item.provider_code,
                                           .party_id = party_id,
                                           .on_or_before = *date});
        if (!latest) {
            skip(latest.error());
            continue;
        }
        // An exact policy names one date; the latest fixing on or before it is that date's or
        // none.
        const bool exact = item.policy != "latest_on_or_before_clock";
        if (!latest->fixing_date || (exact && *latest->fixing_date != *date)) {
            skip("no fixing on or before " + ores::platform::time::datetime::to_iso8601_date(
                                                 std::chrono::year_month_day{*date}));
            continue;
        }
        const auto value = number_of(latest->value);
        if (!value) {
            skip("the fixing '" + latest->value + "' is not a price");
            continue;
        }
        // The record keeps the publisher's value exactly; a spelling the decimal type cannot
        // hold is refused rather than rounded.
        const auto published = ores::utility::decimal::decimal::from_string(latest->value);
        if (!published) {
            skip("the fixing '" + latest->value + "' is not an exact decimal");
            continue;
        }

        auto& s = out.source;
        s.from_fixing = true;
        s.item = item.item;
        s.provider_code = latest->provider_code;
        s.vendor_id = latest->vendor_id;
        s.value = *published;
        s.inverted = *orientation == item_orientation::inverted;
        s.fixing_date = latest->fixing_date;
        s.received_at = latest->received_at;
        out.level = s.inverted ? 1.0 / *value : *value;
        s.window_days = item.window_days;
        out.candidates.push_back({.item = item.item,
                                  .provider_code = item.provider_code,
                                  .inverted = s.inverted,
                                  .rank = item.rank,
                                  .state = candidate_state::chosen,
                                  .reason = "the first candidate with a fixing"});
        for (std::size_t later = index + 1; later < items.size(); ++later) {
            const auto later_orientation =
                orientation_of(items[later].item, cfg.base_currency_code, cfg.quote_currency_code);
            out.candidates.push_back(
                {.item = items[later].item,
                 .provider_code = items[later].provider_code,
                 .inverted = later_orientation && *later_orientation == item_orientation::inverted,
                 .rank = items[later].rank,
                 .state = candidate_state::not_reached,
                 .reason = "a candidate ranked higher was chosen"});
        }
        // The read is on or before the date, so a fixing is never younger than it.
        s.age_days = std::max(0,
                              static_cast<int>((std::chrono::sys_days(*date) -
                                                std::chrono::sys_days(*latest->fixing_date))
                                                   .count()));

        // The other providers' fixings of the pair, read on the same date and turned to the
        // feed's orientation. Each provider is compared once, through its first candidate. They
        // describe the start; a missing one never blocks it.
        for (const auto& other : items) {
            if (other.provider_code == latest->provider_code ||
                std::ranges::any_of(s.dispersion, [&](const auto& d) {
                    return d.provider_code == other.provider_code;
                }))
                continue;
            const auto other_orientation =
                orientation_of(other.item, cfg.base_currency_code, cfg.quote_currency_code);
            if (!other_orientation)
                continue;
            const auto fixing = md.get_fixing({.item = other.item,
                                               .provider_code = other.provider_code,
                                               .party_id = party_id,
                                               .on_or_before = *date});
            if (!fixing)
                continue;
            const auto other_value = number_of(fixing->value);
            if (!other_value || *other_value <= 0.0)
                continue;
            const double other_level = *other_orientation == item_orientation::inverted ?
                                           1.0 / *other_value :
                                           *other_value;
            s.dispersion.push_back({.provider_code = other.provider_code,
                                    .item = other.item,
                                    .basis_points = basis_points_from(out.level, other_level)});
        }

        const auto window = md.get_fixing_window({.item = item.item,
                                                  .provider_code = item.provider_code,
                                                  .party_id = party_id,
                                                  .to = *latest->fixing_date,
                                                  .days = item.window_days});
        if (!window) {
            s.note = "The volatility was not measured: " + window.error();
            return out;
        }
        std::vector<double> values;
        for (const auto& v : window->values)
            if (const auto n = number_of(v))
                values.push_back(*n);
        s.used = window->used;
        const auto spread = business_day_log_return_spread(values);
        if (!spread) {
            s.note = "The window holds too few fixings to measure a volatility.";
            return out;
        }
        s.hourly_spread = hourly_spread_of(*spread);
        if (const auto m = measure_window(values, s.inverted)) {
            s.daily_spread = m->daily_spread;
            s.annual_drift = m->annual_drift;
            s.min_return = m->min_return;
            s.max_return = m->max_return;
            s.jumps = m->jumps;
        }
        std::vector<mixture_component> mixture;
        for (const auto& c : components)
            mixture.push_back({.mean = c.mean, .stdev = c.stdev, .weight = c.weight});
        const auto scaled = scaled_stdevs(mixture, *s.hourly_spread, cfg.ticks_per_hour);
        if (!scaled) {
            s.note = "The configured mixture was kept: " + scaled.error();
            return out;
        }
        out.stdevs = *scaled;
        return out;
    }
    out.source.note = items.empty() ? "The config names no fixing item, and no series covers its "
                                      "pair, so there is nothing to measure." :
                                      "No item has a fixing, so there is nothing to measure";
    for (const auto& reason : skipped)
        out.source.note += "; " + reason;
    out.refused = policy.fallback_code == "refuse";
    if (out.refused)
        out.source.note += "; the class policy refuses to start without a fixing.";
    return out;
}

} // namespace

ORES_SYNTHETIC_API_EXPORT resolved_start
resolve_fx_start(ores::nats::service::nats_client& auth_nats,
                 const ores::synthetic::domain::fx_spot_generation_config& cfg,
                 const std::vector<ores::synthetic::domain::gmm_component>& components,
                 std::vector<ores::synthetic::domain::fx_spot_fixing_item> items,
                 const calibration_policy& policy,
                 const ores::marketdata::domain::market_clock* clock) {
    return resolve_fx_start_from(
        auth_nats, cfg, components, std::move(items), policy, clock, nullptr);
}

ORES_SYNTHETIC_API_EXPORT resolved_start
resolve_fx_start(ores::nats::service::nats_client& auth_nats,
                 const ores::synthetic::domain::fx_spot_generation_config& cfg,
                 const std::vector<ores::synthetic::domain::gmm_component>& components,
                 std::vector<ores::synthetic::domain::fx_spot_fixing_item> items,
                 const calibration_policy& policy,
                 const ores::marketdata::domain::market_clock* clock,
                 const series_listing& series) {
    return resolve_fx_start_from(
        auth_nats, cfg, components, std::move(items), policy, clock, &series);
}

ORES_SYNTHETIC_API_EXPORT std::shared_ptr<fx_spot_feed>
make_fx_spot_feed(ores::nats::service::client& nats,
                  ores::nats::service::nats_client& auth_nats,
                  const ores::synthetic::domain::fx_spot_generation_config& cfg,
                  const std::vector<ores::synthetic::domain::gmm_component>& components,
                  const std::vector<ores::synthetic::domain::fx_spot_fixing_item>& fixing_items,
                  const calibration_policy& policy,
                  const std::optional<ores::synthetic::domain::variance_calibration>& variance,
                  ores::analytics::quant::service::run_market& market,
                  std::optional<adapter_target> adapter,
                  const ores::marketdata::domain::market_clock* clock) {
    // The config states the pair twice, as two currencies and as a URI. They must agree.
    const auto expected =
        "oresmd://fx/" + cfg.base_currency_code +
        "?type=quote&instrument=fx_spot&quote=rate&ccy=" + cfg.quote_currency_code;
    if (cfg.oresmd_uri != expected)
        throw std::invalid_argument("make_fx_spot_feed: config '" + cfg.oresmd_uri +
                                    "' is not the quote of the pair " + cfg.base_currency_code +
                                    "/" + cfg.quote_currency_code + ": expected '" + expected +
                                    "'.");
    if (components.empty())
        throw std::invalid_argument("make_fx_spot_feed: config '" + cfg.oresmd_uri +
                                    "' has no GMM components.");

    std::vector<double> means, stdevs, weights;
    means.reserve(components.size());
    stdevs.reserve(components.size());
    weights.reserve(components.size());
    for (const auto& c : components) {
        means.push_back(c.mean);
        stdevs.push_back(c.stdev);
        weights.push_back(c.weight);
    }

    // "fixing" starts from the first ranked item with a fixing and sizes the mixture to its
    // spread; "fixed" uses the stored value as-is. A fixed feed's start says it kept its level,
    // so it reads as a run that took no published value rather than as one that started nowhere.
    ores::marketdata::domain::feed_start start;
    double initial_price = cfg.gmm_initial_price;
    if (cfg.price_source == "fixing") {
        auto resolved = resolve_fx_start(auth_nats, cfg, components, fixing_items, policy, clock);
        start = std::move(resolved.source);
        if (resolved.refused)
            throw std::runtime_error("Feed " + cfg.source_name +
                                     " did not start: " + resolved.source.note);
        initial_price = resolved.level;
        if (resolved.stdevs)
            stdevs = std::move(*resolved.stdevs);
        ORES_LOG_SEV(lg(), info) << "Feed " << cfg.source_name << " starts at " << initial_price
                                 << (start.from_fixing ?
                                         " from " + start.item + " (" + start.provider_code + ")" +
                                             (start.inverted ? ", inverted" : "") :
                                         std::string(", its fixed level"))
                                 << (start.note.empty() ? "" : ". " + start.note);
    }
    // A run that took no fixing records the level it kept, so its start states the level the run
    // began at even after a later calibration moves the config's level. The config holds the level
    // as a double, so its shortest spelling is what is recorded.
    if (!start.from_fixing) {
        if (const auto kept = ores::utility::decimal::decimal::from_double(initial_price))
            start.value = *kept;
        else
            ORES_LOG_SEV(lg(), warn)
                << "Feed " << cfg.source_name << " records no start level: " << kept.error();
    }

    std::unique_ptr<ores::analytics::quant::domain::i_stochastic_process> process;
    if (cfg.variance_model == "gjr_garch") {
        const auto calibrated = calibrated_variance(cfg, variance, components);
        // A configuration fault the caller must see: the config names a calibration that is not
        // approved, so the reason goes back to the person who started the feed.
        if (!calibrated)
            throw std::invalid_argument("Feed " + cfg.source_name +
                                        " did not start: " + calibrated.error() + ".");
        const auto& choice = *calibrated;
        start.variance = choice.record;
        ORES_LOG_SEV(lg(), info) << "Feed " << cfg.source_name
                                 << " carries a GJR-GARCH variance from calibration "
                                 << choice.record.calibration_id << " version "
                                 << choice.record.calibration_version << ", persistence "
                                 << choice.record.persistence
                                 << (choice.long_run ?
                                         ", around a long-run level of persistence " +
                                             std::to_string(choice.long_run->persistence) :
                                         std::string(", one component"));
        process = ores::analytics::quant::service::process_factory::make_gjr_garch_process(
            cfg.process_type,
            std::move(means),
            std::move(stdevs),
            std::move(weights),
            initial_price,
            price_stream_for(market.loop().run_seed(), cfg.source_name),
            choice.shape,
            cfg.ticks_per_hour * hours_per_market_day,
            choice.record.initial_ratio,
            choice.long_run,
            choice.record.initial_level_ratio.value_or(1.0));
    } else {
        process = ores::analytics::quant::service::process_factory::make_process(
            cfg.process_type,
            std::move(means),
            std::move(stdevs),
            std::move(weights),
            initial_price,
            price_stream_for(market.loop().run_seed(), cfg.source_name));
    }

    const auto arrival = to_arrival_spec(cfg);
    const auto compatibility = ores::analytics::quant::domain::validate_step_compatibility(
        arrival.mode, process->supports_variable_step());
    if (!compatibility.valid)
        throw std::invalid_argument("make_fx_spot_feed: " + compatibility.message);

    auto feed = std::make_shared<fx_spot_feed>(nats,
                                               cfg.oresmd_uri,
                                               cfg.source_name,
                                               producer_subject(cfg.source_name),
                                               std::move(process),
                                               arrival,
                                               market,
                                               cfg.sensitivity,
                                               std::move(adapter),
                                               spot_member_code(cfg.source_name));
    feed->record_start_source(std::move(start));
    return feed;
}

fx_spot_feed::fx_spot_feed(
    ores::nats::service::client& nats,
    std::string quote_uri,
    std::string source_name,
    std::string nats_subject,
    std::unique_ptr<ores::analytics::quant::domain::i_stochastic_process> process,
    const ores::analytics::quant::domain::arrival_spec& arrival,
    ores::analytics::quant::service::run_market& market,
    double sensitivity,
    std::optional<adapter_target> adapter,
    std::string pair_code)
    : nats_(nats)
    , quote_uri_(std::move(quote_uri))
    , source_name_(std::move(source_name))
    , process_(std::move(process))
    , arrival_(arrival)
    , market_(market)
    , sensitivity_(sensitivity)
    , ticks_per_second_(arrival.ticks_per_hour / 3600.0)
    , nats_subject_(std::move(nats_subject))
    , adapter_(std::move(adapter)) {

    if (!std::isfinite(sensitivity_) || sensitivity_ <= 0.0)
        throw std::invalid_argument(
            "fx_spot_feed: sensitivity must be finite and strictly positive");
    if (!process_)
        throw std::invalid_argument("fx_spot_feed: process must not be null");
    // The run's board holds this pair's spot, so a surface on the pair can quote against the
    // same spot this feed moves. The member is taken once, here, so a tick writes by index.
    if (!pair_code.empty())
        board_.spot = market_.values().member_of(
            ores::analytics::quant::domain::market_member_kind::spot, std::move(pair_code));

    // A surface struck against this feed starts from and follows the volatility state of its
    // process, so the board holds it under the feed's own name.
    if (process_->physical_volatility())
        board_.volatility = market_.values().member_of(
            ores::analytics::quant::domain::market_member_kind::volatility_state, source_name_);
    // The scheduler builds the law when the feed starts, so a spec it would refuse is refused
    // here, when the feed is built.
    const auto arrival_check = ores::analytics::quant::domain::validate_arrival_process_parameters(
        arrival_.mode, arrival_.ticks_per_hour, arrival_.branching_ratio, arrival_.decay);
    if (!arrival_check.valid)
        throw std::invalid_argument("fx_spot_feed: " + arrival_check.message);
    namespace datum = ores::marketdata::datum;
    const auto read = datum::oresmd_uri_codec::read(quote_uri_);
    if (!read)
        throw std::invalid_argument("fx_spot_feed: '" + quote_uri_ +
                                    "' names no datum: " + read.error());
    if (read->type() != datum::instrument_type::fx_spot || read->is_series())
        throw std::invalid_argument("fx_spot_feed: '" + quote_uri_ + "' is not an fx_spot quote.");
    quote_uri_ = datum::oresmd_uri_codec::write(*read).value();
    series_uris_ = {datum::oresmd_uri_codec::write(datum::series_of(*read)).value()};
}

const std::string& fx_spot_feed::source_name() const {
    return source_name_;
}

const std::vector<std::string>& fx_spot_feed::series_uris() const {
    return series_uris_;
}

const std::string& fx_spot_feed::role() const {
    static const std::string empty;
    return empty;
}

void fx_spot_feed::start() {
    handle_ =
        market_.loop().add({.series = ores::analytics::quant::math::series_key(source_name_),
                            .arrival = arrival_,
                            .sensitivity = sensitivity_,
                            .name = source_name_,
                            .group = "fx"},
                           [this](const ores::analytics::quant::service::tick_context& context) {
                               return tick(context);
                           });
}

std::string fx_spot_feed::tick(const ores::analytics::quant::service::tick_context& context) {
    const auto n = published_.fetch_add(1, std::memory_order_relaxed) + 1;

    // Simulated time, not wall time: the run's market speed says how many simulated seconds a
    // unit of market time spans, so the feed's rate decides how often it looks and not how fast
    // its world runs, and a busy market brings ticks sooner without moving the price further. An
    // unusable gap still publishes a tick, so it advances the process by one nominal tick.
    const auto elapsed_ticks =
        context.simulated_seconds > 0.0 ? context.simulated_seconds * ticks_per_second_ : 1.0;
    process_->set_tail_tilt(context.tail_tilt);
    /*
     * A series the market drives takes the standard normal the market drew, so its price moves
     * with the spot factor its surfaces load on. A series it does not drive draws as it always
     * did, which is why an empty driver list matters: a zero would be a draw the feed could not
     * tell from a real one. One normal is one nominal tick, so a step over a longer span keeps
     * the process's own draw rather than pretending the span was one tick.
     */
    constexpr double one_tick_tolerance = 1e-9;
    const bool driven = !context.drivers.empty() && process_->supports_external_normal() &&
                        std::abs(elapsed_ticks - 1.0) <= one_tick_tolerance;
    const auto price =
        driven ? process_->next_with_normal(context.driver()) : process_->next(elapsed_ticks);
    const auto value = std::format("{}", price);
    if (n == 1 || n % 100 == 0) {
        ORES_LOG_SEV(lg(), ores::logging::info)
            << "SYNTHETIC PUBLISH: subject='" << published_subject() << "' oresmd_uri='"
            << quote_uri_ << "' count=" << n << " value=" << value;
    }
    const auto now = context.observed_at;
    if (board_.spot)
        market_.values().publish_spot(*board_.spot, price, now);
    if (board_.volatility)
        if (const auto state = process_->physical_volatility())
            market_.values().publish_volatility_state(*board_.volatility, *state, now);
    // A spot is a positive number, and no pair trades above ten million.
    if (watch_ && watch_->due(source_name(), now))
        watch_->observe(
            {.object = source_name(),
             .kind = std::string(latent_spot_kind),
             .at = now,
             .values = {{.label = "spot", .value = price}},
             .low = 1.0e-9,
             .high = 1.0e7,
             .stale_after_seconds = latent_stale_after_seconds(arrival_.ticks_per_hour)});

    const auto& codec = ores::nats::default_wire_codec();
    // A quote is perishable, so it goes out on core NATS without a wait for an
    // acknowledgement. A producer that waits limits its own rate to the round
    // trip of the broker.
    if (adapter_) {
        ores::marketdata::messaging::adapter_tick tick;
        tick.id_scheme = adapter_->id.id_scheme;
        tick.external_id = adapter_->id.external_id;
        tick.field = adapter_->id.field;
        tick.value = value;
        tick.vendor_time = now;
        tick.sequence = published_.load(std::memory_order_relaxed);
        const auto plan = adapter_->faults ? adapter_->faults->get() : fault_plan{};
        for (const auto& out : faulted_ticks(plan, tick, previous_tick_))
            nats_.publish(adapter_->subject, codec.encode(out));
        return value;
    }
    ores::marketdata::messaging::market_tick tick;
    tick.oresmd_uri = quote_uri_;
    tick.value = value;
    tick.observation_time = now;
    tick.source = source_name_;
    nats_.publish(nats_subject_, codec.encode(tick));
    return value;
}

std::vector<std::string> fx_spot_feed::vendor_watch_subjects() const {
    if (!adapter_)
        return {};
    return ores::marketdata::domain::provider_series_watch_subjects(adapter_->provider_code,
                                                                    series_uris_);
}

void fx_spot_feed::stop() {
    if (handle_) {
        market_.loop().remove(*handle_);
        handle_.reset();
    }
}

}
