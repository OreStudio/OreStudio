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
#include "ores.marketdata.core/service/ore_export_service.hpp"
#include "ores.marketdata.api/datum/ore_index_codec.hpp"
#include "ores.marketdata.api/datum/ore_key_codec.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_publish_repository.hpp"
#include "ores.marketdata.core/repository/ir_vol_surface_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_fixing_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/service/fixing_fallback.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.ore.core/market/market_data_serializer.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <expected>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <sstream>
#include <stdexcept>
#include <string>
#include <tuple>
#include <vector>

namespace ores::marketdata::service {

using namespace ores::logging;

namespace {

/**
 * @brief One stored observation as the serializer's input, its key written from
 * the datum URI the row stores.
 *
 * The row holds one identity, so the key is that identity's canonical ORE
 * spelling; a row whose URI does not read is a data-integrity error and names
 * itself.
 */
ores::ore::market::market_datum to_datum(const domain::market_observation& o,
                                         const std::optional<std::chrono::year_month_day>& date) {
    const auto fail = [&](const std::string& why) {
        return std::runtime_error("market data export: observation " +
                                  boost::uuids::to_string(o.id) + " has no ORE key: " + why);
    };
    const auto datum = datum::oresmd_uri_codec::read(o.oresmd_uri);
    if (!datum)
        throw fail(datum.error());
    const auto key = datum::ore_key_codec::write(*datum);
    if (!key)
        throw fail(key.error());
    ores::ore::market::market_datum d;
    d.date = date ? *date :
                    std::chrono::year_month_day{
                        std::chrono::floor<std::chrono::days>(o.observation_datetime)};
    d.value = o.value;
    d.key = *key;
    return d;
}

/**
 * @brief The ORE quote a point of a published surface is written as: an FX option volatility at
 * the point's expiry, its strike a delta label, such as 25P for DEL/Spot/Put/25, or ATM.
 *
 * ORE reads a surface from quotes and from the volatility configuration that names their deltas,
 * so the delta type of the point's strike belongs to that configuration and not to the quote.
 */
std::expected<datum::market_datum, std::string>
fx_option_quote_of(const datum::market_datum& point) {
    const auto* unit = point.get<datum::field::unit_ccy>();
    const auto* ccy = point.get<datum::field::ccy>();
    const auto* expiry = point.get<datum::field::expiry>();
    const auto* strike = point.get<datum::field::strike>();
    if (!unit || !ccy || !expiry || !strike)
        return std::unexpected(std::string("the surface point names no pair, expiry or strike"));
    std::string label;
    if (std::holds_alternative<datum::atm_strike>(strike->which())) {
        label = "ATM";
    } else if (const auto* delta = std::get_if<datum::delta_strike>(&strike->which())) {
        if (delta->option_type != "Call" && delta->option_type != "Put")
            return std::unexpected("the strike " + strike->text() +
                                   " names neither a call nor a put");
        label = delta->delta.text() + (delta->option_type == "Call" ? "C" : "P");
    } else {
        return std::unexpected("the strike " + strike->text() + " is neither ATM nor a delta");
    }
    return datum::oresmd_uri_codec::read("oresmd://fx/" + datum::text_of(datum::value(*unit)) +
                                         "?type=quote&instrument=fx_option&quote=rate_lnvol&ccy=" +
                                         datum::text_of(datum::value(*ccy)) +
                                         "&expiry=" + expiry->text() + "&strike_label=" + label);
}

/// The part of a key up to its fourth slash, which for an FX option quote is its pair, such as
/// FX_OPTION/RATE_LNVOL/EUR/USD/. A key with fewer slashes has no pair and gives nothing.
std::string pair_prefix_of(const std::string& key) {
    int slashes = 0;
    for (std::size_t i = 0; i < key.size(); ++i)
        if (key[i] == '/' && ++slashes == 4)
            return key.substr(0, i + 1);
    return {};
}

/**
 * @brief One stored fixing as the serializer's input, under the index name its
 * series' URI writes.
 */
ores::ore::market::fixing to_fixing(const std::string& index_name, const domain::market_fixing& f) {
    ores::ore::market::fixing r;
    r.date = f.fixing_date;
    r.index_name = index_name;
    r.value = f.value;
    return r;
}

}

ore_export_service::ore_export_service(const context& ctx)
    : ctx_(ctx) {}

namespace {

/**
 * @brief The ORE index a fixing series writes, or nothing for a quote series.
 */
std::optional<std::string> fixing_index(const std::string& uri) {
    if (datum::oresmd_uri_codec::read(uri))
        return std::nullopt;
    const auto index = datum::oresmd_uri_codec::read_index(uri);
    if (!index)
        return std::nullopt;
    return datum::ore_index_codec::write(*index);
}

/**
 * @brief Whether @p uri names a quote an interest-rate curve is bootstrapped from.
 *
 * A run's requirements name the curves it prices on, and the engine builds those
 * curves from quotes rather than from the curve's own identity: a trade that
 * names Yield/GBP/GBP1D carries no swap rate, so the quotes are the run's need
 * without being any trade's address. They travel with every run for that reason.
 */
bool is_curve_input(const std::string& uri) {
    const auto datum = datum::oresmd_uri_codec::read(uri);
    if (!datum)
        return false;
    const auto instrument = datum->type();
    return instrument == datum::instrument_type::ir_swap ||
           instrument == datum::instrument_type::discount;
}

/**
 * @brief Whether @p uri names a conversion an FX trade prices through.
 *
 * An FX trade names a pair and not an address: its instruments hold the
 * currencies it buys and sells, and no column of theirs holds the spot the pair
 * converts at. So no FX trade states its own spot, and the market would carry
 * none however many the party holds. The spots travel with every run for that
 * reason, as the curve quotes do. A volatility surface travels with them
 * because the option's curve is built from the surface the party publishes and
 * from nothing a trade names either.
 */
bool is_fx_market_input(const std::string& uri) {
    const auto datum = datum::oresmd_uri_codec::read(uri);
    if (!datum)
        return false;
    const auto instrument = datum->type();
    return instrument == datum::instrument_type::fx_spot ||
           instrument == datum::instrument_type::fx_vol_surface;
}

/**
 * @brief Whether @p s is a published interest rate surface: the output series of a blueprint, a
 * swaption surface or a cap and floor surface.
 *
 * A swaption or a cap names its index and not a surface, as an FX option names its pair, so the
 * surface travels with every run for the reason the FX surfaces do. Another series of the same
 * instrument, observed or derived from a history, holds quotes no one published, and a trade's
 * requirement decides it.
 */
bool is_ir_vol_surface(const domain::market_series& s) {
    return s.derivation_kind == "IR_VOL_SURFACE_CALIBRATION";
}

}

std::string measure_lines(const std::vector<const domain::market_series*>& series) {
    if (series.empty())
        return {};
    std::vector<std::tuple<std::string, std::string, std::string>> rows;
    rows.reserve(series.size());
    for (const auto* s : series)
        rows.emplace_back(s->oresmd_uri, s->provider_code, s->probability_measure);
    std::ranges::sort(rows);
    std::string text = "# ORE reads no measure. The measure each series below states:\n";
    for (const auto& [uri, provider, measure] : rows)
        text += "# " + measure + "\t" + provider + "\t" + uri + "\n";
    return text;
}

std::vector<const domain::market_series*>
series_to_export(const std::vector<domain::market_series>& series,
                 const utility::uuid::tenant_id& tenant,
                 const std::optional<boost::uuids::uuid>& party,
                 const std::optional<std::set<std::string>>& requirement_uris) {
    // A run that names its requirements writes only the series that answer them. The
    // narrowing is applied to every candidate, so the choice between the party's own fixing
    // series and the world's is made over the required ones alone. The quotes a curve is
    // built from are an answer to a need no trade states, so they are always carried.
    const auto wanted = [&requirement_uris](const domain::market_series& s) {
        return !requirement_uris || requirement_uris->contains(s.oresmd_uri) ||
               is_curve_input(s.oresmd_uri) || is_fx_market_input(s.oresmd_uri) ||
               is_ir_vol_surface(s);
    };
    std::vector<const domain::market_series*> out;
    if (!party) {
        for (const auto& s : series)
            if (s.tenant_id == tenant && wanted(s))
                out.push_back(&s);
        return out;
    }
    std::set<std::string> held;
    for (const auto& s : series)
        if (s.party_id == *party && wanted(s))
            if (const auto index = fixing_index(s.oresmd_uri))
                held.insert(*index);
    std::set<std::string> world;
    for (const auto& s : series) {
        // A party id belongs to one tenant, so the party's series need no tenant check.
        if (s.party_id == *party) {
            if (wanted(s))
                out.push_back(&s);
            continue;
        }
        if (!s.tenant_id.is_system() || !wanted(s))
            continue;
        const auto index = fixing_index(s.oresmd_uri);
        if (index && !held.contains(*index) && world.insert(*index).second)
            out.push_back(&s);
    }
    return out;
}

ore_export_result
ore_export_service::write_all(const std::optional<std::string>& valuation_date,
                              const std::optional<int>& max_age_days,
                              const std::optional<std::set<std::string>>& requirement_uris) const {
    if (max_age_days && *max_age_days < 0)
        throw std::invalid_argument("market data export: the limit of " +
                                    std::to_string(*max_age_days) + " days is negative");
    const auto limit = std::chrono::days{max_age_days.value_or(default_max_age_days)};
    int carried_forward = 0;
    int stale = 0;
    std::optional<std::chrono::year_month_day> date;
    std::chrono::system_clock::time_point close;
    if (valuation_date && !valuation_date->empty()) {
        try {
            date = ores::platform::time::datetime::from_iso8601_date(*valuation_date);
        } catch (const std::invalid_argument&) {
            throw std::invalid_argument("market data export: the valuation date '" +
                                        *valuation_date + "' is not an ISO 8601 date");
        }
        close = std::chrono::sys_days{*date} + std::chrono::days{1} - std::chrono::microseconds{1};
    }

    using clock = std::chrono::steady_clock;
    const auto began = clock::now();
    auto lap = began;
    // The time since the last lap, in milliseconds, and the lap restarted.
    const auto lapped = [&lap] {
        const auto now = clock::now();
        const auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(now - lap).count();
        lap = now;
        return ms;
    };

    repository::market_series_repository series_repo;
    repository::market_observation_repository obs_repo;
    repository::market_fixing_repository fixings_repo;
    repository::fx_vol_surface_publish_repository surface_repo;
    repository::ir_vol_surface_publish_repository swaption_surface_repo;

    const auto all_series = series_repo.read_latest(ctx_);
    ORES_LOG_SEV(lg(), info) << "market data export: read " << all_series.size() << " series in "
                             << lapped() << " ms"
                             << (date ? ", valuing at the close of the day" : ", with no date");


    // One read for the tenant answers every series, because a read for each series
    // pays the planner once for every chunk of the observation and tick tables.
    std::map<boost::uuids::uuid, std::vector<domain::market_observation>> latest;
    for (auto& o : obs_repo.read_latest_all(ctx_)) {
        const auto id = o.series_id;
        latest[id].push_back(std::move(o));
    }
    ORES_LOG_SEV(lg(), info) << "market data export: read the current observations of "
                             << latest.size() << " series in " << lapped() << " ms";

    std::map<boost::uuids::uuid, std::vector<domain::market_observation>> at_close;
    if (date) {
        std::size_t points = 0;
        for (auto& o : obs_repo.read_as_of_all(ctx_, close)) {
            const auto id = o.series_id;
            at_close[id].push_back(std::move(o));
            ++points;
        }
        ORES_LOG_SEV(lg(), info) << "market data export: read " << points
                                 << " points at the close of the day for " << at_close.size()
                                 << " series in " << lapped() << " ms";
    }

    std::vector<ores::ore::market::market_datum> data;
    std::vector<ores::ore::market::fixing> fixings;
    // The option quotes of a pair with a published surface are that surface's points: the pair's
    // raw quotes share their keys, and ORE must read one value for each.
    std::set<std::string> surface_pairs;
    // The keys a published surface writes. A quote of the same key from another series gives way
    // to the published one, as a pair's raw option quotes give way to its surface.
    std::set<std::string> surface_keys;
    std::vector<ores::ore::market::market_datum> surface_points;
    // The fixings are read once for each tenant and party that holds them, after the loop,
    // because a read for each series pays a query for each of them.
    std::map<boost::uuids::uuid, std::string> index_names;
    std::map<std::pair<boost::uuids::uuid, boost::uuids::uuid>, std::vector<std::string>>
        fixing_series;
    std::map<boost::uuids::uuid, utility::uuid::tenant_id> tenants;
    const auto exported =
        series_to_export(all_series, ctx_.tenant_id(), ctx_.party_id(), requirement_uris);
    const auto exported_series = static_cast<int>(exported.size());
    // The keys each quote series adds, so that a series whose lines are all replaced later
    // is not stated as carried.
    std::map<const domain::market_series*, std::vector<std::string>> keys_of;
    std::map<boost::uuids::uuid, const domain::market_series*> fixing_series_of;
    std::set<const domain::market_series*> surface_series_carried;
    for (const auto* sp : exported) {
        const auto& s = *sp;
        // A quote series has a URI the datum codec reads and a fixing series one
        // the index codec reads. A series neither reads is a data-integrity error
        // and names both reasons.
        const auto quote_series = datum::oresmd_uri_codec::read(s.oresmd_uri);
        if (!quote_series) {
            const auto index = datum::oresmd_uri_codec::read_index(s.oresmd_uri);
            if (!index)
                throw std::runtime_error(
                    "market data export: series " + boost::uuids::to_string(s.id) + " carries '" +
                    s.oresmd_uri + "', which is no quote series (" + quote_series.error() +
                    ") and no fixing series (" + index.error() + ")");
            index_names[s.id] = datum::ore_index_codec::write(*index);
            tenants.emplace(s.tenant_id.to_uuid(), s.tenant_id);
            fixing_series[{s.tenant_id.to_uuid(), s.party_id}].push_back(
                boost::uuids::to_string(s.id));
            fixing_series_of.emplace(s.id, sp);
            continue;
        }
        auto observations = std::move(latest[s.id]);
        if (published_curve_set::is_curve_output(s)) {
            // A curve reaches ORE only as it was published: the set the read rule
            // selects at the close, or the live set when the run names no date. The
            // series also holds every candidate's points, and none is written.
            const auto set = published_curve_set::read(
                ctx_, s.id, date ? close : std::chrono::system_clock::time_point::max());
            if (!set) {
                ORES_LOG_SEV(lg(), debug) << "market data export: curve series " << s.id
                                          << " has no published set at or before the close";
                continue;
            }
            for (const auto& o : set->points) {
                data.push_back(to_datum(o, date));
                keys_of[sp].push_back(data.back().key);
            }
            continue;
        }
        const bool fx_surface = quote_series->type() == datum::instrument_type::fx_vol_surface;
        if (fx_surface || is_ir_vol_surface(s)) {
            // A surface reaches ORE only as it was published: the newest published set at or before
            // the close. A candidate is never written.
            if (s.derivation_config_id.is_nil()) {
                ORES_LOG_SEV(lg(), warn) << "market data export: surface series " << s.id
                                         << " names no blueprint, so it has no published set";
                continue;
            }
            const auto newest =
                [&](const auto& published) -> std::optional<std::chrono::system_clock::time_point> {
                const auto set = std::ranges::find_if(
                    published, [&](const auto& p) { return !date || p.as_of <= close; });
                if (set == published.end())
                    return std::nullopt;
                return set->as_of;
            };
            const auto as_of = fx_surface ?
                                   newest(surface_repo.read_published_for_blueprint(
                                       ctx_, s.derivation_config_id)) :
                                   newest(swaption_surface_repo.read_published_for_blueprint(
                                       ctx_, s.derivation_config_id));
            if (!as_of) {
                ORES_LOG_SEV(lg(), debug) << "market data export: surface series " << s.id
                                          << " has no published set at or before the close";
                continue;
            }
            for (const auto& o : observations) {
                if (o.observation_datetime != *as_of)
                    continue;
                const auto point = datum::oresmd_uri_codec::read(o.oresmd_uri);
                if (!point)
                    throw std::runtime_error("market data export: surface point " +
                                             boost::uuids::to_string(o.id) +
                                             " does not read: " + point.error());
                // An FX point is written as an FX option quote. A swaption point is a swaption
                // quote already, but only the money is written: a wing's strike is a number of
                // standard deviations, and ORE reads a smile strike as a spread over the money.
                // A cap point is a cap quote at an absolute strike, and every one is written.
                std::expected<datum::market_datum, std::string> quote = *point;
                if (fx_surface) {
                    quote = fx_option_quote_of(*point);
                } else if (point->type() == datum::instrument_type::swaption) {
                    const auto* dimension = point->get<datum::field::dimension>();
                    if (!dimension || datum::text_of(datum::value(*dimension)) != "ATM")
                        continue;
                }
                if (!quote)
                    throw std::runtime_error("market data export: surface point " +
                                             boost::uuids::to_string(o.id) +
                                             " has no ORE quote: " + quote.error());
                const auto key = datum::ore_key_codec::write(*quote);
                if (!key)
                    throw std::runtime_error("market data export: surface point " +
                                             boost::uuids::to_string(o.id) +
                                             " has no ORE key: " + key.error());
                ores::ore::market::market_datum d;
                d.date =
                    date ?
                        *date :
                        std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(*as_of)};
                d.value = o.value;
                d.key = *key;
                if (fx_surface)
                    surface_pairs.insert(pair_prefix_of(d.key));
                surface_keys.insert(d.key);
                surface_series_carried.insert(sp);
                surface_points.push_back(std::move(d));
            }
            continue;
        }
        if (date) {
            // The history stays, because an analytic may read several dates. The lines of the
            // valuation date are replaced by the value each datum had at its close, which is
            // the latest of the observation table and the tick table.
            std::erase_if(observations, [&](const domain::market_observation& o) {
                return std::chrono::year_month_day{
                           std::chrono::floor<std::chrono::days>(o.observation_datetime)} == *date;
            });
            for (const auto& o : at_close[s.id]) {
                if (close - o.observation_datetime > limit) {
                    ++stale;
                    continue;
                }
                if (std::chrono::year_month_day{
                        std::chrono::floor<std::chrono::days>(o.observation_datetime)} != *date)
                    ++carried_forward;
                data.push_back(to_datum(o, date));
                keys_of[sp].push_back(data.back().key);
            }
        }
        for (const auto& o : observations) {
            data.push_back(to_datum(o, std::nullopt));
            keys_of[sp].push_back(data.back().key);
        }
    }
    std::set<const domain::market_series*> fixing_series_carried;
    for (const auto& [owner, ids] : fixing_series) {
        const auto& tenant = tenants.at(owner.first);
        for (const auto& f : fixings_repo.read_latest_for_series(ctx_, tenant, owner.second, ids)) {
            fixings.push_back(to_fixing(index_names.at(f.series_id), f));
            fixing_series_carried.insert(fixing_series_of.at(f.series_id));
        }
    }
    // A run values at a date, and the feeds deliver an overnight fixing days late, so each gap
    // before the date takes the last fixing within the fallback lag. The count is what a grep of
    // the log finds.
    int filled = 0;
    if (date) {
        for (const auto& fill : fill_fixing_gaps(fixings, *date)) {
            filled += fill.count;
            ORES_LOG_SEV(lg(), warn)
                << "market data export: filled " << fill.count
                << " missing weekday fixing(s), holidays included, of " << fill.index_name
                << " from " << ores::platform::time::datetime::to_iso8601_date(fill.first) << " to "
                << ores::platform::time::datetime::to_iso8601_date(fill.last)
                << " with the last fixing before each, within " << fixing_fallback_lag_days
                << " days";
        }
    }
    const auto replaced_by_surface = [&](const std::string& key) {
        return surface_keys.contains(key) ||
               (key.starts_with("FX_OPTION/") && surface_pairs.contains(pair_prefix_of(key)));
    };
    std::erase_if(
        data, [&](const ores::ore::market::market_datum& d) { return replaced_by_surface(d.key); });
    std::vector<const domain::market_series*> quote_series_written(surface_series_carried.begin(),
                                                                   surface_series_carried.end());
    for (const auto& [series, keys] : keys_of)
        if (!std::ranges::all_of(keys, replaced_by_surface))
            quote_series_written.push_back(series);
    const std::vector<const domain::market_series*> fixing_series_written(
        fixing_series_carried.begin(), fixing_series_carried.end());
    std::ranges::move(surface_points, std::back_inserter(data));
    ORES_LOG_SEV(lg(), info) << "market data export: built " << data.size() << " datum(s) and "
                             << fixings.size() << " fixing(s), " << filled << " of them filled, in "
                             << lapped() << " ms";

    ore_export_result result;
    result.series_count = exported_series;
    result.series_ids.reserve(exported.size());
    for (const auto* sp : exported)
        result.series_ids.push_back(boost::uuids::to_string(sp->id));
    result.observation_count = static_cast<int>(data.size());
    result.fixing_count = static_cast<int>(fixings.size());
    result.filled_fixing_count = filled;
    result.carried_forward_count = carried_forward;
    result.stale_count = stale;

    std::ostringstream market_data;
    market_data << measure_lines(quote_series_written);
    ores::ore::market::serialize_market_data(market_data, data);
    result.market_data = market_data.str();

    std::ostringstream fixing_text;
    fixing_text << measure_lines(fixing_series_written);
    ores::ore::market::serialize_fixings(fixing_text, fixings);
    result.fixings = fixing_text.str();

    ORES_LOG_SEV(lg(), info)
        << "Exported " << result.series_count << " series, " << result.observation_count
        << " observation(s), " << result.fixing_count << " fixing(s) in "
        << std::chrono::duration_cast<std::chrono::milliseconds>(clock::now() - began).count()
        << " ms, of which writing the text took " << lapped() << " ms";
    return result;
}

}
