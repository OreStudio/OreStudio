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
#ifndef ORES_MARKETDATA_SERVICE_APP_FX_VOL_SURFACE_CALIBRATION_PLAN_HPP
#define ORES_MARKETDATA_SERVICE_APP_FX_VOL_SURFACE_CALIBRATION_PLAN_HPP

#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include "ores.marketdata.api/messaging/fx_vol_quote_fit_operation_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.refdata.api/domain/fx_option_convention.hpp"
#include "ores.refdata.api/domain/fx_vol_surface_blueprint.hpp"
#include "ores.refdata.api/domain/fx_vol_surface_pillar.hpp"
#include "ores.refdata.api/domain/fx_vol_surface_pillar_source.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <string>
#include <utility>
#include <vector>

/**
 * @brief The pure part of an FX volatility surface calibration: from a blueprint, its pillars,
 * the convention, a published forward set and the quotes, to the engine's request.
 *
 * Nothing here reads the store. The service reads the rows and the quotes and hands them over,
 * so every rule the calibration applies is tested without a database.
 */
namespace ores::marketdata::service::app {

/// The recipe of a calibration: what a blueprint and its convention say, read once.
struct surface_calibration_recipe {
    refdata::domain::fx_vol_surface_blueprint blueprint;
    std::vector<refdata::domain::fx_vol_surface_pillar> pillars;
    std::vector<refdata::domain::fx_vol_surface_pillar_source> sources;
    std::optional<refdata::domain::fx_option_convention> convention;
};

/// One quoted expiry of the recipe, in increasing order.
struct recipe_expiry final {
    std::string code;
    analytics::quant::domain::date_period period;
};

/// One expiry of the output grid.
struct recipe_grid_expiry final {
    std::string code;
    analytics::quant::domain::date_period period;
};

/// A recipe that passed the four checks, with its expiries and its grid read.
struct checked_recipe final {
    std::vector<recipe_expiry> expiries;
    std::vector<recipe_grid_expiry> grid_expiries;
    std::vector<analytics::quant::service::ssvi_grid_strike> grid_strikes;
};

/**
 * @brief Checks a recipe before any quote is read.
 *
 * The four checks of the construction note, in order: the blueprint names a convention that
 * names a butterfly style; every strike label is one the smile model reads; every expiry has the
 * pillars its smile model needs; the expiries are tenors in strictly increasing order and the
 * output grid lies within them. SSVI is the only model fitted. Each refusal names what failed.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<checked_recipe, std::string>
check_recipe(const surface_calibration_recipe& recipe);

/// One tenor of the published forward set: its value date and the discount factors from spot.
struct surface_forward_point final {
    std::string tenor;
    std::chrono::year_month_day value_date{};
    double base_discount = 0.0;
    double quote_discount = 0.0;
};

/// The published forward set a calibration reads its spot and forwards from.
struct surface_forward_set final {
    std::string publish_id;
    double spot = 0.0;
    std::chrono::year_month_day spot_date{};
    std::vector<surface_forward_point> points;
};

/**
 * @brief The published set rebased so its spot date discounts to one.
 *
 * A published forward set states its factors from the as-of and quotes its short dates
 * before spot: ON, then TN on the spot date itself. A surface is struck against a
 * spot-starting market, and `pair_market_at` refuses a row earlier than spot, so the
 * calibration reads the set through this: the row on the spot date becomes the anchor,
 * every row before it goes, and both factors of every other row are divided by the
 * anchor's. What is left starts at spot, at exactly one on both sides.
 *
 * @return the set, or why it cannot be read from spot: no row on the spot date, or a
 * factor that is not positive.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<surface_forward_set, std::string>
spot_starting(const surface_forward_set& forwards);

/// The quotes of one source series at the as-of, by the expiry and strike label of the datum.
using surface_series_quotes = std::map<std::pair<std::string, std::string>, double>;

/// A pillar no contributor quoted at the as-of.
struct missing_surface_pillar final {
    std::string point;
    std::vector<boost::uuids::uuid> series_ids;
};

/// A source a pillar's quote came from, with the weight it carried and the quote it gave.
struct used_surface_source final {
    boost::uuids::uuid series_id;
    std::string contributor;
    double weight = 0.0;
    double volatility = 0.0;
};

/// One source's quote at one pillar, left out of the mix by a party's exclusion.
struct fx_quote_exclusion final {
    boost::uuids::uuid series_id;
    std::string expiry;
    std::string label;
    /// The exclusion in its one spelling: series=<series id>&point=1Y/25RR.
    std::string target;
};

/**
 * @brief Reads an FX exclusion's target, as series=<series id>&point=1Y/25RR in either order.
 *
 * Refuses a target with any other key, a key twice, a series that is not an id, or a point that
 * is not an expiry and a strike label.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<fx_quote_exclusion, std::string>
fx_exclusion_of(const std::string& target);

/// The exclusion target of one source's quote at a pillar point, such as 1Y/25RR.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::string
fx_exclusion_target(const boost::uuids::uuid& series_id, const std::string& point);

/// The quotes with each excluded source's quote at its pillar removed, so the pillar mixes the
/// other sources, or is missing when no other source quotes it.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::map<boost::uuids::uuid, surface_series_quotes>
without_excluded(std::map<boost::uuids::uuid, surface_series_quotes> quotes,
                 const std::vector<fx_quote_exclusion>& exclusions);

/// The exclusion target of the source quote farthest from the fitted value of a pillar, or
/// empty when the pillar has no source.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::string worst_quote_of(
    const std::string& point, const std::vector<used_surface_source>& sources, double fitted);

/// The engine's request, and what the calibration needs beside it to write the candidate.
struct prepared_surface_calibration final {
    analytics::quant::service::ssvi_request request;
    std::vector<missing_surface_pillar> missing;
    /// The sources of each quoted pillar, by its point, such as 1Y/25RR.
    std::map<std::string, std::vector<used_surface_source>> sources_by_point;
    /// Each expiry the surface could not fit, with why, such as "10Y: no pillar quoted". Its
    /// pillars are in missing, and the output grid leaves it out.
    std::vector<std::string> unfitted_expiries;
};

/**
 * @brief Builds the engine's request from a checked recipe, the forward set and the quotes.
 *
 * Each expiry's market is the set's spot and its two discount factors at the expiry: the tenor's
 * own row, or a log-linear interpolation between the rows around the expiry's value date. Its
 * time is the expiry's length from the as-of in years of 365 days. A pillar's quote is each
 * quoting contributor's volatility at its weight; a pillar no contributor quoted is reported as
 * missing. An expiry left short of the pillars SSVI needs is not fitted: it is named in
 * unfitted_expiries, and the output grid keeps only the expiries the fit covers, so a surface
 * never quotes past its data. A surface that fits fewer than @p minimum_expiries is refused,
 * naming how many it had and why the others were left out.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT
    std::expected<prepared_surface_calibration, std::string>
    prepare_calibration(const surface_calibration_recipe& recipe,
                        const checked_recipe& checked,
                        const surface_forward_set& forwards,
                        const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
                        double pillar_tolerance,
                        std::size_t minimum_expiries);

/// One quoted point of a source's surface, as a screen holds it.
struct quoted_surface_point final {
    std::string expiry;
    std::string label;
    double volatility = 0.0;
};

/// A recipe made from one source's quotes, and the quotes keyed as the recipe reads them.
struct quote_fit_recipe final {
    surface_calibration_recipe recipe;
    std::map<boost::uuids::uuid, surface_series_quotes> quotes;
};

/// The series id a quote fit's pillars read; it names no stored series. Its bytes spell
/// "QuoteFit", then one.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT boost::uuids::uuid quote_fit_series();

/**
 * @brief A recipe that reads one source's quotes as a smile by delta.
 *
 * The blueprint is the source's own: its expiries are the ones the source quotes, in tenor
 * order, and its output strikes are 10 and 25 delta puts, ATM and 25 and 10 delta calls in the
 * convention's delta type. Each pillar is a quote whose label SSVI reads, ATM or a risk reversal
 * or a butterfly at a delta, from the one source at weight one; a quote with any other label, or
 * a volatility that is not a finite number, is left out. Refuses an expiry that is not a tenor,
 * and a source left with no quote to fit.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<quote_fit_recipe, std::string>
make_quote_fit_recipe(const std::string& base_currency,
                      const std::string& quote_currency,
                      const refdata::domain::fx_option_convention& convention,
                      const std::string& source_name,
                      const std::vector<quoted_surface_point>& quotes);

/// The most sources one quote fit reads; each is a fit of its own.
inline constexpr std::size_t most_fit_sources = 8;
/// The most quotes one source of a quote fit holds.
inline constexpr std::size_t most_fit_quotes = 1000;

/// The forward set a quote fit reads, given the recipe of its first source.
using quote_fit_forwards = std::function<surface_forward_set(const surface_calibration_recipe&)>;

/**
 * @brief Each source's quotes read as a smile by delta, in the order the sources are named.
 *
 * A source that cannot be fitted is answered with why, and the others are still fitted. The
 * forward set is read once, for the first source that reaches it. Refuses more than
 * most_fit_sources sources, or a source of more than most_fit_quotes quotes, before any fit.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT
    std::expected<std::vector<ores::marketdata::messaging::fx_vol_source_fit>, std::string>
    fit_quote_sources(const std::string& base_currency,
                      const std::string& quote_currency,
                      const refdata::domain::fx_option_convention& convention,
                      const std::vector<ores::marketdata::messaging::fx_vol_quote_source>& sources,
                      const quote_fit_forwards& forwards_of,
                      double pillar_tolerance);

/// The display label of an output strike: 25P for DEL/PaSpot/Put/25, ATM for ATM.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::string delta_label(const std::string& strike);

/// The items of a blueprint's comma-separated list, such as its output strikes, trimmed.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::vector<std::string>
split_blueprint_list(const std::string& text);

}

#endif
