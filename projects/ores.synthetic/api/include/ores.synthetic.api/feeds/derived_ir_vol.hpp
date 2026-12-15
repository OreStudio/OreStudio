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
#ifndef ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_HPP
#define ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_HPP

#include "ores.analytics.quant/math/ir_vol_derivation.hpp"
#include "ores.analytics.quant/math/normal_sabr.hpp"
#include "ores.analytics.quant/math/vol_derivation_kind.hpp"
#include "ores.analytics.quant/math/volatility_measurement.hpp"
#include "ores.synthetic.api/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <array>
#include <chrono>
#include <cstdint>
#include <expected>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @file derived_ir_vol.hpp
 * @brief What a derived interest rate quote is called, before anything is computed.
 *
 * The quote's coordinates are the class's, and they come from the kind table rather than from
 * this file: a currency, an expiry, a term and a strike level. The method and the version that
 * wrote a series come from the same table, so no copy of them exists beside the derivation.
 *
 * The strike axis is the smile's own: a standardised distance from the money, in units of the
 * risk-neutral ATM. The level at the money is that ATM, and a wing is the kind's normal SABR smile
 * placed on it at a round distance. A strike named in money would need a forward, which this source
 * has no business stating: the calibration task reads these quotes and fits its own strikes.
 *
 * A currency's surface is one series, and the expiry, the term and the strike level are the
 * coordinates of its points. The datum grammar states which fields identify a series and which
 * name a point, and for a swaption only the currency and its optional quote tag identify one: a
 * series URI that carried a term would be refused by the codec every reader of a series URI uses,
 * and the store's own swaption series are one per currency for the same reason. A term is
 * therefore a coordinate here, and the term a reader asks for selects points of the currency's
 * series and never a series of its own.
 */

/// The derived source's own notation: its scheme, and the field of every quote.
inline constexpr std::string_view derived_ir_id_scheme = "derived_ir_vol";
inline constexpr std::string_view derived_ir_field = "rate_nvol";

/// The interest rate derivation's declaration, as the engine states it. The source reads it
/// instead of keeping its own copy of the method, the version or the coordinates.
ORES_SYNTHETIC_API_EXPORT const ores::analytics::quant::math::vol_derivation_kind&
ir_vol_derivation();

/// The identifier a derived interest rate series records as its derivation configuration.
ORES_SYNTHETIC_API_EXPORT boost::uuids::uuid derived_ir_method_id();

/**
 * @brief The strikes a ladder quotes, as standardised distances from the money.
 *
 * Two wings on each side of the money and the money itself: enough for a smile to be fitted, with
 * the distances whole standard deviations so that two quotes never name the same level. The label
 * is the level: the money is =ATM=, and a wing is =+1= or =-1=.
 *
 * The distance is the strike axis of the datum, and the datum holds it in the field a swaption's
 * strike level is stated in. That field is a number, and the source states a distance in it and
 * not a money strike: the ATM this source measures is a volatility, so it has no forward to place
 * a money strike against, and the calibration task fits its own strikes. A reader of these quotes
 * therefore reads the level as a distance in units of the ATM, and the =dimension= tells the money
 * from a wing: =ATM= states no level, and =Smile= states one.
 */
inline constexpr std::array<std::string_view, 5> derived_ir_strike_levels{
    "-2", "-1", "ATM", "+1", "+2"};

/// The standardised distance @p level states, or nothing for a level outside the ladder.
ORES_SYNTHETIC_API_EXPORT std::optional<double> derived_ir_strike_distance(std::string_view level);

/// The ladder a currency's quotes name, ordered by the length each label states: shortest first,
/// and a label that is no tenor is left out rather than ordered by its text.
ORES_SYNTHETIC_API_EXPORT std::vector<std::string>
derived_ir_expiry_ladder(std::span<const std::string> labels);

/// One quote the derived source publishes: a currency, an expiry, a term and a strike level.
struct derived_ir_quote_id final {
    std::string ccy;
    std::string expiry;
    std::string term;
    std::string strike;

    friend bool operator==(const derived_ir_quote_id&, const derived_ir_quote_id&) = default;
};

/// The vendor id of a quote, such as USD/1Y/5Y/ATM.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_external_id(const derived_ir_quote_id& id);

/// The quote a vendor id names, or nothing for an id outside the derived source's notation.
ORES_SYNTHETIC_API_EXPORT std::optional<derived_ir_quote_id>
parse_derived_ir_external_id(std::string_view external_id);

/// The oresmd URI of a currency's swaption series, which holds every expiry, term and strike
/// level of that currency's surface.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_series_uri(std::string_view ccy);

/// The oresmd URI of one quote: the series' and the quote's own coordinates.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_quote_uri(const derived_ir_quote_id& id);
/// A tenor's length in years, from the label a quote and a ladder name it: =10Y= is ten, =3M= a
/// quarter and =1W= a week. Nothing for a label that is no tenor.
ORES_SYNTHETIC_API_EXPORT std::optional<double> derived_ir_tenor_years(std::string_view label);

/**
 * @brief The short-rate model a curve's process states, as the projection reads it.
 *
 * @p process_type is the curve config's process type code, and @p parameters its process
 * parameters by name. Every model needs its mean reversion (kappa, or kappa_x for the two-factor
 * Gaussian); a displaced square root needs sigma, theta and the initial rate as well, and reads a
 * missing shift as none. A parameter the model needs and the curve does not state is refused by
 * name rather than read as zero, which would carry the levels through a model nobody stated.
 */
ORES_SYNTHETIC_API_EXPORT
std::expected<ores::analytics::quant::math::short_rate_projection, std::string>
short_rate_projection_of(std::string_view process_type,
                         const std::map<std::string, double>& parameters);

/// One fixing series a currency's surface reads one term of.
struct derived_ir_term_source final {
    std::string ccy;
    std::string term;
    std::string uri;
    std::string provider_code;
};

/// The term series each currency's surface reads, and the currencies that wait for theirs.
struct derived_ir_term_selection final {
    std::vector<derived_ir_term_source> sources;
    /// The currencies whose government curve the store does not hold yet, with the curve's name.
    std::vector<std::pair<std::string, std::string>> waiting;
};

/**
 * @brief The term fixing series each currency's surface reads, from the series the store lists.
 *
 * @p listed holds the stored series as an address and the provider that publishes it; a series a
 * store lists twice, by party or version, is read once. A term's rate is a government par yield,
 * such as the US Treasury's for USD, or the swap rate its administrator fixes. A currency reads
 * its terms from one of the two, so they reach one day: a currency with a government curve reads
 * that curve and no other, and waits while the store does not hold it, because its swap rates are
 * the run's own simulation and a surface read from them would state the wrong market under the
 * currency's newest day. A currency with no government curve reads its swap rates.
 */
ORES_SYNTHETIC_API_EXPORT derived_ir_term_selection
derived_ir_term_sources(std::span<const std::pair<std::string, std::string>> listed);

/// One term's history, as the caller read it: the term's label and its dated levels. It owns
/// the levels, so a history built from a temporary cannot outlive what it reads.
struct derived_ir_history final {
    std::string term;
    std::vector<ores::analytics::quant::math::dated_level> levels;
};

/// A currency's ladder and the histories its terms carry.
struct derived_ir_input final {
    std::string ccy;
    /// One history per term. A term the caller holds no history for is left out, and the run
    /// says so rather than guessing at it.
    std::span<const derived_ir_history> histories;
    /// The expiry ladder, as the labels a quote names.
    std::span<const std::string> expiries;
    /// The short-rate model the measured levels are carried to a swaption by.
    ores::analytics::quant::math::short_rate_projection model;
    /// The measurement's own choices: the prior, the multiplier and the periods in a year.
    ores::analytics::quant::math::measurement_settings settings;
};

/// One quote the run derived: where it is named, and the volatility at it.
struct derived_ir_quote final {
    derived_ir_quote_id id;
    /// The normal volatility at the quote's strike level, in the series' own unit a year.
    double volatility;
    /// The returns the term's level was read over, and the level itself.
    int window;
    double level;
    /// The ATM the model carried the level to: the physical forecast, before the premium.
    double atm;
    /// The premium the ATM was lifted by, and the risk-neutral ATM the smile is placed on.
    double risk_premium;
    double implied_atm;
    /// The authored skew and volatility of volatility of the normal SABR smile.
    ores::analytics::quant::math::normal_sabr_shape shape;
};

/// How far one co-terminal triple of the run breaks the triangle: a diagnostic, never a refusal.
struct derived_ir_co_terminal final {
    /// The long swaption, and the two it is read against: the same expiry at the first term, and
    /// the first term's end at the rest of the long term.
    std::string expiry;
    std::string term;
    std::string first_term;
    std::string second_expiry;
    std::string second_term;
    /// The ATM normal volatility outside the triangle, in the series' unit a year, or zero.
    double residual;
};

/// What one run of the derivation produced.
struct derived_ir_derivation final {
    /// The method and its version, from the kind table: what every series written says made it.
    boost::uuids::uuid method_id;
    int method_version;
    /// The day the quotes are stated at: the newest day the histories reach.
    std::chrono::year_month_day as_of;
    std::vector<derived_ir_quote> quotes;
    /// Every term and cell the run refused, in the words the derivation refused them with.
    std::vector<std::string> refusals;
    /// Every co-terminal triple the ladder holds, with how far it breaks the triangle.
    std::vector<derived_ir_co_terminal> co_terminals;
};

/**
 * @brief The quotes a currency's term histories imply, at the newest day they reach.
 *
 * The measurement is the batch's: one walk of each term's returns, the level of every expiry's
 * window, and the shape of the term's sample. The projection is the class's: the model carries the
 * level to the swaption, the kind's premium lifts it to a risk-neutral ATM, and the kind's normal
 * SABR smile states a volatility at each strike level of the ladder.
 *
 * A term or a cell the history cannot support is refused in the words the derivation used, and
 * the rest of the run stands: the quote set of a currency is a surface, and one short pillar does
 * not cost the others. A cell whose smile has a negative density, or whose total variance falls
 * below the term's previous quoted expiry, is refused the same way. Every co-terminal triple the
 * quoted cells hold is measured against the triangle and reported, never refused.
 */
ORES_SYNTHETIC_API_EXPORT std::expected<derived_ir_derivation, std::string>
derive_ir_quotes(const derived_ir_input& input);

}

#endif
