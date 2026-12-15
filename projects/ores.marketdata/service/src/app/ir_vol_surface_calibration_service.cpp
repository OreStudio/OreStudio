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
#include "ores.marketdata.service/app/ir_vol_surface_calibration_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/domain/catalogue_ids.hpp"
#include "ores.marketdata.api/domain/ir_vol_surface_calibration.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/observation_lineage.hpp"
#include "ores.marketdata.core/classification/fitted_measure.hpp"
#include "ores.marketdata.core/repository/ir_vol_surface_calibration_repository.hpp"
#include "ores.marketdata.core/repository/ir_vol_surface_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.marketdata.core/service/observation_lineage_service.hpp"
#include "ores.marketdata.core/service/series_shape_writer.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include "ores.marketdata.service/app/surface_resolution_record.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cmath>
#include <format>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <utility>
#include <vector>

namespace ores::marketdata::service::app {

namespace {

namespace mm = ores::marketdata::messaging;
namespace refdata_repo = ores::refdata::repository;
using time_point = std::chrono::system_clock::time_point;
using context = ores::database::context;
using ores::analytics::quant::service::essvi_slice_pins;

auto& ir_vol_calibration_log() {
    static auto instance = ores::logging::make_logger(
        "ores.marketdata.service.app.ir_vol_surface_calibration_service");
    return instance;
}

/// Whether the identifier a request states is the blueprint's own.
///
/// The request carries the identifier as text, and two spellings name one blueprint: an
/// upper-case one, or one written with braces. The comparison is of what the text names, not of
/// how it spells it, so a caller that spells it another way is answered about the blueprint it
/// named.
bool names_ir_vol_blueprint(const std::string& stated, const boost::uuids::uuid& blueprint_id) {
    if (stated.empty())
        return false;
    try {
        return boost::uuids::string_generator{}(stated) == blueprint_id;
    } catch (const std::exception&) {
        return false;
    }
}

/// The quotes of a source series: the volatility at each standardised distance, by cell.
struct ir_vol_surface_quotes final {
    std::map<std::pair<std::string, std::string>, ir_vol_cell_quotes> by_cell;
    /// The addresses of the quotes left out because a resolution excludes them.
    std::vector<std::string> excluded;
};

/// The addresses a party excludes from the calibration of @p blueprint_id at @p as_of.
std::set<std::string>
excluded_quotes(const context& ctx, const boost::uuids::uuid& blueprint_id, time_point as_of) {
    std::set<std::string> out;
    for (const auto& r : standing_surface_resolutions(ctx, blueprint_id, as_of))
        if (r.resolution_kind == "exclude_quote")
            out.insert(r.target);
    return out;
}

/// The strike level a quote names: the money for a datum that states no level, the distance
/// otherwise.
std::optional<std::string> level_of(const datum::market_datum& quote) {
    if (!quote.holds(datum::field::dimension))
        return std::nullopt;
    const auto* dimension = quote.get<datum::field::dimension>();
    if (!dimension)
        return std::nullopt;
    if (dimension->text() == "ATM")
        return std::string("ATM");
    if (dimension->text() != "Smile")
        return std::nullopt;
    if (!quote.holds(datum::field::strike_level))
        return std::nullopt;
    const auto* level = quote.get<datum::field::strike_level>();
    if (!level)
        return std::nullopt;
    return level->text();
}

ir_vol_surface_quotes read_ir_vol_quotes(const context& ctx,
                                         const boost::uuids::uuid& series_id,
                                         time_point as_of,
                                         const std::set<std::string>& excluded) {
    ir_vol_surface_quotes out;
    for (const auto& obs :
         repository::market_observation_repository{}.read_as_of(ctx, series_id, as_of)) {
        if (excluded.contains(obs.oresmd_uri)) {
            out.excluded.push_back(obs.oresmd_uri);
            continue;
        }
        // A quote the read cannot use is said out loud and left out: a source that lost points
        // silently would be fitted to a thinner grid than the blueprint names, while the record
        // said the cells were quoted. A level beyond the grid is not lost -- the fit leaves it
        // out because the grid is the ladder's.
        const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
        const auto value = ores::platform::numeric::parse_double(obs.value);
        if (!named || !value || !std::isfinite(*value) || !named->holds(datum::field::expiry) ||
            !named->holds(datum::field::term)) {
            ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
                << "Skipping a quote of " << boost::uuids::to_string(series_id)
                << " that does not read: " << obs.oresmd_uri << " = " << obs.value;
            continue;
        }
        const auto* expiry = named->get<datum::field::expiry>();
        const auto* term = named->get<datum::field::term>();
        const auto level = level_of(*named);
        if (!level) {
            ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
                << "Skipping a quote of " << boost::uuids::to_string(series_id)
                << " whose dimension or strike level does not read: " << obs.oresmd_uri;
            continue;
        }
        const auto distance = strike_distance(*level);
        if (!expiry || !term || !distance) {
            ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
                << "Skipping a quote of " << boost::uuids::to_string(series_id)
                << " whose expiry, term or strike level is not a level: " << obs.oresmd_uri;
            continue;
        }
        auto& cell = out.by_cell[{expiry->text(), term->text()}];
        cell.by_distance[*distance] = *value;
        cell.address_by_distance[*distance] = obs.oresmd_uri;
    }
    return out;
}

/// The point of the output series a surface point is written as.
datum::market_datum point_datum(const datum::market_datum& series,
                                const std::string& expiry,
                                const std::string& term,
                                double distance) {
    std::vector<datum::field_value> coordinates;
    const auto add = [&](datum::field f, const std::string& text) {
        auto value = datum::parse_value(f, text);
        if (!value)
            throw std::invalid_argument("The surface point " + expiry + " " + term + ": " +
                                        value.error() + ".");
        coordinates.push_back({f, std::move(*value)});
    };
    add(datum::field::expiry, expiry);
    add(datum::field::term, term);
    if (distance == 0.0) {
        add(datum::field::dimension, "ATM");
    } else {
        add(datum::field::dimension, "Smile");
        add(datum::field::strike_level, std::format("{}", distance));
    }
    auto datum = datum::datum_at(series, coordinates);
    if (!datum)
        throw std::invalid_argument("The surface point " + expiry + " " + term + ": " +
                                    datum.error() + ".");
    return std::move(*datum);
}

/// The points a calibration writes, in order, with what it found on the way.
struct ir_surface_build final {
    std::vector<datum::market_datum> datums;
    std::vector<double> values;
    std::vector<mm::ir_vol_surface_point> grid;
    std::vector<mm::ir_vol_cell_fit> fitted;
    std::vector<mm::ir_vol_missing_cell> missing;
    std::vector<mm::ir_vol_violation> violations;
    std::vector<std::string> excluded_quotes;
    double max_cell_error = 0.0;
    int cells_beyond_tolerance = 0;
    /// The as-of of the published surface a roll forward wrote again, when one did.
    std::optional<time_point> rolled_from;
    /// The addresses of the points that carry a party's mark.
    std::vector<std::string> overridden;
    /// The cells and parameters the fit kept at a party's value.
    std::vector<std::string> pinned;
};

/// Whether a party's resolution that stands for the blueprint and as-of rolls the surface forward.
bool rolls_forward(const context& ctx, const boost::uuids::uuid& blueprint_id, time_point as_of) {
    return std::ranges::any_of(standing_surface_resolutions(ctx, blueprint_id, as_of),
                               [](const auto& r) { return r.resolution_kind == "roll_forward"; });
}

/// The surface a roll forward writes: the last surface published before the as-of, point for
/// point, at the new as-of. A party whose quotes give no sound surface publishes the last one
/// again, and the publish approval decides it as it decides a fitted one.
ir_surface_build rolled_surface(const context& ctx,
                                const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                                time_point as_of) {
    const auto levels = blueprint.smile_model == "pass_through" ?
                            cap_strike_ladder_from(blueprint.output_strike_levels) :
                            strike_ladder_from(blueprint.output_strike_levels);
    if (!levels)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + levels.error() + ".");
    const auto sets = repository::ir_vol_surface_publish_repository{}.read_published_for_blueprint(
        ctx, blueprint.id);
    const auto found = std::ranges::find_if(sets, [&](const auto& s) { return s.as_of < as_of; });
    if (found == sets.end())
        throw std::invalid_argument("No surface of " + blueprint.name +
                                    " is published before the as-of, so there is none to roll "
                                    "forward.");
    if (found->output_series_id != blueprint.output_series_id)
        throw std::invalid_argument("The last published surface of " + blueprint.name +
                                    " was written to another output series, so it cannot be "
                                    "rolled forward into this one.");

    // A surface is rolled forward whole or not at all: a candidate that dropped the points the
    // grid no longer names would be recorded as the published surface while it is less.
    ir_surface_build out;
    out.rolled_from = found->as_of;
    std::vector<std::string> unplaced;
    for (const auto& obs : repository::market_observation_repository{}.read_as_of(
             ctx, found->output_series_id, found->as_of)) {
        if (obs.observation_datetime != found->as_of)
            continue;
        const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
        const auto value = ores::platform::numeric::parse_double(obs.value);
        const auto point = named && value ? grid_point_of(*named, *levels, *value) : std::nullopt;
        if (!point) {
            unplaced.push_back(obs.oresmd_uri);
            continue;
        }
        out.datums.push_back(*named);
        out.values.push_back(*value);
        out.grid.push_back({.expiry = point->expiry,
                            .term = point->term,
                            .strike_level = point->level,
                            .volatility = point->volatility});
    }
    if (!unplaced.empty())
        throw std::invalid_argument("The last published surface of " + blueprint.name + " holds " +
                                    std::to_string(unplaced.size()) +
                                    " point(s) the blueprint's grid no longer names, "
                                    "such as " +
                                    unplaced.front() + ", so it cannot be rolled forward whole.");
    if (out.datums.empty())
        throw std::invalid_argument("The last published surface of " + blueprint.name +
                                    " holds no point on the blueprint's grid.");
    return out;
}

/// Writes each standing override's mark at its point: in place of what the build states there,
/// or as a point the build lacks where the quotes state nothing. An override whose point the grid
/// no longer names is refused, so a candidate never drops a party's mark without saying so.
void apply_overrides(const context& ctx,
                     const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                     const datum::market_datum& series_datum,
                     time_point as_of,
                     ir_surface_build& built) {
    for (const auto& r : standing_surface_resolutions(ctx, blueprint.id, as_of)) {
        if (r.resolution_kind != "override_mark")
            continue;
        const auto marked = marked_point_of(r.target,
                                            series_datum,
                                            {.expiries = blueprint.output_expiries,
                                             .terms = blueprint.output_terms,
                                             .levels = blueprint.output_strike_levels,
                                             .smile_model = blueprint.smile_model},
                                            r.value);
        if (!marked)
            throw std::invalid_argument("The override " + boost::uuids::to_string(r.id) +
                                        " cannot be applied: " + marked.error());
        const auto at = std::ranges::find_if(built.datums, [&](const auto& d) {
            const auto address = datum::oresmd_uri_codec::write(d);
            return address && *address == marked->address;
        });
        const mm::ir_vol_surface_point point{.expiry = marked->point.expiry,
                                             .term = marked->point.term,
                                             .strike_level = marked->point.level,
                                             .volatility = r.value};
        if (at == built.datums.end()) {
            built.datums.push_back(marked->datum);
            built.values.push_back(r.value);
            built.grid.push_back(point);
        } else {
            const auto i = static_cast<std::size_t>(at - built.datums.begin());
            built.values[i] = r.value;
            built.grid[i] = point;
        }
        // A marked level of a cell the quotes left empty is no longer one the surface lacks.
        for (auto& cell : built.missing)
            if (cell.expiry == point.expiry && cell.term == point.term)
                std::erase(cell.missing_levels, point.strike_level);
        std::erase_if(built.missing, [](const auto& cell) { return cell.missing_levels.empty(); });
        built.overridden.push_back(marked->address);
    }
}

/// The surface a normal_essvi blueprint fits: an eSSVI slice in each quoted cell, the cells
/// between two fitted expiries joined by the blueprint's rule.
ir_surface_build fit_surface(const context& ctx,
                             const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                             const datum::market_datum& series_datum,
                             time_point as_of) {
    const auto rule = interpolation_rule_named(blueprint.expiry_interpolation);
    if (!rule)
        throw std::invalid_argument("The blueprint " + blueprint.name + " joins its expiries by '" +
                                    blueprint.expiry_interpolation +
                                    "', which no interpolation rule states.");
    const auto expiries = tenor_ladder_from(blueprint.output_expiries, "expiry");
    if (!expiries)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + expiries.error() + ".");
    const auto terms = tenor_ladder_from(blueprint.output_terms, "term");
    if (!terms)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + terms.error() + ".");
    const auto ladder = strike_ladder_from(blueprint.output_strike_levels);
    if (!ladder)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + ladder.error() + ".");

    // The parameters a party pinned are kept, cell by cell, while the fit searches the rest.
    std::map<std::pair<std::string, std::string>, essvi_slice_pins> pins;
    std::map<std::pair<std::string, std::string>, std::vector<std::string>> pin_targets;
    std::vector<std::string> pinned_targets;
    for (const auto& r : standing_surface_resolutions(ctx, blueprint.id, as_of)) {
        if (r.resolution_kind != "pin_parameter")
            continue;
        const auto pin = pin_of(r.target,
                                {.expiries = blueprint.output_expiries,
                                 .terms = blueprint.output_terms,
                                 .levels = blueprint.output_strike_levels,
                                 .smile_model = blueprint.smile_model},
                                r.value);
        if (!pin)
            throw std::invalid_argument("The pin " + boost::uuids::to_string(r.id) +
                                        " cannot be applied: " + pin.error());
        auto& cell = pins[{pin->expiry, pin->term}];
        (pin->parameter == "rho" ? cell.rho : cell.psi) = r.value;
        pin_targets[{pin->expiry, pin->term}].push_back(pin->target);
    }

    const auto quotes = read_ir_vol_quotes(
        ctx, blueprint.source_series_id, as_of, excluded_quotes(ctx, blueprint.id, as_of));
    if (quotes.by_cell.empty())
        throw std::invalid_argument("The source series " +
                                    boost::uuids::to_string(blueprint.source_series_id) + " of " +
                                    blueprint.name +
                                    " holds no swaption quote at the as-of, so there is nothing "
                                    "to fit.");

    // The cell of the grid a quote belongs to is named by the blueprint's own labels, so a
    // quote the grid does not name is another surface's and is not read.
    std::vector<mm::ir_vol_cell_fit> fitted;
    std::map<std::pair<std::size_t, std::size_t>, std::vector<std::string>> missing_levels;
    std::map<std::pair<std::size_t, std::size_t>, ir_vol_cell_fit> fits;
    std::map<std::pair<std::size_t, std::size_t>, std::string> worst_quote;
    for (std::size_t i = 0; i < expiries->size(); ++i) {
        for (std::size_t j = 0; j < terms->size(); ++j) {
            const auto quoted = quotes.by_cell.find({expiries->labels[i], terms->labels[j]});
            const ir_vol_cell_quotes empty;
            const auto pinned = pins.find({expiries->labels[i], terms->labels[j]});
            const auto fit = fit_cell(quoted == quotes.by_cell.end() ? empty : quoted->second,
                                      *ladder,
                                      expiries->years[i],
                                      pinned == pins.end() ? essvi_slice_pins{} : pinned->second);
            // A pin is reported as applied only where its cell was fitted with it.
            if (fit.fitted && pinned != pins.end())
                for (const auto& target : pin_targets[pinned->first])
                    pinned_targets.push_back(target);
            if (!fit.fitted) {
                missing_levels[{i, j}] = fit.missing_levels;
                continue;
            }
            if (fit.worst_distance)
                if (const auto address =
                        quoted->second.address_by_distance.find(*fit.worst_distance);
                    address != quoted->second.address_by_distance.end())
                    worst_quote[{i, j}] = address->second;
            fits[{i, j}] = fit;
        }
    }
    if (fits.empty())
        throw std::invalid_argument("No cell of " + blueprint.name +
                                    " could be fitted: every expiry and term of the grid lacks "
                                    "the quotes a smile needs at the as-of.");

    // The surface's points, in the order they are written: shortest expiry first, then
    // shortest term, then the strike ladder from its lowest level. A cell the quotes do not
    // state is joined from the two fitted expiries it lies between, by the blueprint's rule;
    // a cell outside the fitted range is not invented.
    struct surface_point final {
        std::size_t expiry;
        std::size_t term;
        std::size_t level;
        double volatility;
    };
    std::vector<surface_point> points;
    for (std::size_t j = 0; j < terms->size(); ++j) {
        std::vector<std::size_t> pillars;
        for (std::size_t i = 0; i < expiries->size(); ++i)
            if (fits.contains({i, j}))
                pillars.push_back(i);
        for (std::size_t i = 0; i < expiries->size(); ++i) {
            if (const auto fit = fits.find({i, j}); fit != fits.end()) {
                for (std::size_t k = 0; k < ladder->size(); ++k)
                    points.push_back(
                        {.expiry = i,
                         .term = j,
                         .level = k,
                         .volatility = volatility_at(fit->second.smile, ladder->distances[k])});
                continue;
            }
            // A cell no quote states is stated only where two fits bracket it.
            const auto lower = std::ranges::find_if(
                pillars, [&](std::size_t p) { return expiries->years[p] <= expiries->years[i]; });
            const auto upper = std::ranges::find_if(
                pillars, [&](std::size_t p) { return expiries->years[p] >= expiries->years[i]; });
            if (lower == pillars.end() || upper == pillars.end() || *lower == *upper) {
                missing_levels[{i, j}] = ladder->labels;
                continue;
            }
            const auto& earlier = fits.at({*lower, j});
            const auto& later = fits.at({*upper, j});
            std::vector<double> stated;
            for (std::size_t k = 0; k < ladder->size(); ++k) {
                const auto joined =
                    interpolated_volatility(*rule,
                                            expiries->years[i],
                                            expiries->years[*lower],
                                            volatility_at(earlier.smile, ladder->distances[k]),
                                            expiries->years[*upper],
                                            volatility_at(later.smile, ladder->distances[k]));
                if (!joined)
                    break;
                stated.push_back(*joined);
            }
            if (stated.size() != ladder->size()) {
                missing_levels[{i, j}] = ladder->labels;
                continue;
            }
            // The rule states this cell, so the surface holds it and it is no longer one of
            // the cells the surface lacks.
            missing_levels.erase({i, j});
            for (std::size_t k = 0; k < ladder->size(); ++k)
                points.push_back({.expiry = i, .term = j, .level = k, .volatility = stated[k]});
        }
    }

    std::vector<mm::ir_vol_violation> violations;
    for (std::size_t j = 0; j < terms->size(); ++j) {
        std::vector<ir_vol_fitted_expiry> by_expiry;
        for (std::size_t i = 0; i < expiries->size(); ++i)
            if (const auto fit = fits.find({i, j}); fit != fits.end())
                by_expiry.push_back({.expiry = expiries->labels[i], .smile = fit->second.smile});
        for (const auto& v : butterfly_violations(terms->labels[j], by_expiry))
            violations.push_back({.kind = v.kind,
                                  .expiry = v.expiry,
                                  .term = v.term,
                                  .strike_level = v.level,
                                  .description = v.description});
    }

    double max_cell_error = 0.0;
    int cells_over_tolerance = 0;
    for (const auto& [key, fit] : fits) {
        const bool over = fit.max_error > ir_vol_surface_calibration_service::cell_tolerance;
        max_cell_error = std::max(max_cell_error, fit.max_error);
        cells_over_tolerance += over ? 1 : 0;
        fitted.push_back({.expiry = expiries->labels[key.first],
                          .term = terms->labels[key.second],
                          .at_money = volatility_at(fit.smile, 0.0),
                          .rho = fit.smile.slice.rho,
                          .psi = fit.smile.slice.psi,
                          .max_error = fit.max_error,
                          .beyond_tolerance = over,
                          .quotes = fit.quotes,
                          .worst_quote = worst_quote[key]});
    }
    std::ranges::sort(fitted, [](const auto& a, const auto& b) {
        return a.expiry == b.expiry ? a.term < b.term : a.expiry < b.expiry;
    });
    std::vector<mm::ir_vol_missing_cell> missing;
    for (const auto& [key, levels] : missing_levels)
        missing.push_back({.expiry = expiries->labels[key.first],
                           .term = terms->labels[key.second],
                           .missing_levels = levels});

    std::vector<datum::market_datum> datums;
    datums.reserve(points.size());
    for (const auto& point : points)
        datums.push_back(point_datum(series_datum,
                                     expiries->labels[point.expiry],
                                     terms->labels[point.term],
                                     ladder->distances[point.level]));

    ir_surface_build out;
    out.datums = std::move(datums);
    for (const auto& point : points) {
        out.values.push_back(point.volatility);
        out.grid.push_back({.expiry = expiries->labels[point.expiry],
                            .term = terms->labels[point.term],
                            .strike_level = ladder->labels[point.level],
                            .volatility = point.volatility});
    }
    out.fitted = std::move(fitted);
    out.missing = std::move(missing);
    out.violations = std::move(violations);
    out.max_cell_error = max_cell_error;
    out.cells_beyond_tolerance = cells_over_tolerance;
    out.excluded_quotes = quotes.excluded;
    out.pinned = std::move(pinned_targets);
    return out;
}

/// The surface a pass_through blueprint publishes: the source's quote at each point of the grid,
/// as it was quoted. A cap and floor surface is published so: its quotes are flat volatilities
/// at absolute strikes, which no smile is fitted to.
ir_surface_build
pass_through_surface(const context& ctx,
                     const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                     const datum::market_datum& series_datum,
                     time_point as_of) {
    if (series_datum.type() != datum::instrument_type::capfloor)
        throw std::invalid_argument("The blueprint " + blueprint.name +
                                    " passes its quotes through, which only a cap and floor "
                                    "surface does.");
    const auto maturities = tenor_ladder_from(blueprint.output_expiries, "maturity");
    if (!maturities)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + maturities.error() + ".");
    const auto* index_tenor = series_datum.get<datum::field::index_tenor>();
    if (!index_tenor || blueprint.output_terms != index_tenor->text())
        throw std::invalid_argument("The grid of " + blueprint.name + " names the term '" +
                                    blueprint.output_terms +
                                    "', and a cap surface's single term is its index tenor.");
    const auto ladder = cap_strike_ladder_from(blueprint.output_strike_levels);
    if (!ladder)
        throw std::invalid_argument("The grid of " + blueprint.name +
                                    " is refused: " + ladder.error() + ".");

    // A quote is found by its strike's value, so a source that spells 0.01 another way still
    // names the grid's strike. The match is exact: both sides are parsed from decimal text, and
    // the same decimal parses to the same double.
    std::map<std::pair<std::string, double>, double> quoted;
    for (const auto& obs : repository::market_observation_repository{}.read_as_of(
             ctx, blueprint.source_series_id, as_of)) {
        const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
        const auto value = ores::platform::numeric::parse_double(obs.value);
        const auto* term = named ? named->get<datum::field::term>() : nullptr;
        const auto* strike = named ? named->get<datum::field::strike_level>() : nullptr;
        const auto rate =
            strike ? ores::platform::numeric::parse_double(strike->text()) : std::nullopt;
        const auto* quote_tenor = named ? named->get<datum::field::index_tenor>() : nullptr;
        if (quote_tenor && quote_tenor->text() != index_tenor->text()) {
            ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
                << "Skipping a quote of " << boost::uuids::to_string(blueprint.source_series_id)
                << " on the index tenor " << quote_tenor->text() << ", not " << index_tenor->text()
                << ": " << obs.oresmd_uri;
            continue;
        }
        if (!term || !rate || !value || !std::isfinite(*value)) {
            ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
                << "Skipping a quote of " << boost::uuids::to_string(blueprint.source_series_id)
                << " that does not read as a cap: " << obs.oresmd_uri << " = " << obs.value;
            continue;
        }
        quoted[{term->text(), *rate}] = *value;
    }
    if (quoted.empty())
        throw std::invalid_argument(
            "The source series " + boost::uuids::to_string(blueprint.source_series_id) + " of " +
            blueprint.name + " holds no cap quote at the as-of, so there is nothing to publish.");

    ir_surface_build out;
    for (const auto& maturity : maturities->labels) {
        std::vector<std::string> missing;
        for (std::size_t k = 0; k < ladder->size(); ++k) {
            const auto& strike = ladder->labels[k];
            const auto found = quoted.find({maturity, ladder->distances[k]});
            if (found == quoted.end()) {
                missing.push_back(strike);
                continue;
            }
            std::vector<datum::field_value> coordinates;
            for (const auto& [f, text] : {std::pair{datum::field::term, maturity},
                                          std::pair{datum::field::strike_level, strike}}) {
                auto parsed = datum::parse_value(f, text);
                if (!parsed)
                    throw std::invalid_argument("The cap point " + maturity + " " + strike + ": " +
                                                parsed.error() + ".");
                coordinates.push_back({f, std::move(*parsed)});
            }
            auto point = datum::datum_at(series_datum, coordinates);
            if (!point)
                throw std::invalid_argument("The cap point " + maturity + " " + strike + ": " +
                                            point.error() + ".");
            out.datums.push_back(std::move(*point));
            out.values.push_back(found->second);
            out.grid.push_back({.expiry = maturity,
                                .term = blueprint.output_terms,
                                .strike_level = strike,
                                .volatility = found->second});
        }
        if (!missing.empty())
            out.missing.push_back(
                {.expiry = maturity, .term = blueprint.output_terms, .missing_levels = missing});
    }
    if (out.datums.empty())
        throw std::invalid_argument("No point of " + blueprint.name +
                                    " is quoted at the as-of: the source quotes none of the "
                                    "grid's maturities at its strikes.");
    return out;
}
}

boost::uuids::uuid ir_vol_calibration_id_of(const boost::uuids::uuid& blueprint_id,
                                            std::chrono::system_clock::time_point as_of) {
    static const auto calibration_namespace =
        boost::uuids::string_generator{}("8f0e2a75-3c41-4b6f-9d0a-6b1f2c7e5d93");
    const auto micros =
        std::chrono::duration_cast<std::chrono::microseconds>(as_of.time_since_epoch()).count();
    return boost::uuids::name_generator_sha1(calibration_namespace)(
        boost::uuids::to_string(blueprint_id) + "@" + std::to_string(micros));
}

mm::calibrate_ir_vol_surface_response
ir_vol_surface_calibration_service::calibrate(const context& ctx,
                                              const mm::calibrate_ir_vol_surface_request& req) {
    mm::calibrate_ir_vol_surface_response out;
    try {
        const auto party = ores::service::messaging::session_party(ctx, "A surface");
        const auto as_of = std::chrono::floor<std::chrono::microseconds>(req.as_of);
        if (as_of == time_point{})
            throw std::invalid_argument(
                "Name the as-of instant the calibration reads the market at.");

        const auto blueprints =
            refdata_repo::ir_vol_surface_blueprint_repository{}.read_latest(ctx, req.blueprint_id);
        if (blueprints.empty())
            throw std::invalid_argument("No interest rate volatility surface blueprint " +
                                        req.blueprint_id + " is visible to your party.");
        auto blueprint = blueprints.front();
        if (!names_ir_vol_blueprint(req.blueprint_id, blueprint.id))
            throw std::invalid_argument("The recipe is not the blueprint the calibration names.");
        if (blueprint.party_id != party)
            throw std::invalid_argument(
                "The blueprint " + blueprint.name +
                " belongs to another party, and a party calibrates its own.");
        if (blueprint.source_series_id == blueprint.output_series_id)
            throw std::invalid_argument("The blueprint " + blueprint.name +
                                        " reads and writes one series, and a calibration cannot "
                                        "write its surface over the quotes it read.");

        // A source switch that stands is read in place of the blueprint's source, so the fit,
        // its refusals and the lineage of every point name the series the quotes came from. The
        // guard above holds for the chosen series too, because switched_source_of refuses the
        // output series.
        bool switched = false;
        for (const auto& r : standing_surface_resolutions(ctx, blueprint.id, as_of)) {
            if (r.resolution_kind != "switch_source")
                continue;
            if (switched)
                throw std::invalid_argument("Two source switches stand for " + blueprint.name +
                                            " at this as-of, and a calibration reads one source. "
                                            "Withdraw one of them.");
            switched = true;
            const auto chosen = switched_source_of(ctx, blueprint, r.target);
            if (!chosen)
                throw std::invalid_argument("The source switch " + boost::uuids::to_string(r.id) +
                                            " cannot be applied: " + chosen.error());
            blueprint.source_series_id = *chosen;
        }

        // A published surface never changes: its grid is what the publish authorised, and a
        // reader at that as-of is served the observations it wrote. A calibration that
        // rewrote them would change a published set without a decision, so it is refused.
        for (const auto& published :
             repository::ir_vol_surface_publish_repository{}.read_published_for_blueprint(
                 ctx, blueprint.id))
            if (published.as_of == as_of)
                throw std::invalid_argument(
                    "The surface of " + blueprint.name +
                    " as of this instant is published, and a published surface never changes. "
                    "Calibrate at a new as-of.");

        auto series_rows = repository::market_series_repository{}.read_latest(
            ctx, boost::uuids::to_string(blueprint.output_series_id));
        if (series_rows.empty())
            throw std::invalid_argument("The output series of " + blueprint.name +
                                        " is not stored.");
        auto output_series = series_rows.front();
        const auto series_datum = datum::oresmd_uri_codec::read(output_series.oresmd_uri);
        if (!series_datum || !series_datum->is_series())
            throw std::invalid_argument("The output series of " + blueprint.name + ", " +
                                        output_series.oresmd_uri + ", is not a series URI.");
        const bool claimed = output_series.derivation_kind == "IR_VOL_SURFACE_CALIBRATION" &&
                             output_series.derivation_config_id == blueprint.id;
        if (output_series.derivation_kind != "OBSERVED" && !claimed)
            throw std::invalid_argument("The output series of " + blueprint.name +
                                        " is derived by " + output_series.derivation_kind +
                                        ", and only its own blueprint writes a surface into it.");

        auto built = rolls_forward(ctx, blueprint.id, as_of) ?
                         rolled_surface(ctx, blueprint, as_of) :
                     blueprint.smile_model == "pass_through" ?
                         pass_through_surface(ctx, blueprint, *series_datum, as_of) :
                     blueprint.smile_model == "normal_essvi" ?
                         fit_surface(ctx, blueprint, *series_datum, as_of) :
                         throw std::invalid_argument(
                             "The blueprint " + blueprint.name + " names the smile model '" +
                             blueprint.smile_model + "', which no calibration fits.");
        apply_overrides(ctx, blueprint, *series_datum, as_of, built);
        const auto& datums = built.datums;

        const auto writer = ores::service::messaging::delegated_actor(ctx);
        // The lineage's two JSON columns go through the one codec, so a value that needs escaping
        // is escaped and the shape is the codec's rather than a hand-rolled array.
        const auto source_series_ids = ores::utility::codec::json::write(
            std::vector<std::string>{boost::uuids::to_string(blueprint.source_series_id)});
        const auto source_weights = ores::utility::codec::json::write(std::vector<double>{1.0});

        const auto source_rows = repository::market_series_repository{}.read_latest(
            ctx, boost::uuids::to_string(blueprint.source_series_id));
        if (source_rows.empty())
            throw std::invalid_argument("The source series of " + blueprint.name +
                                        " is not stored.");
        const std::vector<std::string> source_measures{source_rows.front().probability_measure};
        const std::string measure(ores::marketdata::core::fitted_measure(source_measures));

        // The candidate is one act: a grid without its lineage or its record would be a surface
        // nobody can trace.
        ores::database::repository::unit_of_work uow(ctx);
        const auto& tx = uow.ctx();
        if (!claimed || output_series.probability_measure != measure) {
            output_series.derivation_kind = "IR_VOL_SURFACE_CALIBRATION";
            output_series.derivation_config_id = blueprint.id;
            output_series.derivation_config_version = blueprint.version;
            output_series.probability_measure = measure;
            output_series.modified_by = writer;
            output_series.performed_by = ctx.service_account();
            output_series.change_reason_code = "system.derived_series";
            output_series.change_commentary =
                claimed ? "The measure of the quotes interest rate volatility surface blueprint " +
                              blueprint.name + " was fitted to" :
                          "Claimed by interest rate volatility surface blueprint " + blueprint.name;
            repository::market_series_repository{}.write(tx, output_series);
        }

        boost::uuids::random_generator uuid_gen;
        repository::observation_lineage_repository lineage_repo;
        std::vector<std::string> uris;
        uris.reserve(datums.size());
        for (const auto& d : datums) {
            const auto written = datum::oresmd_uri_codec::write(d);
            if (!written)
                throw std::invalid_argument("A point of the surface of " + blueprint.name +
                                            " has no URI: " + written.error() + ".");
            uris.push_back(*written);
        }
        std::vector<repository::observation_lineage_repository::point_key> keys;
        keys.reserve(uris.size());
        for (const auto& uri : uris)
            keys.push_back({as_of, uri});
        const auto stored_lineage =
            lineage_repo.read_latest_for_points(tx, blueprint.output_series_id, keys);
        std::map<std::string, boost::uuids::uuid> lineage_of;
        for (const auto& row : stored_lineage)
            lineage_of.emplace(row.oresmd_uri, row.id);

        std::vector<domain::market_observation> observations;
        std::vector<domain::observation_lineage> lineages;
        observations.reserve(datums.size());
        lineages.reserve(datums.size());
        for (std::size_t i = 0; i < datums.size(); ++i) {
            const auto& uri = uris[i];
            domain::market_observation obs;
            obs.id = uuid_gen();
            obs.tenant_id = ctx.tenant_id();
            obs.party_id = blueprint.party_id;
            obs.series_id = blueprint.output_series_id;
            obs.observation_datetime = as_of;
            obs.oresmd_uri = uri;
            obs.value = std::format("{:.17g}", built.values[i]);
            obs.source = "ir_vol_surface_calibration:" + boost::uuids::to_string(blueprint.id);
            obs.feed_id = domain::catalogue_ids::ore_derived_feed_id();
            observations.push_back(std::move(obs));

            const auto existing = lineage_of.find(uri);
            domain::observation_lineage lin;
            lin.tenant_id = ctx.tenant_id();
            lin.id = existing != lineage_of.end() ? existing->second : uuid_gen();
            lin.party_id = blueprint.party_id;
            lin.series_id = blueprint.output_series_id;
            lin.observation_datetime = as_of;
            lin.oresmd_uri = uri;
            lin.derivation_config_id = blueprint.id;
            lin.derivation_config_version = blueprint.version;
            lin.source_as_of = as_of;
            lin.source_series_ids = source_series_ids;
            lin.source_weights = source_weights;
            lin.modified_by = writer;
            lin.performed_by = ctx.service_account();
            lin.change_reason_code = "system.surface_calibration";
            lin.change_commentary =
                "Interest rate volatility surface calibration of " + blueprint.name;
            lineages.push_back(std::move(lin));
        }
        repository::market_observation_repository{}.insert(tx, observations);
        series_shape_writer::declare(tx,
                                     *series_datum,
                                     blueprint.output_series_id,
                                     blueprint.party_id,
                                     datums,
                                     series_shape_writer::term_check::against_reference_tenors);
        ores::marketdata::service::observation_lineage_service(tx).save_observation_lineages(
            lineages);

        domain::ir_vol_surface_calibration record;
        record.tenant_id = ctx.tenant_id();
        record.id = ir_vol_calibration_id_of(blueprint.id, as_of);
        record.blueprint_id = blueprint.id;
        record.as_of = as_of;
        record.party_id = blueprint.party_id;
        record.blueprint_version = blueprint.version;
        record.output_series_id = blueprint.output_series_id;
        record.smile_model = blueprint.smile_model;
        record.expiry_interpolation = blueprint.expiry_interpolation;
        record.max_cell_error = built.max_cell_error;
        record.cells_beyond_tolerance = built.cells_beyond_tolerance;
        record.cell_fits = ores::utility::codec::json::write(built.fitted);
        record.violations = ores::utility::codec::json::write(built.violations);
        record.missing_cells = ores::utility::codec::json::write(built.missing);
        record.modified_by = writer;
        record.performed_by = ctx.service_account();
        record.change_reason_code = "system.surface_calibration";
        record.change_commentary =
            built.rolled_from ?
                "Interest rate volatility surface of " + blueprint.name +
                    " rolled forward from the surface published as of " +
                    ores::platform::time::datetime::to_iso8601_utc(*built.rolled_from) :
                "Interest rate volatility surface calibration of " + blueprint.name;
        repository::ir_vol_surface_calibration_repository{}.write(tx, record);
        uow.commit();

        out.grid = built.grid;
        out.cells = built.fitted;
        out.missing = built.missing;
        out.violations = built.violations;
        out.success = true;
        out.message = std::format(
            "Calibrated {} at {} point(s) of which {} cell(s) were quoted; the largest cell error "
            "is {:.6g} and {} condition(s) are broken.",
            blueprint.name,
            datums.size(),
            out.cells.size(),
            built.max_cell_error,
            out.violations.size());
        out.calibration_id = boost::uuids::to_string(record.id);
        out.blueprint_name = blueprint.name;
        out.blueprint_version = blueprint.version;
        out.as_of = as_of;
        out.max_cell_error = built.max_cell_error;
        out.cells_beyond_tolerance = built.cells_beyond_tolerance;
        out.excluded_quotes = built.excluded_quotes;
        out.rolled_forward_from = built.rolled_from;
        out.overridden_points = built.overridden;
        out.pinned_parameters = built.pinned;
        out.source_series_id = boost::uuids::to_string(blueprint.source_series_id);
        out.output_series = output_series.oresmd_uri;
        if (built.rolled_from)
            out.message = std::format(
                "Rolled {} forward: wrote the {} point(s) of the surface published as of {}.",
                blueprint.name,
                datums.size(),
                ores::platform::time::datetime::to_iso8601_utc(*built.rolled_from));
        ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::info) << out.message;
        // A swaption pricer reads the money of every cell, so a cell without it fails each trade
        // that reads the surface; a cap pricer reads the strikes it has. Either way the line
        // names each cell with one phrase, so a search of the log finds every surface that went
        // out short, and it warns where a pricer will refuse it.
        if (!out.missing.empty()) {
            std::string cells;
            bool money = false;
            for (const auto& cell : out.missing) {
                std::string levels;
                for (const auto& level : cell.missing_levels) {
                    levels += (levels.empty() ? "" : " ") + level;
                    money = money || level == "ATM";
                }
                cells += std::format(
                    "{}{}x{} [{}]", cells.empty() ? "" : ", ", cell.expiry, cell.term, levels);
            }
            ORES_LOG_SEV(ir_vol_calibration_log(),
                         money ? ores::logging::warn : ores::logging::info)
                << std::format("Surface {} lacks quotes for {} cell(s) at {}: {}",
                               blueprint.name,
                               out.missing.size(),
                               ores::platform::time::datetime::to_iso8601_utc(as_of),
                               cells);
        }
    } catch (const std::exception& e) {
        out = {};
        out.success = false;
        out.message = e.what();
        ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::warn)
            << "Calibration refused: " << e.what();
    }
    return out;
}

}
