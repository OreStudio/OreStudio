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
#include "ores.platform/numeric/floating_point.hpp"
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
#include <stdexcept>
#include <utility>
#include <vector>

namespace ores::marketdata::service::app {

namespace {

namespace mm = ores::marketdata::messaging;
namespace refdata_repo = ores::refdata::repository;
using time_point = std::chrono::system_clock::time_point;
using context = ores::database::context;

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
};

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

ir_vol_surface_quotes
read_ir_vol_quotes(const context& ctx, const boost::uuids::uuid& series_id, time_point as_of) {
    ir_vol_surface_quotes out;
    for (const auto& obs :
         repository::market_observation_repository{}.read_as_of(ctx, series_id, as_of)) {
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
        out.by_cell[{expiry->text(), term->text()}].by_distance[*distance] = *value;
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
        const auto& blueprint = blueprints.front();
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

        const auto rule = interpolation_rule_named(blueprint.expiry_interpolation);
        if (!rule)
            throw std::invalid_argument(
                "The blueprint " + blueprint.name + " joins its expiries by '" +
                blueprint.expiry_interpolation + "', which no interpolation rule states.");
        if (blueprint.smile_model != "normal_skew")
            throw std::invalid_argument("The blueprint " + blueprint.name +
                                        " fits the smile model '" + blueprint.smile_model +
                                        "', and this calibration fits normal_skew.");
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

        const auto quotes = read_ir_vol_quotes(ctx, blueprint.source_series_id, as_of);
        if (quotes.by_cell.empty())
            throw std::invalid_argument(
                "The source series " + boost::uuids::to_string(blueprint.source_series_id) +
                " of " + blueprint.name +
                " holds no swaption quote at the as-of, so there is nothing "
                "to fit.");

        // The cell of the grid a quote belongs to is named by the blueprint's own labels, so a
        // quote the grid does not name is another surface's and is not read.
        std::vector<mm::ir_vol_cell_fit> fitted;
        std::map<std::pair<std::size_t, std::size_t>, std::vector<std::string>> missing_levels;
        std::map<std::pair<std::size_t, std::size_t>, ir_vol_cell_fit> fits;
        for (std::size_t i = 0; i < expiries->size(); ++i) {
            for (std::size_t j = 0; j < terms->size(); ++j) {
                const auto quoted = quotes.by_cell.find({expiries->labels[i], terms->labels[j]});
                const ir_vol_cell_quotes empty;
                const auto fit =
                    fit_cell(quoted == quotes.by_cell.end() ? empty : quoted->second, *ladder);
                if (!fit.fitted) {
                    missing_levels[{i, j}] = fit.missing_levels;
                    continue;
                }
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
                const auto lower = std::ranges::find_if(pillars, [&](std::size_t p) {
                    return expiries->years[p] <= expiries->years[i];
                });
                const auto upper = std::ranges::find_if(pillars, [&](std::size_t p) {
                    return expiries->years[p] >= expiries->years[i];
                });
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
        for (const auto& [key, fit] : fits)
            for (const auto& v : wing_violations(
                     expiries->labels[key.first], terms->labels[key.second], fit.smile, *ladder))
                violations.push_back({.kind = v.kind,
                                      .expiry = v.expiry,
                                      .term = v.term,
                                      .strike_level = v.level,
                                      .description = v.description});
        for (std::size_t j = 0; j < terms->size(); ++j) {
            for (std::size_t k = 0; k < ladder->size(); ++k) {
                std::vector<ir_vol_expiry_point> by_expiry;
                for (const auto& point : points)
                    if (point.term == j && point.level == k)
                        by_expiry.push_back({.expiry = expiries->labels[point.expiry],
                                             .years = expiries->years[point.expiry],
                                             .volatility = point.volatility});
                for (const auto& v :
                     calendar_violations(terms->labels[j], ladder->labels[k], by_expiry))
                    violations.push_back({.kind = v.kind,
                                          .expiry = v.expiry,
                                          .term = v.term,
                                          .strike_level = v.level,
                                          .description = v.description});
            }
        }

        double max_cell_error = 0.0;
        int cells_over_tolerance = 0;
        for (const auto& [key, fit] : fits) {
            const bool over = fit.max_error > cell_tolerance;
            max_cell_error = std::max(max_cell_error, fit.max_error);
            cells_over_tolerance += over ? 1 : 0;
            fitted.push_back({.expiry = expiries->labels[key.first],
                              .term = terms->labels[key.second],
                              .at_money = fit.smile.at_money,
                              .skew = fit.smile.skew,
                              .max_error = fit.max_error,
                              .beyond_tolerance = over,
                              .quotes = fit.quotes});
        }
        std::ranges::sort(fitted, [](const auto& a, const auto& b) {
            return a.expiry == b.expiry ? a.term < b.term : a.expiry < b.expiry;
        });
        std::vector<mm::ir_vol_missing_cell> missing;
        for (const auto& [key, levels] : missing_levels)
            missing.push_back({.expiry = expiries->labels[key.first],
                               .term = terms->labels[key.second],
                               .missing_levels = levels});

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

        std::vector<datum::market_datum> datums;
        datums.reserve(points.size());
        for (const auto& point : points)
            datums.push_back(point_datum(*series_datum,
                                         expiries->labels[point.expiry],
                                         terms->labels[point.term],
                                         ladder->distances[point.level]));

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
        observations.reserve(points.size());
        lineages.reserve(points.size());
        for (std::size_t i = 0; i < points.size(); ++i) {
            const auto& uri = uris[i];
            domain::market_observation obs;
            obs.id = uuid_gen();
            obs.tenant_id = ctx.tenant_id();
            obs.party_id = blueprint.party_id;
            obs.series_id = blueprint.output_series_id;
            obs.observation_datetime = as_of;
            obs.oresmd_uri = uri;
            obs.value = std::format("{:.17g}", points[i].volatility);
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
        record.max_cell_error = max_cell_error;
        record.cells_beyond_tolerance = cells_over_tolerance;
        record.cell_fits = ores::utility::codec::json::write(fitted);
        record.violations = ores::utility::codec::json::write(violations);
        record.missing_cells = ores::utility::codec::json::write(missing);
        record.modified_by = writer;
        record.performed_by = ctx.service_account();
        record.change_reason_code = "system.surface_calibration";
        record.change_commentary =
            "Interest rate volatility surface calibration of " + blueprint.name;
        repository::ir_vol_surface_calibration_repository{}.write(tx, record);
        uow.commit();

        for (auto& point : points)
            out.grid.push_back({.expiry = expiries->labels[point.expiry],
                                .term = terms->labels[point.term],
                                .strike_level = ladder->labels[point.level],
                                .volatility = point.volatility});
        out.cells = std::move(fitted);
        out.missing = std::move(missing);
        out.violations = std::move(violations);
        out.success = true;
        out.message = std::format(
            "Calibrated {} at {} point(s) of which {} cell(s) were quoted; the largest cell error "
            "is {:.6g} and {} condition(s) are broken.",
            blueprint.name,
            points.size(),
            out.cells.size(),
            max_cell_error,
            out.violations.size());
        out.calibration_id = boost::uuids::to_string(record.id);
        out.blueprint_name = blueprint.name;
        out.blueprint_version = blueprint.version;
        out.as_of = as_of;
        out.max_cell_error = max_cell_error;
        out.cells_beyond_tolerance = cells_over_tolerance;
        ORES_LOG_SEV(ir_vol_calibration_log(), ores::logging::info) << out.message;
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
