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
#include "ores.marketdata.service/app/fx_vol_surface_calibration_service.hpp"
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/pq/store_error.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/domain/catalogue_ids.hpp"
#include "ores.marketdata.api/domain/fx_vol_surface_calibration.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/observation_lineage.hpp"
#include "ores.marketdata.core/classification/fitted_measure.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_calibration_repository.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.marketdata.core/service/observation_lineage_service.hpp"
#include "ores.marketdata.core/service/series_shape_writer.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.marketdata.service/app/fx_forward_publication_kind.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_calibration_plan.hpp"
#include "ores.marketdata.service/app/publication_kind_codes.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/surface_resolution_record.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/fx_option_convention_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_source_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <format>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <stdexcept>
#include <thread>
#include <vector>

namespace ores::marketdata::service::app {

namespace {

namespace mm = ores::marketdata::messaging;
namespace qs = ores::analytics::quant::service;
namespace refdata_msg = ores::refdata::messaging;
namespace refdata_repo = ores::refdata::repository;
using time_point = std::chrono::system_clock::time_point;
using context = ores::database::context;

auto& calibration_log() {
    static auto instance = ores::logging::make_logger(
        "ores.marketdata.service.app.fx_vol_surface_calibration_service");
    return instance;
}

/// Whether the identifier a request states is the blueprint's own.
///
/// The request carries the identifier as text, and two spellings name one
/// blueprint: an upper-case one, or one written with braces. The comparison is
/// of what the text names rather than of how it spells it, so a caller that
/// spells it another way is answered about the blueprint it named.
bool names_blueprint(const std::string& stated, const boost::uuids::uuid& blueprint_id) {
    if (stated.empty())
        return false;
    try {
        return boost::uuids::string_generator{}(stated) == blueprint_id;
    } catch (const std::exception&) {
        return false;
    }
}

surface_calibration_recipe
read_recipe(const context& ctx, const std::string& blueprint_id, const boost::uuids::uuid& party) {
    const auto blueprints =
        refdata_repo::fx_vol_surface_blueprint_repository{}.read_latest(ctx, blueprint_id);
    if (blueprints.empty())
        throw std::invalid_argument("No FX volatility surface blueprint " + blueprint_id +
                                    " is visible to your party.");
    surface_calibration_recipe recipe;
    recipe.blueprint = blueprints.front();
    if (recipe.blueprint.party_id != party)
        throw std::invalid_argument("The blueprint " + recipe.blueprint.name +
                                    " belongs to another party, and a party calibrates its own.");
    // One blueprint's pillars, read through the filter the store applies, so a
    // calibration costs what this blueprint holds.
    refdata_msg::fx_vol_surface_pillars_filter pillars_of_the_blueprint;
    pillars_of_the_blueprint.blueprint_id = recipe.blueprint.id;
    recipe.pillars = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return refdata_repo::fx_vol_surface_pillar_repository{}.read_latest(
            ctx, offset, limit, {}, pillars_of_the_blueprint);
    });
    std::set<boost::uuids::uuid> pillar_ids;
    for (const auto& p : recipe.pillars)
        pillar_ids.insert(p.id);
    if (!pillar_ids.empty()) {
        refdata_msg::fx_vol_surface_pillar_sources_filter sources_of_those_pillars;
        sources_of_those_pillars.pillar_id_one_of =
            std::vector<boost::uuids::uuid>(pillar_ids.begin(), pillar_ids.end());
        recipe.sources = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
            return refdata_repo::fx_vol_surface_pillar_source_repository{}.read_latest(
                ctx, offset, limit, {}, sources_of_those_pillars);
        });
    }
    const auto conventions = refdata_repo::fx_option_convention_repository{}.read_latest(
        ctx, recipe.blueprint.fx_option_convention_id);
    if (!conventions.empty())
        recipe.convention = conventions.front();
    return recipe;
}

surface_forward_set
read_forwards(const context& ctx, const surface_calibration_recipe& recipe, time_point as_of) {
    const auto pair =
        recipe.blueprint.base_currency_code + "/" + recipe.blueprint.quote_currency_code;
    const auto set = fx_forward_published_reader::read(ctx, {.pair_code = pair, .as_of = as_of});
    if (!set.success)
        throw std::invalid_argument("The forwards of " + pair + ": " + set.message +
                                    " A surface reads its forwards from a published set, which "
                                    "needs the published funding curves of both currencies.");
    surface_forward_set published{.publish_id = set.publish_id,
                                  .spot = set.spot_rate,
                                  .spot_date = set.spot_date,
                                  .points = {}};
    for (const auto& row : set.rows)
        published.points.push_back({.tenor = row.tenor,
                                    .value_date = row.value_date,
                                    .base_discount = row.base_discount,
                                    .quote_discount = row.quote_discount});
    // The published set discounts from its as-of and quotes ON before spot; a surface is
    // struck against a spot-starting market, so the set is rebased at its spot date here.
    const auto anchored = spot_starting(published);
    if (!anchored)
        throw std::invalid_argument("The forwards of " + pair + ": " + anchored.error() + ".");
    return *anchored;
}

surface_series_quotes
read_quotes(const context& ctx, const boost::uuids::uuid& series_id, time_point as_of) {
    surface_series_quotes out;
    for (const auto& obs :
         repository::market_observation_repository{}.read_as_of(ctx, series_id, as_of)) {
        const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
        if (!named)
            continue;
        const auto* expiry = named->get<datum::field::expiry>();
        const auto* label = named->get<datum::field::strike_label>();
        const auto value = ores::platform::numeric::parse_double(obs.value);
        if (!expiry || !label || !value || !std::isfinite(*value))
            continue;
        out[{expiry->text(), label->text()}] = *value;
    }
    return out;
}

/// The point of the output series a grid point is written as.
datum::market_datum grid_datum(const datum::market_datum& series,
                               const qs::ssvi_grid_point& point) {
    const auto expiry = datum::term::parse(point.expiry_id);
    const auto strike = datum::strike::parse(point.strike_id);
    if (!expiry || !strike)
        throw std::invalid_argument("The grid point " + point.expiry_id + " " + point.strike_id +
                                    " is not a term and a strike.");
    auto d = datum::datum_at(series,
                             {{datum::field::expiry, datum::value(*expiry)},
                              {datum::field::strike, datum::value(*strike)}});
    if (!d)
        throw std::invalid_argument("The output series names no point " + point.expiry_id + " " +
                                    point.strike_id + ": " + d.error());
    return std::move(*d);
}

std::string json_strings(const std::vector<std::string>& items) {
    std::string out = "[";
    for (std::size_t i = 0; i < items.size(); ++i)
        out += (i > 0 ? ",\"" : "\"") + items[i] + "\"";
    return out + "]";
}

std::string json_numbers(const std::vector<double>& items) {
    std::string out = "[";
    for (std::size_t i = 0; i < items.size(); ++i)
        out += (i > 0 ? "," : "") + std::format("{:.17g}", items[i]);
    return out + "]";
}

std::string to_string(qs::ssvi_arbitrage_kind kind) {
    return kind == qs::ssvi_arbitrage_kind::calendar ? "calendar" : "butterfly";
}

}

boost::uuids::uuid calibration_id_of(const boost::uuids::uuid& blueprint_id,
                                     std::chrono::system_clock::time_point as_of) {
    static const auto calibration_namespace =
        boost::uuids::string_generator{}("5a3c8e42-8a29-48ee-9953-c76a29a3c6ca");
    const auto micros =
        std::chrono::duration_cast<std::chrono::microseconds>(as_of.time_since_epoch()).count();
    return boost::uuids::name_generator_sha1(calibration_namespace)(
        boost::uuids::to_string(blueprint_id) + "@" + std::to_string(micros));
}

std::vector<surface_calibration_recipe>
fx_vol_surface_calibration_service::read_party_recipes(const context& ctx) {
    const auto party = ores::service::messaging::session_party(ctx, "A surface");
    const auto blueprints = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return refdata_repo::fx_vol_surface_blueprint_repository{}.read_latest(ctx, offset, limit);
    });

    std::vector<surface_calibration_recipe> recipes;
    std::map<boost::uuids::uuid, std::size_t> recipe_of;
    std::vector<boost::uuids::uuid> blueprint_ids;
    std::vector<std::string> convention_ids;
    for (const auto& blueprint : blueprints) {
        if (blueprint.party_id != party)
            continue;
        recipe_of.emplace(blueprint.id, recipes.size());
        blueprint_ids.push_back(blueprint.id);
        convention_ids.push_back(blueprint.fx_option_convention_id);
        surface_calibration_recipe recipe;
        recipe.blueprint = blueprint;
        recipes.push_back(std::move(recipe));
    }
    if (recipes.empty())
        return recipes;

    refdata_msg::fx_vol_surface_pillars_filter pillars_of_the_party;
    pillars_of_the_party.blueprint_id_one_of = blueprint_ids;
    const auto pillars = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return refdata_repo::fx_vol_surface_pillar_repository{}.read_latest(
            ctx, offset, limit, {}, pillars_of_the_party);
    });
    std::vector<boost::uuids::uuid> pillar_ids;
    pillar_ids.reserve(pillars.size());
    for (const auto& pillar : pillars) {
        pillar_ids.push_back(pillar.id);
        if (const auto found = recipe_of.find(pillar.blueprint_id); found != recipe_of.end())
            recipes[found->second].pillars.push_back(pillar);
    }
    if (!pillar_ids.empty()) {
        refdata_msg::fx_vol_surface_pillar_sources_filter sources_of_the_party;
        sources_of_the_party.pillar_id_one_of = pillar_ids;
        const auto sources = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
            return refdata_repo::fx_vol_surface_pillar_source_repository{}.read_latest(
                ctx, offset, limit, {}, sources_of_the_party);
        });
        // A source belongs to the pillar it names, and the recipe it belongs to
        // is the pillar's: one index answers for both.
        std::map<boost::uuids::uuid, std::size_t> recipe_of_pillar;
        for (std::size_t i = 0; i < recipes.size(); ++i)
            for (const auto& pillar : recipes[i].pillars)
                recipe_of_pillar.emplace(pillar.id, i);
        for (const auto& source : sources)
            if (const auto found = recipe_of_pillar.find(source.pillar_id);
                found != recipe_of_pillar.end())
                recipes[found->second].sources.push_back(source);
    }

    std::ranges::sort(convention_ids);
    convention_ids.erase(std::unique(convention_ids.begin(), convention_ids.end()),
                         convention_ids.end());
    std::map<std::string, refdata::domain::fx_option_convention> convention_of;
    for (const auto& convention :
         refdata_repo::fx_option_convention_repository{}.read_latest(ctx, convention_ids))
        convention_of.emplace(convention.id, convention);
    for (auto& recipe : recipes)
        if (const auto found = convention_of.find(recipe.blueprint.fx_option_convention_id);
            found != convention_of.end())
            recipe.convention = found->second;
    return recipes;
}

std::map<boost::uuids::uuid, surface_series_quotes>
fx_vol_surface_calibration_service::read_party_quotes(const context& ctx, time_point as_of) {
    std::map<boost::uuids::uuid, surface_series_quotes> quotes;
    for (const auto& obs : repository::market_observation_repository{}.read_as_of_all(ctx, as_of)) {
        const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
        if (!named)
            continue;
        // The snapshot holds every series the party sees, and only a surface's
        // point carries an expiry and a strike: a series that holds neither is
        // another datum and is skipped, not asked for a field it cannot have.
        if (!named->holds(datum::field::expiry) || !named->holds(datum::field::strike_label))
            continue;
        const auto* expiry = named->get<datum::field::expiry>();
        const auto* label = named->get<datum::field::strike_label>();
        const auto value = ores::platform::numeric::parse_double(obs.value);
        if (!expiry || !label || !value || !std::isfinite(*value))
            continue;
        quotes[obs.series_id][{expiry->text(), label->text()}] = *value;
    }
    return quotes;
}

mm::calibrate_fx_vol_surface_response
fx_vol_surface_calibration_service::calibrate(const context& ctx,
                                              const mm::calibrate_fx_vol_surface_request& req) {
    // The gather is this call's and not the fit's, and it fails the same way: a
    // session without a party or a blueprint the catalogue does not hold is an
    // answer the caller reads, because the caller is a handler that replies
    // with what it is given rather than catching what it is thrown.
    mm::calibrate_fx_vol_surface_response out;
    try {
        const auto party = ores::service::messaging::session_party(ctx, "A surface");
        const auto as_of = std::chrono::floor<std::chrono::microseconds>(req.as_of);
        const auto recipe = read_recipe(ctx, req.blueprint_id, party);
        std::map<boost::uuids::uuid, surface_series_quotes> quotes;
        for (const auto& source : recipe.sources)
            if (!quotes.contains(source.market_series_id))
                quotes.emplace(source.market_series_id,
                               read_quotes(ctx, source.market_series_id, as_of));
        return calibrate_from(ctx, recipe, quotes, req);
    } catch (const std::exception& e) {
        out.success = false;
        out.message = e.what();
    }
    return out;
}

namespace {

/// One surface of a batch, from its recipe to the rows of its candidate.
struct batch_surface final {
    const surface_calibration_recipe* recipe = nullptr;
    /// Why the surface left the batch, once it has.
    std::optional<std::string> refused;
    surface_forward_set forwards;
    prepared_surface_calibration prepared;
    mm::calibrate_fx_vol_surface_response out;
    /// The output series, where the candidate is the first to claim it.
    std::optional<domain::market_series> claim;
    std::optional<datum::market_datum> series_datum;
    std::vector<datum::market_datum> datums;
    std::vector<domain::market_observation> observations;
    std::vector<domain::observation_lineage> lineages;
    domain::fx_vol_surface_calibration record;
    /// The as-of of the published surface a roll forward writes again; such a surface is not
    /// fitted, and its rows are built when it is gathered.
    std::optional<time_point> rolled_from;
};

/// The most attempts one call on the store gets when the store makes it wait for a connection:
/// a pool that is full for a moment is not a surface that cannot be calibrated.
constexpr int store_attempts = 3;

/// Calls @p call, and again when the store refused it with an error worth offering again.
template <class Call>
auto offered_again(Call&& call) {
    for (int attempt = 1;; ++attempt) {
        try {
            return call();
        } catch (const ores::database::pq::store_error& e) {
            if (!e.retryable() || attempt >= store_attempts)
                throw;
            std::this_thread::sleep_for(std::chrono::milliseconds{200 * attempt});
        }
    }
}

double seconds_since(std::chrono::steady_clock::time_point started) {
    return std::chrono::duration<double>(std::chrono::steady_clock::now() - started).count();
}

/**
 * @brief Builds the candidate a roll forward writes: the last surface published before the
 * as-of, point for point, at the new as-of, with the published calibration's fit.
 *
 * A party whose quotes give no sound surface publishes the last one again, and the publish
 * approval decides it as it decides a fitted one. Each point's lineage names the output series
 * at the published as-of, which is where its value came from.
 */
void gather_rolled(const context& ctx,
                   batch_surface& surface,
                   const std::vector<domain::fx_vol_surface_publish>& published_sets,
                   time_point as_of) {
    const auto& blueprint = surface.recipe->blueprint;
    const domain::fx_vol_surface_publish* last = nullptr;
    for (const auto& set : published_sets)
        if (set.as_of < as_of && (!last || set.as_of > last->as_of))
            last = &set;
    if (!last)
        throw std::invalid_argument("No surface of " + blueprint.name +
                                    " is published before the as-of, so there is none to roll "
                                    "forward.");
    if (last->output_series_id != blueprint.output_series_id)
        throw std::invalid_argument("The last published surface of " + blueprint.name +
                                    " was written to another output series, so it cannot be "
                                    "rolled forward into this one.");
    const auto calibrations = offered_again([&] {
        return repository::fx_vol_surface_calibration_repository{}.read_latest(
            ctx, boost::uuids::to_string(last->calibration_id));
    });
    if (calibrations.empty())
        throw std::invalid_argument("The calibration the last published surface of " +
                                    blueprint.name + " was made from is not stored.");
    const auto series_rows = offered_again([&] {
        return repository::market_series_repository{}.read_latest(
            ctx, boost::uuids::to_string(blueprint.output_series_id));
    });
    if (series_rows.empty())
        throw std::invalid_argument("The output series of " + blueprint.name + " is not stored.");
    auto series_datum = datum::oresmd_uri_codec::read(series_rows.front().oresmd_uri);
    if (!series_datum || !series_datum->is_series())
        throw std::invalid_argument("The output series of " + blueprint.name +
                                    " is not a series URI.");
    surface.series_datum.emplace(std::move(*series_datum));

    std::vector<domain::market_observation> published;
    for (const auto& obs : offered_again([&] {
             return repository::market_observation_repository{}.read_as_of(
                 ctx, last->output_series_id, last->as_of);
         }))
        if (obs.observation_datetime == last->as_of)
            published.push_back(obs);
    if (published.empty())
        throw std::invalid_argument("The last published surface of " + blueprint.name +
                                    " holds no point, so there is nothing to roll forward.");

    std::vector<repository::observation_lineage_repository::point_key> points;
    for (const auto& obs : published)
        points.push_back({as_of, obs.oresmd_uri});
    std::map<std::string, boost::uuids::uuid> annex_of;
    for (const auto& row : offered_again([&] {
             return repository::observation_lineage_repository{}.read_latest_for_points(
                 ctx, blueprint.output_series_id, points);
         }))
        annex_of.emplace(row.oresmd_uri, row.id);

    const auto writer = ores::service::messaging::delegated_actor(ctx);
    const auto source_series_ids =
        json_strings({boost::uuids::to_string(blueprint.output_series_id)});
    const auto source_weights = json_numbers({1.0});
    const auto from = ores::platform::time::datetime::to_iso8601_utc(last->as_of);
    auto& out = surface.out;
    boost::uuids::random_generator uuid_gen;
    for (const auto& point : published) {
        const auto named = datum::oresmd_uri_codec::read(point.oresmd_uri);
        if (!named)
            throw std::invalid_argument("The published point " + point.oresmd_uri +
                                        " is not an oresmd address.");
        surface.datums.push_back(*named);
        auto obs = point;
        obs.id = uuid_gen();
        obs.tenant_id = ctx.tenant_id();
        obs.observation_datetime = as_of;
        obs.source = "fx_vol_surface_calibration:" + boost::uuids::to_string(blueprint.id);
        obs.feed_id = domain::catalogue_ids::ore_derived_feed_id();
        surface.observations.push_back(std::move(obs));

        const auto* expiry = named->get<datum::field::expiry>();
        const auto* strike = named->get<datum::field::strike>();
        const auto value = ores::platform::numeric::parse_double(point.value);
        out.grid.push_back({.expiry = expiry ? expiry->text() : std::string{},
                            .strike = strike ? strike->text() : std::string{},
                            .log_moneyness = 0.0,
                            .volatility = value.value_or(0.0)});

        const auto existing = annex_of.find(point.oresmd_uri);
        domain::observation_lineage lin;
        lin.tenant_id = ctx.tenant_id();
        lin.id = existing != annex_of.end() ? existing->second : uuid_gen();
        lin.party_id = blueprint.party_id;
        lin.series_id = blueprint.output_series_id;
        lin.observation_datetime = as_of;
        lin.oresmd_uri = point.oresmd_uri;
        lin.derivation_config_id = blueprint.id;
        lin.derivation_config_version = blueprint.version;
        lin.source_as_of = last->as_of;
        lin.source_series_ids = source_series_ids;
        lin.source_weights = source_weights;
        lin.modified_by = writer;
        lin.performed_by = ctx.service_account();
        lin.change_reason_code = "system.surface_calibration";
        lin.change_commentary = "FX volatility surface " + blueprint.name +
                                " rolled forward from the surface published as of " + from;
        surface.lineages.push_back(std::move(lin));
    }

    auto& record = surface.record;
    record = calibrations.front();
    record.tenant_id = ctx.tenant_id();
    record.id = calibration_id_of(blueprint.id, as_of);
    record.version = 0;
    record.as_of = as_of;
    record.blueprint_version = blueprint.version;
    record.modified_by = writer;
    record.performed_by = ctx.service_account();
    record.change_reason_code = "system.surface_calibration";
    record.change_commentary = "FX volatility surface " + blueprint.name +
                               " rolled forward from the surface published as of " + from;

    out.expiries = ores::utility::codec::json::read_lenient<std::vector<mm::fx_vol_expiry_fit>>(
                       record.expiry_fits)
                       .value_or(std::vector<mm::fx_vol_expiry_fit>{});
    // The rolled calibration copies the published one's fit facts and forward set, because the
    // surface it writes is that one. A worst quote named a quote of the published as-of, which
    // this calibration does not read, so none is named.
    out.pillars = ores::utility::codec::json::read_lenient<std::vector<mm::fx_vol_pillar_fit>>(
                      record.pillar_fits)
                      .value_or(std::vector<mm::fx_vol_pillar_fit>{});
    for (auto& pillar : out.pillars)
        pillar.worst_quote.clear();
    record.pillar_fits = ores::utility::codec::json::write(out.pillars);
    out.success = true;
    out.message = "Rolled " + blueprint.name + " forward from the surface published as of " + from +
                  " at " + std::to_string(published.size()) + " points.";
    out.calibration_id = boost::uuids::to_string(record.id);
    out.blueprint_name = blueprint.name;
    out.blueprint_version = blueprint.version;
    out.as_of = as_of;
    out.forward_publish_id = boost::uuids::to_string(record.forward_publish_id);
    out.converged = record.converged;
    out.max_abs_error = record.max_abs_error;
    out.rolled_forward_from = last->as_of;
    surface.rolled_from = last->as_of;
}

/// Reads what a surface's fit needs and builds the engine's request.
void gather(const context& ctx,
            batch_surface& surface,
            const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
            time_point as_of) {
    const auto& recipe = *surface.recipe;
    // A published surface never changes: its grid is what the publish authorised.
    const auto published_sets = offered_again([&] {
        return repository::fx_vol_surface_publish_repository{}.read_published_for_blueprint(
            ctx, recipe.blueprint.id);
    });
    for (const auto& published : published_sets)
        if (published.as_of == as_of)
            throw std::invalid_argument("The surface of " + recipe.blueprint.name +
                                        " as of this instant is "
                                        "published, and a published surface never changes. "
                                        "Calibrate at a new as-of.");

    // The party's resolutions for this as-of: a roll forward writes the last published surface
    // in place of a fit, and an exclusion leaves one source's quote out of its pillar's mix.
    const auto resolutions = offered_again(
        [&] { return standing_surface_resolutions(ctx, recipe.blueprint.id, as_of); });
    if (std::ranges::any_of(resolutions,
                            [](const auto& r) { return r.resolution_kind == "roll_forward"; })) {
        gather_rolled(ctx, surface, published_sets, as_of);
        return;
    }
    std::vector<fx_quote_exclusion> exclusions;
    for (const auto& r : resolutions) {
        if (r.resolution_kind != "exclude_quote")
            continue;
        const auto exclusion = fx_exclusion_of(r.target);
        if (!exclusion)
            throw std::invalid_argument("The exclusion " + boost::uuids::to_string(r.id) +
                                        " cannot be applied: " + exclusion.error());
        exclusions.push_back(*exclusion);
    }

    const auto checked = check_recipe(recipe);
    if (!checked)
        throw std::invalid_argument("The recipe of " + recipe.blueprint.name +
                                    " is refused: " + checked.error() + ".");
    surface.forwards = offered_again([&] { return read_forwards(ctx, recipe, as_of); });
    // The batch shares one snapshot of every party's quotes, so a surface with exclusions
    // filters a copy of only the series its own pillars read.
    std::map<boost::uuids::uuid, surface_series_quotes> own;
    if (!exclusions.empty()) {
        for (const auto& source : recipe.sources)
            if (const auto found = quotes.find(source.market_series_id); found != quotes.end())
                own.emplace(*found);
        own = without_excluded(std::move(own), exclusions);
    }
    auto prepared = prepare_calibration(recipe,
                                        *checked,
                                        surface.forwards,
                                        exclusions.empty() ? quotes : own,
                                        fx_vol_surface_calibration_service::pillar_tolerance,
                                        fx_vol_surface_calibration_service::minimum_expiries);
    if (!prepared)
        throw std::invalid_argument("The quotes of " + recipe.blueprint.name +
                                    " are refused: " + prepared.error() + ".");
    surface.prepared = std::move(*prepared);
}

/// Builds the rows of a surface's candidate, and the answer that describes it, from its fit.
void build(const context& ctx,
           batch_surface& surface,
           const qs::ssvi_calibration& fit,
           time_point as_of) {
    const auto& blueprint = surface.recipe->blueprint;
    auto series_rows = offered_again([&] {
        return repository::market_series_repository{}.read_latest(
            ctx, boost::uuids::to_string(blueprint.output_series_id));
    });
    if (series_rows.empty())
        throw std::invalid_argument("The output series of " + blueprint.name + " is not stored.");
    auto output_series = series_rows.front();
    auto series_datum = datum::oresmd_uri_codec::read(output_series.oresmd_uri);
    if (!series_datum || !series_datum->is_series())
        throw std::invalid_argument("The output series of " + blueprint.name + ", " +
                                    output_series.oresmd_uri + ", is not a series URI.");
    surface.series_datum.emplace(std::move(*series_datum));
    const bool claimed = output_series.derivation_kind == "FX_VOL_SURFACE_CALIBRATION" &&
                         output_series.derivation_config_id == blueprint.id;
    if (output_series.derivation_kind != "OBSERVED" && !claimed)
        throw std::invalid_argument("The output series of " + blueprint.name + " is derived by " +
                                    output_series.derivation_kind +
                                    ", and only its own blueprint writes a surface into it.");
    for (const auto& point : fit.grid)
        surface.datums.push_back(grid_datum(*surface.series_datum, point));

    // Every grid point comes from the whole fit, so each names every source series. A series
    // carries the weight of the first pillar that reads it; the weight of each pillar's source
    // is in the blueprint version the lineage names.
    std::vector<std::string> source_ids;
    std::vector<double> weights;
    for (const auto& [point, used] : surface.prepared.sources_by_point)
        for (const auto& source : used) {
            const auto id = boost::uuids::to_string(source.series_id);
            if (std::ranges::find(source_ids, id) == source_ids.end()) {
                source_ids.push_back(id);
                weights.push_back(source.weight);
            }
        }
    const auto source_series_ids = json_strings(source_ids);
    const auto source_weights = json_numbers(weights);
    const auto writer = ores::service::messaging::delegated_actor(ctx);

    std::vector<std::string> source_measures;
    source_measures.reserve(source_ids.size());
    for (const auto& id : source_ids) {
        const auto rows = offered_again(
            [&] { return repository::market_series_repository{}.read_latest(ctx, id); });
        if (rows.empty())
            throw std::invalid_argument("A source series of " + blueprint.name + ", " + id +
                                        ", is not stored.");
        source_measures.push_back(rows.front().probability_measure);
    }
    const std::string measure(ores::marketdata::core::fitted_measure(source_measures));

    if (!claimed || output_series.probability_measure != measure) {
        output_series.derivation_kind = "FX_VOL_SURFACE_CALIBRATION";
        output_series.derivation_config_id = blueprint.id;
        output_series.derivation_config_version = blueprint.version;
        output_series.probability_measure = measure;
        output_series.modified_by = writer;
        output_series.performed_by = ctx.service_account();
        output_series.change_reason_code = "system.derived_series";
        output_series.change_commentary =
            claimed ? "The measure of the quotes FX volatility surface blueprint " +
                          blueprint.name + " was fitted to" :
                      "Claimed by FX volatility surface blueprint " + blueprint.name;
        surface.claim = std::move(output_series);
    }

    // The lineage rows this grid already has, read in one statement: a read per point costs
    // the fit more than the fit does.
    std::vector<std::string> uris;
    uris.reserve(surface.datums.size());
    for (const auto& d : surface.datums)
        uris.push_back(datum::oresmd_uri_codec::write(d).value());
    std::vector<repository::observation_lineage_repository::point_key> points;
    points.reserve(uris.size());
    for (const auto& uri : uris)
        points.push_back({as_of, uri});
    const auto annexed = offered_again([&] {
        return repository::observation_lineage_repository{}.read_latest_for_points(
            ctx, blueprint.output_series_id, points);
    });
    std::map<std::string, boost::uuids::uuid> annex_of;
    for (const auto& row : annexed)
        annex_of.emplace(row.oresmd_uri, row.id);

    boost::uuids::random_generator uuid_gen;
    for (std::size_t i = 0; i < fit.grid.size(); ++i) {
        const auto& uri = uris[i];
        domain::market_observation obs;
        obs.id = uuid_gen();
        obs.tenant_id = ctx.tenant_id();
        obs.party_id = blueprint.party_id;
        obs.series_id = blueprint.output_series_id;
        obs.observation_datetime = as_of;
        obs.oresmd_uri = uri;
        obs.value = std::format("{:.17g}", fit.grid[i].volatility);
        obs.source = "fx_vol_surface_calibration:" + boost::uuids::to_string(blueprint.id);
        obs.feed_id = domain::catalogue_ids::ore_derived_feed_id();
        surface.observations.push_back(std::move(obs));

        const auto existing = annex_of.find(uri);
        domain::observation_lineage lin;
        lin.tenant_id = ctx.tenant_id();
        lin.id = existing != annex_of.end() ? existing->second : uuid_gen();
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
        lin.change_commentary = "FX volatility surface calibration of " + blueprint.name;
        surface.lineages.push_back(std::move(lin));
    }

    auto& out = surface.out;
    for (const auto& p : fit.pillars) {
        const auto slash = p.point_id.find('/');
        out.pillars.push_back({.point = p.point_id,
                               .expiry = p.expiry_id,
                               .label = p.point_id.substr(slash + 1),
                               .quoted = p.quoted,
                               .fitted = p.fitted,
                               .error = p.error,
                               .beyond_tolerance = p.beyond_tolerance,
                               .worst_quote = {}});
        if (const auto used = surface.prepared.sources_by_point.find(p.point_id);
            used != surface.prepared.sources_by_point.end())
            out.pillars.back().worst_quote = worst_quote_of(p.point_id, used->second, p.fitted);
    }
    for (const auto& v : fit.violations)
        out.violations.push_back(
            {.kind = to_string(v.kind), .expiry = v.expiry_id, .description = v.description});
    for (const auto& m : surface.prepared.missing) {
        mm::fx_vol_missing_pillar missing{.point = m.point, .series_ids = {}};
        for (const auto& id : m.series_ids)
            missing.series_ids.push_back(boost::uuids::to_string(id));
        out.missing.push_back(std::move(missing));
    }
    for (const auto& e : fit.surface.expiries)
        out.expiries.push_back({.expiry = e.expiry_id,
                                .theta = e.slice.theta,
                                .rho = e.slice.rho,
                                .psi = e.slice.psi});
    for (const auto& g : fit.grid)
        out.grid.push_back({.expiry = g.expiry_id,
                            .strike = g.strike_id,
                            .log_moneyness = g.log_moneyness,
                            .volatility = g.volatility});

    double max_abs_error = 0.0;
    int beyond = 0;
    for (const auto& p : fit.pillars) {
        max_abs_error = std::max(max_abs_error, std::abs(p.error));
        beyond += p.beyond_tolerance ? 1 : 0;
    }
    auto& record = surface.record;
    record.tenant_id = ctx.tenant_id();
    record.id = calibration_id_of(blueprint.id, as_of);
    record.blueprint_id = blueprint.id;
    record.as_of = as_of;
    record.party_id = blueprint.party_id;
    record.blueprint_version = blueprint.version;
    record.output_series_id = blueprint.output_series_id;
    record.forward_publish_id = boost::uuids::string_generator{}(surface.forwards.publish_id);
    record.smile_model = blueprint.smile_model;
    record.expiry_fits = ores::utility::codec::json::write(out.expiries);
    record.converged = fit.converged;
    record.max_abs_error = max_abs_error;
    record.pillars_beyond_tolerance = beyond;
    record.pillar_fits = ores::utility::codec::json::write(out.pillars);
    record.violations = ores::utility::codec::json::write(out.violations);
    record.missing_pillars = ores::utility::codec::json::write(out.missing);
    record.modified_by = writer;
    record.performed_by = ctx.service_account();
    record.change_reason_code = "system.surface_calibration";
    record.change_commentary = "FX volatility surface calibration of " + blueprint.name;

    out.success = true;
    out.message = std::format("Calibrated {} at {} points; the largest pillar error is {:.4f}.",
                              blueprint.name,
                              fit.grid.size(),
                              max_abs_error);
    out.calibration_id = boost::uuids::to_string(record.id);
    out.blueprint_name = blueprint.name;
    out.blueprint_version = blueprint.version;
    out.as_of = as_of;
    out.forward_publish_id = surface.forwards.publish_id;
    out.converged = record.converged;
    out.max_abs_error = max_abs_error;
}

/// Writes the candidates of a set of surfaces as one act, each entity as one set: a grid without
/// its lineage or its record would be a surface nobody can trace. The unit of work rolls back
/// unless it commits, so a write that throws leaves no row behind, and a caller that writes
/// again, the set or one surface of it, writes no row twice.
void store(const context& ctx, std::span<batch_surface* const> surfaces) {
    std::vector<domain::market_series> claims;
    std::vector<domain::market_observation> observations;
    std::vector<domain::observation_lineage> lineages;
    std::vector<domain::fx_vol_surface_calibration> records;
    for (const auto* surface : surfaces) {
        if (surface->claim)
            claims.push_back(*surface->claim);
        observations.insert(
            observations.end(), surface->observations.begin(), surface->observations.end());
        lineages.insert(lineages.end(), surface->lineages.begin(), surface->lineages.end());
        records.push_back(surface->record);
    }

    ores::database::repository::unit_of_work uow(ctx);
    const auto& tx = uow.ctx();
    auto started = std::chrono::steady_clock::now();
    const auto lap = [&] {
        const double seconds = seconds_since(started);
        started = std::chrono::steady_clock::now();
        return seconds;
    };
    if (!claims.empty())
        repository::market_series_repository{}.write(tx, claims);
    const double claim_seconds = lap();
    repository::market_observation_repository{}.insert(tx, observations);
    const double observation_seconds = lap();
    for (const auto* surface : surfaces)
        series_shape_writer::declare(tx,
                                     *surface->series_datum,
                                     surface->recipe->blueprint.output_series_id,
                                     surface->recipe->blueprint.party_id,
                                     surface->datums,
                                     series_shape_writer::term_check::against_reference_tenors);
    const double shape_seconds = lap();
    ores::marketdata::service::observation_lineage_service(tx).save_observation_lineages(lineages);
    const double lineage_seconds = lap();
    repository::fx_vol_surface_calibration_repository{}.write(tx, records);
    const double record_seconds = lap();
    uow.commit();
    ORES_LOG_SEV(calibration_log(), ores::logging::info)
        << std::format("Wrote {} surface(s): {} claim(s) in {:.3f}s, {} observation(s) in "
                       "{:.3f}s, the shapes in {:.3f}s, {} lineage row(s) in {:.3f}s, the "
                       "records in {:.3f}s and the commit in {:.3f}s.",
                       surfaces.size(),
                       claims.size(),
                       claim_seconds,
                       observations.size(),
                       observation_seconds,
                       shape_seconds,
                       lineages.size(),
                       lineage_seconds,
                       record_seconds,
                       lap());
}

}

std::vector<mm::calibrate_fx_vol_surface_response>
fx_vol_surface_calibration_service::calibrate_batch(
    const context& ctx,
    std::span<const surface_calibration_recipe* const> recipes,
    const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
    time_point requested_as_of) {
    const auto as_of = std::chrono::floor<std::chrono::microseconds>(requested_as_of);
    std::vector<batch_surface> surfaces(recipes.size());
    for (std::size_t i = 0; i < recipes.size(); ++i)
        surfaces[i].recipe = recipes[i];
    const auto refuse = [](batch_surface& surface, const std::string& why) {
        surface.refused = why;
        ORES_LOG_SEV(calibration_log(), ores::logging::warn) << "Calibration refused: " << why;
    };

    // The batch runs in stages over every surface, and each stage ends before the next starts:
    // the reads, then the fits, which touch no store, then the rows, then one write.
    auto started = std::chrono::steady_clock::now();
    for (auto& surface : surfaces) {
        try {
            if (as_of == time_point{})
                throw std::invalid_argument(
                    "Name the as-of instant the calibration reads the market at.");
            gather(ctx, surface, quotes, as_of);
        } catch (const std::exception& e) {
            refuse(surface, e.what());
        }
    }
    const double gather_seconds = seconds_since(started);

    started = std::chrono::steady_clock::now();
    std::vector<qs::ssvi_request> requests;
    std::vector<batch_surface*> fitted;
    for (auto& surface : surfaces) {
        if (surface.refused || surface.rolled_from)
            continue;
        requests.push_back(std::move(surface.prepared.request));
        fitted.push_back(&surface);
    }
    const auto fits = qs::calibrate_ssvi_batch(requests);
    const double fit_seconds = seconds_since(started);

    started = std::chrono::steady_clock::now();
    std::vector<batch_surface*> ready;
    for (auto& surface : surfaces)
        if (!surface.refused && surface.rolled_from)
            ready.push_back(&surface);
    for (std::size_t i = 0; i < fitted.size(); ++i) {
        auto& surface = *fitted[i];
        try {
            if (!fits[i])
                throw std::invalid_argument("The calibration of " + surface.recipe->blueprint.name +
                                            " failed: " + fits[i].error() + ".");
            build(ctx, surface, *fits[i], as_of);
            ready.push_back(&surface);
        } catch (const std::exception& e) {
            refuse(surface, e.what());
        }
    }
    const double build_seconds = seconds_since(started);

    started = std::chrono::steady_clock::now();
    try {
        if (!ready.empty())
            offered_again([&] { store(ctx, ready); });
    } catch (const std::exception& whole) {
        // A set the store refuses is written again one surface at a time, so one surface's
        // refusal costs that surface and not its neighbours.
        ORES_LOG_SEV(calibration_log(), ores::logging::warn)
            << "The set of " << ready.size()
            << " candidate(s) was refused, writing each alone: " << whole.what();
        for (auto* surface : ready) {
            try {
                offered_again([&] { store(ctx, std::span<batch_surface* const>(&surface, 1)); });
            } catch (const std::exception& e) {
                refuse(*surface, e.what());
            }
        }
    }
    const double store_seconds = seconds_since(started);

    std::vector<mm::calibrate_fx_vol_surface_response> out;
    out.reserve(surfaces.size());
    std::size_t calibrated = 0;
    for (auto& surface : surfaces) {
        if (surface.refused) {
            out.push_back({.success = false, .message = *surface.refused});
            continue;
        }
        ++calibrated;
        ORES_LOG_SEV(calibration_log(), ores::logging::info) << surface.out.message;
        out.push_back(std::move(surface.out));
    }
    ORES_LOG_SEV(calibration_log(), ores::logging::info)
        << std::format("Calibrated {} of {} surface(s): the reads took {:.3f}s, the fits "
                       "{:.3f}s, the rows {:.3f}s and the write {:.3f}s.",
                       calibrated,
                       surfaces.size(),
                       gather_seconds,
                       fit_seconds,
                       build_seconds,
                       store_seconds);
    return out;
}

mm::calibrate_fx_vol_surface_response fx_vol_surface_calibration_service::calibrate_from(
    const context& ctx,
    const surface_calibration_recipe& recipe,
    const std::map<boost::uuids::uuid, surface_series_quotes>& quotes,
    const mm::calibrate_fx_vol_surface_request& req) {
    if (!names_blueprint(req.blueprint_id, recipe.blueprint.id))
        return {.success = false,
                .message = "The recipe is not the blueprint the calibration names."};
    const auto* one = &recipe;
    return std::move(
        calibrate_batch(
            ctx, std::span<const surface_calibration_recipe* const>(&one, 1), quotes, req.as_of)
            .front());
}

mm::fit_fx_vol_quotes_response
fx_vol_surface_calibration_service::fit_quotes(const context& ctx,
                                               const mm::fit_fx_vol_quotes_request& req) {
    mm::fit_fx_vol_quotes_response out;
    try {
        const auto slash = req.pair_code.find('/');
        if (slash == std::string::npos || slash == 0 || slash + 1 == req.pair_code.size())
            throw std::invalid_argument("Name the pair as BASE/QUOTE, such as EUR/USD, not '" +
                                        req.pair_code + "'.");
        const auto base = req.pair_code.substr(0, slash);
        const auto quote = req.pair_code.substr(slash + 1);
        const auto as_of = std::chrono::floor<std::chrono::microseconds>(req.as_of);
        if (as_of == time_point{})
            throw std::invalid_argument("Name the as-of instant the forwards are read at.");
        const auto convention_id = base + "-" + quote + "-FXOPTION";
        const auto conventions =
            refdata_repo::fx_option_convention_repository{}.read_latest(ctx, convention_id);
        if (conventions.empty())
            throw std::invalid_argument("There is no FX option convention " + convention_id +
                                        ", so the quotes have no delta to be read at.");
        const auto& convention = conventions.front();
        out.convention_id = convention.id;
        out.delta_type = convention.delta_type;

        auto fits = fit_quote_sources(
            base,
            quote,
            convention,
            req.sources,
            [&](const surface_calibration_recipe& recipe) {
                return read_forwards(ctx, recipe, as_of);
            },
            pillar_tolerance);
        if (!fits)
            throw std::invalid_argument(fits.error());
        out.fits = std::move(*fits);
        out.success = true;
    } catch (const std::exception& e) {
        out.success = false;
        out.message = e.what();
    }
    return out;
}

}
