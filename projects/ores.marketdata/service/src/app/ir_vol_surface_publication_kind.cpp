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
#include "ores.marketdata.service/app/ir_vol_surface_publication_kind.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.core/messaging/surface_findings.hpp"
#include "ores.marketdata.core/repository/ir_vol_surface_calibration_repository.hpp"
#include "ores.marketdata.core/repository/ir_vol_surface_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.marketdata.service/app/curve_notices.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_service.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include "ores.marketdata.service/app/publication_kind.hpp"
#include "ores.marketdata.service/app/publication_kind_codes.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/publication_refusals.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.marketdata.service/app/published_surface_shapes.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cctype>
#include <cstdint>
#include <map>
#include <optional>
#include <stdexcept>

namespace ores::marketdata::service::app {

namespace {

namespace msg = ores::marketdata::messaging;
using ores::database::context;
using ores::platform::time::datetime;
using time_point = std::chrono::system_clock::time_point;

auto& ir_vol_publish_log() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.service.app.ir_vol_surface_publication_kind");
    return instance;
}

ores::refdata::domain::ir_vol_surface_blueprint
ir_vol_blueprint_of(const context& ctx, const std::string& blueprint_id) {
    const auto rows = ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
        ctx, blueprint_id);
    if (rows.empty())
        throw std::invalid_argument("No interest rate volatility surface blueprint " +
                                    blueprint_id + " is visible to your party.");
    return rows.front();
}

std::optional<domain::ir_vol_surface_calibration> ir_vol_calibration_of(
    const context& ctx, const boost::uuids::uuid& blueprint_id, time_point as_of) {
    const auto rows = repository::ir_vol_surface_calibration_repository{}.read_latest(
        ctx, boost::uuids::to_string(ir_vol_calibration_id_of(blueprint_id, as_of)));
    if (rows.empty())
        return std::nullopt;
    return rows.front();
}

int ir_violation_count_of(const domain::ir_vol_surface_calibration& calibration) {
    const auto violations =
        ores::utility::codec::json::read_expected<std::vector<msg::ir_vol_violation>>(
            calibration.violations);
    return violations ? static_cast<int>(violations->size()) : 0;
}

int missing_count_of(const domain::ir_vol_surface_calibration& calibration) {
    const auto missing =
        ores::utility::codec::json::read_expected<std::vector<msg::ir_vol_missing_cell>>(
            calibration.missing_cells);
    return missing ? static_cast<int>(missing->size()) : 0;
}

/// The strike level a published point names: the money for a datum that states no level, the
/// distance otherwise.
std::optional<std::string> published_level_of(const datum::market_datum& quote) {
    if (!quote.holds(datum::field::dimension))
        return std::nullopt;
    const auto* dimension = quote.get<datum::field::dimension>();
    if (!dimension)
        return std::nullopt;
    if (dimension->text() == "ATM")
        return std::string("ATM");
    if (!quote.holds(datum::field::strike_level))
        return std::nullopt;
    const auto* level = quote.get<datum::field::strike_level>();
    if (!level)
        return std::nullopt;
    return level->text();
}

/// The level the blueprint lists a published distance under, so that a series that writes -1 and
/// a grid that lists -1 name one level.
std::optional<std::string> listed_level(const std::string& text,
                                        const std::vector<std::string>& labels) {
    const auto stated = strike_distance(text);
    if (!stated)
        return std::nullopt;
    for (const auto& label : labels) {
        const auto distance = strike_distance(label);
        if (distance && *distance == *stated)
            return label;
    }
    return std::nullopt;
}

/// Where a published point sits on its blueprint's grid: a swaption's expiry, term and strike
/// level, or a cap's maturity, index tenor and absolute strike. None for a point off the grid.
std::optional<ir_vol_grid_point> grid_point_of(const datum::market_datum& point,
                                               const ir_vol_strike_ladder& levels,
                                               double volatility) {
    if (point.type() == datum::instrument_type::capfloor) {
        const auto* maturity = point.get<datum::field::term>();
        const auto* tenor = point.get<datum::field::index_tenor>();
        const auto* strike = point.get<datum::field::strike_level>();
        const auto rate =
            strike ? ores::platform::numeric::parse_double(strike->text()) : std::nullopt;
        if (!maturity || !tenor || !rate)
            return std::nullopt;
        const auto at = std::ranges::find(levels.distances, *rate);
        if (at == levels.distances.end())
            return std::nullopt;
        return ir_vol_grid_point{
            .expiry = maturity->text(),
            .term = tenor->text(),
            .level = levels.labels[static_cast<std::size_t>(at - levels.distances.begin())],
            .volatility = volatility};
    }
    if (!point.holds(datum::field::expiry) || !point.holds(datum::field::term))
        return std::nullopt;
    const auto* expiry = point.get<datum::field::expiry>();
    const auto* term = point.get<datum::field::term>();
    const auto level = published_level_of(point);
    if (!expiry || !term || !level)
        return std::nullopt;
    const auto listed = listed_level(*level, levels.labels);
    if (!listed)
        return std::nullopt;
    return ir_vol_grid_point{
        .expiry = expiry->text(), .term = term->text(), .level = *listed, .volatility = volatility};
}

/// Refuses a subject a request of this kind already asks to publish.
///
/// One raise at a time: a second request for the same calibration would publish
/// it twice, so the second is not raised.
std::optional<std::string> ir_vol_open_raise_refusal(const context& ctx,
                                                     const publication_subject& subject) {
    msg::ir_vol_surface_publishes_filter raised_here;
    raised_here.blueprint_id = subject.subject_id;
    const auto raises = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return repository::ir_vol_surface_publish_repository{}.read_latest(
            ctx, offset, limit, {}, raised_here);
    });
    for (const auto& pending : raises) {
        if (pending.as_of != subject.as_of || pending.published_at)
            continue;
        const auto open = ores::inbox::service::approval_lifecycle(ctx).request(
            boost::uuids::to_string(pending.request_id));
        if (open && (open->state_code == "waiting" || open->state_code == "approved"))
            return publication_refusals::second_open_request(
                publication_refusals::candidate_named("calibration", subject),
                boost::uuids::to_string(pending.request_id),
                open->state_code);
    }
    return std::nullopt;
}

}

std::optional<std::string>
ir_vol_blocking_failure_of(const domain::ir_vol_surface_calibration& calibration) {
    auto violations = ores::utility::codec::json::read_expected<std::vector<msg::ir_vol_violation>>(
        calibration.violations);
    if (!violations)
        return "Its arbitrage checks cannot be read, so it cannot be published under any rule.";
    // A soft finding is the approver's to sign off, so only a hard one is refused here.
    ores::marketdata::messaging::keep_hard(*violations,
                                           ores::marketdata::messaging::ir_surface_findings);
    if (violations->empty())
        return std::nullopt;
    std::string out = "It breaks " + std::to_string(violations->size()) +
                      " arbitrage condition(s), so it cannot be published under any rule:";
    for (const auto& v : *violations)
        out += " " + v.kind + " at " + v.expiry + " " + v.term + ";";
    return out;
}


/// The columns a published interest rate surface is read from, in the order ir_surface_of reads
/// them.
///
/// The blueprint is read through its own repository and not joined here: the reference data
/// states who may read a row, and a join inside this service's own read answers with the
/// columns of a row it may not see.
constexpr const char* ir_surface_columns =
    " sp.id::text, sp.request_id::text, coalesce(sp.publication_id::text, ''),"
    " sp.party_id::text, sp.blueprint_id::text, sp.output_series_id::text,"
    " coalesce(s.oresmd_uri, ''), sp.calibration_id::text, sp.calibration_version::text,"
    " sp.max_cell_error::text, sp.cells_beyond_tolerance::text, sp.violation_count::text,"
    " sp.missing_cell_count::text, sp.as_of::text, sp.published_by, sp.published_at::text,"
    " sp.superseded_at::text, coalesce(sp.superseded_by_request_id::text, '')";

constexpr const char* ir_surface_from = " from ores_marketdata_ir_vol_surface_publishes_tbl sp"
                                        " left join ores_marketdata_market_series_tbl s"
                                        "   on s.tenant_id = sp.tenant_id"
                                        "  and s.id = sp.output_series_id"
                                        "  and s.valid_to = ores_utility_infinity_timestamp_fn()";

using ir_surface_row = std::vector<std::optional<std::string>>;

/// The text with its letters lowered, so a search matches without case.
std::string ir_lowered(std::string_view text) {
    std::string out;
    out.reserve(text.size());
    for (const char c : text)
        out += static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    return out;
}

std::string ir_text_at(const ir_surface_row& row, std::size_t column) {
    if (column >= row.size() || !row[column])
        return {};
    return *row[column];
}

time_point ir_required_instant_at(const ir_surface_row& row, std::size_t column) {
    const auto value = ir_text_at(row, column);
    if (value.empty())
        throw std::runtime_error("the store holds no instant where one is required");
    return datetime::from_db_string(value);
}

std::optional<time_point> ir_instant_at(const ir_surface_row& row, std::size_t column) {
    const auto value = ir_text_at(row, column);
    if (value.empty())
        return std::nullopt;
    return datetime::from_db_string(value);
}

double ir_number_at(const ir_surface_row& row, std::size_t column) {
    const auto value = ir_text_at(row, column);
    return value.empty() ? 0.0 : std::stod(value);
}

std::uint32_t ir_count_at(const ir_surface_row& row, std::size_t column) {
    const auto value = ir_text_at(row, column);
    return value.empty() ? 0U : static_cast<std::uint32_t>(std::stoul(value));
}

int ir_integer_at(const ir_surface_row& row, std::size_t column) {
    const auto value = ir_text_at(row, column);
    return value.empty() ? 0 : std::stoi(value);
}

/// One row of the list, as the screen reads it: the record's own facts, without the blueprint.
msg::published_ir_vol_surface ir_surface_of(const ir_surface_row& row) {
    msg::published_ir_vol_surface out;
    out.publish_id = ir_text_at(row, 0);
    out.request_id = ir_text_at(row, 1);
    out.publication_id = ir_text_at(row, 2);
    out.party_id = ir_text_at(row, 3);
    out.blueprint_id = ir_text_at(row, 4);
    out.output_series_id = ir_text_at(row, 5);
    out.series_uri = ir_text_at(row, 6);
    out.calibration_id = ir_text_at(row, 7);
    out.calibration_version = ir_integer_at(row, 8);
    out.max_cell_error = ir_number_at(row, 9);
    out.cells_beyond_tolerance = ir_count_at(row, 10);
    out.violation_count = ir_count_at(row, 11);
    out.missing_cell_count = ir_count_at(row, 12);
    out.as_of = ir_required_instant_at(row, 13);
    out.published_by = ir_text_at(row, 14);
    out.published_at = ir_required_instant_at(row, 15);
    out.superseded_at = ir_instant_at(row, 16);
    out.superseded_by_request_id = ir_text_at(row, 17);
    out.state_code = out.superseded_at ? "superseded" : "published";
    return out;
}

/// The blueprint's own facts beside each row, read where the reference data says they may be.
void ir_name_blueprints(const context& ctx, std::vector<msg::published_ir_vol_surface>& surfaces) {
    std::map<std::string, ores::refdata::domain::ir_vol_surface_blueprint> blueprint_of;
    for (const auto& surface : surfaces) {
        if (surface.blueprint_id.empty() || blueprint_of.contains(surface.blueprint_id))
            continue;
        const auto rows =
            ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
                ctx, surface.blueprint_id);
        if (!rows.empty())
            blueprint_of.emplace(surface.blueprint_id, rows.front());
    }

    for (auto& surface : surfaces) {
        const auto found = blueprint_of.find(surface.blueprint_id);
        if (found == blueprint_of.end())
            continue;
        surface.blueprint_name = found->second.name;
        surface.currency_code = found->second.currency_code;
        surface.volatility_type = found->second.volatility_type;
        surface.smile_model = found->second.smile_model;
    }
}

/// The party's short code beside each row, so a row names its party and not its id.
void ir_name_parties(const context& ctx, std::vector<msg::published_ir_vol_surface>& surfaces) {
    std::vector<std::string> ids;
    for (const auto& surface : surfaces)
        if (!surface.party_id.empty() &&
            std::find(ids.begin(), ids.end(), surface.party_id) == ids.end())
            ids.push_back(surface.party_id);

    std::map<std::string, std::string> code_of;
    if (!ids.empty()) {
        ores::refdata::repository::party_repository repo;
        for (const auto& party : repo.read_latest(ctx, ids))
            code_of.emplace(boost::uuids::to_string(party.id), party.short_code);
    }

    for (auto& surface : surfaces) {
        const auto found = code_of.find(surface.party_id);
        if (found != code_of.end())
            surface.party = found->second;
    }
}

msg::get_ir_vol_surface_publish_subject_response
ir_vol_surface_published_reader::read(const context& ctx,
                                      const msg::get_ir_vol_surface_publish_subject_request& req) {
    msg::get_ir_vol_surface_publish_subject_response out;
    out.approval_request_id = req.approval_request_id;
    try {
        // A request names a set. This read answers about one surface, so it
        // answers only when the request names one: a set is read through the
        // publish list filtered by the request, which is what a screen showing a
        // set uses.
        msg::ir_vol_surface_publishes_filter by_request;
        by_request.request_id = boost::uuids::string_generator{}(req.approval_request_id);
        const auto records = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
            return repository::ir_vol_surface_publish_repository{}.read_latest(
                ctx, offset, limit, {}, by_request);
        });
        if (records.empty()) {
            out.message = "No surface publish request has the id " + req.approval_request_id + ".";
            return out;
        }
        if (records.size() > 1) {
            out.message = "The request " + req.approval_request_id + " authorises " +
                          std::to_string(records.size()) +
                          " surfaces, so its subject cannot be read one at a time. Read them "
                          "through the publish list, which names the request.";
            return out;
        }
        const auto& record = records.front();
        const auto request =
            ores::inbox::service::approval_lifecycle(ctx).request(req.approval_request_id);
        if (!request) {
            out.message = "The approval request " + req.approval_request_id +
                          " is gone, so its subject authorises nothing.";
            return out;
        }
        out.success = true;
        out.state_code = request->state_code;
        const auto blueprints =
            ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
                ctx, boost::uuids::to_string(record.blueprint_id));
        out.blueprint_name = blueprints.empty() ? boost::uuids::to_string(record.blueprint_id) :
                                                  blueprints.front().name;
        out.party_id = boost::uuids::to_string(record.party_id);
        out.as_of = record.as_of;
        out.calibration_id = boost::uuids::to_string(record.calibration_id);
        out.calibration_version = record.calibration_version;
        out.max_cell_error = record.max_cell_error;
        out.cells_beyond_tolerance = record.cells_beyond_tolerance;
        out.violation_count = record.violation_count;
        out.missing_cell_count = record.missing_cell_count;
        out.published_at = record.published_at;
        out.published_by = record.published_by;
        out.superseded_at = record.superseded_at;
        if (record.superseded_by_request_id)
            out.superseded_by_request_id =
                boost::uuids::to_string(*record.superseded_by_request_id);
    } catch (const std::exception& e) {
        out.success = false;
        out.message = e.what();
    }
    return out;
}

msg::get_published_ir_vol_surface_response ir_vol_surface_published_reader::read_published(
    const context& ctx,
    const context& blueprint_ctx,
    const msg::get_published_ir_vol_surface_request& req) {
    msg::get_published_ir_vol_surface_response out;
    try {
        const auto party = ores::service::messaging::session_party(ctx, "A surface");
        const auto blueprint = ir_vol_blueprint_of(blueprint_ctx, req.blueprint_id);
        if (blueprint.party_id != party)
            throw std::invalid_argument("The surface " + blueprint.name +
                                        " belongs to another party.");
        out.blueprint_name = blueprint.name;
        const auto sets =
            repository::ir_vol_surface_publish_repository{}.read_published_for_blueprint(
                ctx, blueprint.id);
        const auto found =
            std::ranges::find_if(sets, [&](const auto& s) { return s.as_of <= req.as_of; });
        if (found == sets.end()) {
            out.message = "No surface of " + blueprint.name + " is published at or before " +
                          datetime::to_iso8601_utc(req.as_of) + ".";
            return out;
        }
        const auto level_axis = blueprint.smile_model == "pass_through" ?
                                    cap_strike_ladder_from(blueprint.output_strike_levels) :
                                    strike_ladder_from(blueprint.output_strike_levels);
        if (!level_axis)
            throw std::invalid_argument("The grid of " + blueprint.name +
                                        " is refused: " + level_axis.error() + ".");
        std::vector<ir_vol_grid_point> points;
        for (const auto& obs : repository::market_observation_repository{}.read_as_of(
                 ctx, found->output_series_id, found->as_of)) {
            if (obs.observation_datetime != found->as_of)
                continue;
            const auto named = datum::oresmd_uri_codec::read(obs.oresmd_uri);
            const auto value = ores::platform::numeric::parse_double(obs.value);
            if (!named || !value) {
                ORES_LOG_SEV(ir_vol_publish_log(), ores::logging::warn)
                    << "Skipping a point of the published surface of " << blueprint.name
                    << " that does not read: " << obs.oresmd_uri;
                continue;
            }
            if (auto point = grid_point_of(*named, *level_axis, *value))
                points.push_back(std::move(*point));
        }
        const auto grid = ir_vol_surface_grid_of(std::move(points),
                                                 blueprint.output_expiries,
                                                 blueprint.output_terms,
                                                 blueprint.output_strike_levels,
                                                 req.expiry,
                                                 req.term,
                                                 blueprint.smile_model);
        if (!grid)
            throw std::invalid_argument("The published surface of " + blueprint.name + ": " +
                                        grid.error() + ".");
        out.success = true;
        out.series_id = boost::uuids::to_string(found->output_series_id);
        out.publish_request_id = boost::uuids::to_string(found->request_id);
        out.as_of = found->as_of;
        out.published_at = found->published_at;
        out.published_by = found->published_by;
        out.superseded_at = found->superseded_at;
        out.model = blueprint.smile_model;
        out.expiries = std::move(grid->expiries);
        out.terms = std::move(grid->terms);
        out.strike_levels = std::move(grid->levels);
        for (auto& p : grid->points)
            out.points.push_back({.expiry = std::move(p.expiry),
                                  .term = std::move(p.term),
                                  .strike_level = std::move(p.level),
                                  .volatility = p.volatility});
    } catch (const std::exception& e) {
        out.success = false;
        out.message = e.what();
    }
    return out;
}

namespace {

/**
 * @brief The interest rate surface, reached only through the interface the lifecycle calls.
 *
 * The subject is a blueprint, the candidate is its calibration at the as-of, and
 * the checks are the calibration's freedom from arbitrage. The acts are the
 * lifecycle's, in publication_lifecycle.cpp.
 */
class ir_vol_surface_publication_kind_impl final : public publication_kind {
public:
    derived_kind kind() const override {
        return derived_kind::ir_vol_surface;
    }

    publication_subject
    resolve_subject(const ores::database::context& ctx,
                    const boost::uuids::uuid& party_id,
                    const std::string& subject_key,
                    std::chrono::system_clock::time_point as_of) const override {
        if (as_of == time_point{})
            throw std::invalid_argument("Name the as-of of the calibration to publish.");
        const auto blueprint = ir_vol_blueprint_of(ctx, subject_key);
        if (!party_id.is_nil() && blueprint.party_id != party_id)
            throw std::invalid_argument(publication_refusals::another_party(
                publication_refusals::candidate_named("calibration", blueprint.name, as_of)));
        return publication_subject{.kind = derived_kind::ir_vol_surface,
                                   .party_id = blueprint.party_id,
                                   .subject_id = blueprint.id,
                                   .subject_key = subject_key,
                                   .subject_name = blueprint.name,
                                   .output_series_id = blueprint.output_series_id,
                                   .as_of = as_of};
    }

    std::optional<std::string> refusal_of_raise(const ores::database::context& ctx,
                                                const publication_subject& subject) const override {
        const auto calibration = ir_vol_calibration_of(ctx, subject.subject_id, subject.as_of);
        if (!calibration)
            return publication_refusals::no_candidate(
                publication_refusals::candidate_named("calibration", subject));
        // A rule closes a raise without a person, so a blocking failure is
        // refused here, before anything is raised, and never left to a decider
        // who may not exist.
        if (const auto failure = ir_vol_blocking_failure_of(*calibration))
            return publication_refusals::blocking_check(
                publication_refusals::candidate_named("calibration", subject), *failure);
        return ir_vol_open_raise_refusal(ctx, subject);
    }

    void write_publish(const ores::database::context& tx,
                       const boost::uuids::uuid& request_id,
                       const publication_subject& subject) const override {
        const auto calibration = ir_vol_calibration_of(tx, subject.subject_id, subject.as_of);
        if (!calibration)
            throw std::invalid_argument(
                "The blueprint " + subject.subject_name + " has no calibration as of " +
                datetime::to_iso8601_utc(subject.as_of) + ", so the request names nothing.");

        domain::ir_vol_surface_publish record;
        record.tenant_id = tx.tenant_id();
        record.id = boost::uuids::random_generator{}();
        record.request_id = request_id;
        record.party_id = subject.party_id;
        record.blueprint_id = subject.subject_id;
        record.as_of = subject.as_of;
        record.output_series_id = subject.output_series_id;
        record.calibration_id = calibration->id;
        record.calibration_version = calibration->version;
        record.max_cell_error = calibration->max_cell_error;
        record.cells_beyond_tolerance = calibration->cells_beyond_tolerance;
        record.violation_count = ir_violation_count_of(*calibration);
        record.missing_cell_count = missing_count_of(*calibration);
        record.modified_by = ores::service::messaging::delegated_actor(tx);
        record.performed_by = tx.service_account();
        record.change_reason_code = "system.new_record";
        record.change_commentary =
            "Subject of approval request " + boost::uuids::to_string(request_id);
        repository::ir_vol_surface_publish_repository{}.write(tx, record);
    }

    publication_verdict verdict_on_publish(const ores::database::context& ctx,
                                           const std::string& request_id,
                                           const publication_subject& attempted) const override {
        publication_verdict out;
        const auto request = ores::inbox::service::approval_lifecycle(ctx).request(request_id);
        if (!request) {
            out.message = "No approval request has the id " + request_id + ".";
            return out;
        }
        out.state_code = request->state_code;
        if (request->kind_code != ir_vol_surface_publish_kind_code) {
            out.message = "The request is a " + request->kind_code +
                          " request, and a surface is published by a " +
                          std::string(ir_vol_surface_publish_kind_code) + " request.";
            return out;
        }
        // The request names a set, and this is the member the publish asks
        // about: a request that does not name this blueprint authorises nothing
        // here, which is the same answer a request that names no surface at all
        // gets.
        const auto record =
            repository::ir_vol_surface_publish_repository{}.read_latest_by_request_and_blueprint(
                ctx, request_id, attempted.subject_id);
        if (!record) {
            out.message = "The request does not name the surface this publish is about, so it "
                          "authorises no publish of it.";
            return out;
        }
        if (record->party_id != attempted.party_id || record->as_of != attempted.as_of) {
            out.message = "The request authorises blueprint " +
                          boost::uuids::to_string(record->blueprint_id) + " as of " +
                          datetime::to_iso8601_utc(record->as_of) + " for party " +
                          boost::uuids::to_string(record->party_id) +
                          ", and this publish names another.";
            return out;
        }
        if (request->state_code != "approved") {
            out.message = "The request is " + request->state_code +
                          ", and a publish waits until it is approved.";
            return out;
        }
        if (record->published_at) {
            out.message = "The request already published its surface at " +
                          datetime::to_iso8601_utc(*record->published_at) + ", by " +
                          record->published_by + ". Raise a request for the next publish.";
            return out;
        }
        // The decision covers the version it was raised for: a calibration run
        // again after the raise leaves the request covering numbers nobody saw.
        const auto calibration = ir_vol_calibration_of(ctx, record->blueprint_id, record->as_of);
        if (!calibration || calibration->version != record->calibration_version) {
            out.message = "The calibration the request authorises was run again after the raise, "
                          "so the decision does not cover the surface it now holds. Raise a "
                          "request for it.";
            return out;
        }

        publication_facts facts;
        facts.subject = attempted;
        facts.publish_id = record->id;
        facts.request_id = record->request_id;
        facts.version = record->version;
        out.approved = true;
        out.facts = std::move(facts);
        return out;
    }

    std::optional<std::string> prepare(const ores::database::context&,
                                       const publication_subject&) const override {
        // The calibration is stored before the raise, so the apply computes
        // nothing and can never defer.
        return std::nullopt;
    }

    publication_facts publish(const ores::database::context& tx,
                              publication_facts set) const override {
        repository::ir_vol_surface_publish_repository repo;
        const auto stored = repo.read_latest(tx, boost::uuids::to_string(set.publish_id));
        if (stored.empty())
            throw std::runtime_error("The surface the request authorises is gone, so nothing is "
                                     "published under it.");
        auto record = stored.front();

        // A series promises one live surface: the successor and the end of what
        // it replaces are one transaction, so neither none nor two is ever live.
        const auto live = repo.read_live_for_series(tx, record.output_series_id);
        for (const auto& previous : live)
            if (previous.id != record.id && previous.as_of > record.as_of)
                throw std::invalid_argument("The surface as of " +
                                            datetime::to_iso8601_utc(previous.as_of) +
                                            " is live, and this one is older, as of " +
                                            datetime::to_iso8601_utc(record.as_of) +
                                            ". Publish a calibration at or after the live one.");

        std::optional<time_point> replaced;
        for (auto previous : live) {
            if (previous.id == record.id)
                continue;
            if (!replaced || previous.as_of > *replaced)
                replaced = previous.as_of;
            previous.superseded_at = set.published_at;
            previous.superseded_by_request_id = record.request_id;
            previous.superseded_as_of = record.as_of;
            previous.modified_by = set.published_by;
            previous.performed_by = tx.service_account();
            previous.change_reason_code = "system.surface_superseded";
            previous.change_commentary = "Superseded by the surface published under request " +
                                         boost::uuids::to_string(record.request_id) + " as of " +
                                         datetime::to_iso8601_utc(record.as_of);
            repo.write(tx,
                       previous,
                       {ores::utility::domain::precondition_kind::must_match_version,
                        static_cast<std::uint32_t>(previous.version)});
        }

        record.published_at = set.published_at;
        record.published_by = set.published_by;
        record.publication_id = set.publication_id;
        record.modified_by = set.published_by;
        record.performed_by = tx.service_account();
        record.change_reason_code = "system.surface_published";
        record.change_commentary = "Published under approval request " +
                                   boost::uuids::to_string(record.request_id) + " by " +
                                   set.published_by;
        repo.write(tx,
                   record,
                   {ores::utility::domain::precondition_kind::must_match_version,
                    static_cast<std::uint32_t>(record.version)});

        set.replaced_as_of = replaced;
        set.version = record.version + 1;
        ORES_LOG_SEV(ir_vol_publish_log(), ores::logging::info)
            << "Published the surface of series " << record.output_series_id << " as of "
            << datetime::to_iso8601_utc(record.as_of) << " under request " << record.request_id;
        return set;
    }

    void announce_published(const ores::database::context& ctx,
                            const publication_facts& set) const override {
        domain::ir_vol_surface_publish record;
        record.id = set.publish_id;
        record.request_id = set.request_id;
        record.party_id = set.subject.party_id;
        record.blueprint_id = set.subject.subject_id;
        record.output_series_id = set.subject.output_series_id;
        record.as_of = set.subject.as_of;
        record.published_at = set.published_at;
        record.published_by = set.published_by;
        announce_ir_vol_surface_publish(ctx, record, set.replaced_as_of);
    }
};

}

const publication_kind& ir_vol_surface_publication_kind() {
    static const ir_vol_surface_publication_kind_impl instance;
    return instance;
}

msg::list_published_ir_vol_surfaces_response
list_published_ir_vol_surfaces(const context& ctx,
                               const context& blueprint_ctx,
                               const msg::list_published_ir_vol_surfaces_request& request) {
    msg::list_published_ir_vol_surfaces_response response;

    const auto tenant = ctx.tenant_id().to_string();
    // A parameter that is absent binds as SQL NULL: an empty text cannot be read
    // as a uuid, and the statement compares the parameter with is null.
    const std::optional<std::string> party =
        request.party_id.empty() ? std::nullopt : std::optional{request.party_id};
    const std::optional<std::string> publication =
        request.publication_id.empty() ? std::nullopt : std::optional{request.publication_id};

    // A search names the blueprint's own text, and the reference data is read where it says it
    // may be, so the search is resolved to the blueprints the caller can see before the page is
    // asked for: a filter on a joined row this service may not read would match nothing.
    std::optional<std::string> matching;
    if (!request.search.empty()) {
        const auto wanted = ir_lowered(request.search);
        std::vector<std::string> ids;
        for (const auto& blueprint :
             ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
                 blueprint_ctx)) {
            const bool its_party = !party || *party == boost::uuids::to_string(blueprint.party_id);
            const bool named =
                ir_lowered(blueprint.name).find(wanted) != std::string::npos ||
                ir_lowered(blueprint.currency_code).find(wanted) != std::string::npos;
            if (its_party && named)
                ids.push_back(boost::uuids::to_string(blueprint.id));
        }
        if (ids.empty()) {
            response.success = true;
            return response;
        }
        std::string array = "{";
        for (std::size_t i = 0; i < ids.size(); ++i)
            array += (i == 0 ? "" : ",") + ids[i];
        array += "}";
        matching = array;
    }

    // A set a request raised and nobody published is a request and not a surface,
    // so it is not in the list: what a party can price from is what was published.
    const auto filter = " where sp.tenant_id = $1::uuid"
                        "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
                        "   and sp.published_at is not null"
                        "   and ($2::uuid is null or sp.party_id = $2::uuid)"
                        "   and ($3::boolean or sp.superseded_at is null)"
                        "   and ($4::uuid is null or sp.publication_id = $4::uuid)"
                        "   and ($5::uuid[] is null or sp.blueprint_id = any($5::uuid[]))"
                        "   and (cardinality($6::uuid[]) = 0 or sp.id = any($6::uuid[]))";
    const std::vector<std::optional<std::string>> filter_params{
        tenant,
        party,
        request.include_ended ? "true" : "false",
        publication,
        matching,
        id_array_of(request.publish_id_one_of)};

    // The set in use comes first and the superseded sets follow it, each newest
    // first, so a set nobody can price from never stands above the live one.
    const auto page_sql = std::string("select") + ir_surface_columns + ir_surface_from + filter +
                          " order by (sp.superseded_at is not null), sp.published_at desc,"
                          " sp.as_of desc, sp.blueprint_id::text"
                          " offset $7::bigint limit $8::bigint";
    auto page_params = filter_params;
    page_params.push_back(std::to_string(request.offset));
    page_params.push_back(std::to_string(std::max(1U, request.limit)));

    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        page_sql,
        page_params,
        ir_vol_publish_log(),
        "Reading the published interest rate surfaces");

    std::vector<msg::published_ir_vol_surface> surfaces;
    surfaces.reserve(rows.size());
    for (const auto& row : rows)
        surfaces.push_back(ir_surface_of(row));
    ir_name_blueprints(blueprint_ctx, surfaces);
    ir_name_parties(ctx, surfaces);
    std::vector<std::string> publish_ids;
    publish_ids.reserve(surfaces.size());
    for (const auto& one : surfaces)
        publish_ids.push_back(one.publish_id);
    for (auto& [publish_id, values] :
         read_surface_shapes(ctx,
                             "ores_marketdata_ir_vol_surface_publishes_tbl",
                             shape_axis::expiry_at_the_money,
                             publish_ids))
        response.shapes.push_back({.publish_id = publish_id, .values = std::move(values)});
    response.surfaces = std::move(surfaces);

    // The total is the whole filtered set and not the page, so a screen pages
    // without a second read of its own.
    const auto count_sql = std::string("select count(*)::text") + ir_surface_from + filter;
    const auto counted = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        count_sql,
        filter_params,
        ir_vol_publish_log(),
        "Counting the published interest rate surfaces");
    response.total = counted.empty() ? 0U : ir_count_at(counted.front(), 0);

    response.success = true;
    ORES_LOG_SEV(ir_vol_publish_log(), ores::logging::debug)
        << "Read " << response.surfaces.size() << " published interest rate surface(s) of "
        << response.total;
    return response;
}

}
