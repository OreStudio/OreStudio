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
#include "ores.marketdata.service/app/surface_resolution_record.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_protocol.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/surface_resolution_repository.hpp"
#include "ores.marketdata.service/app/catalogue_page.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_calibration_plan.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_source_repository.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <exception>
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

[[nodiscard]] auto& surface_resolution_record_lg() {
    static auto instance = make_logger("ores.marketdata.service.surface_resolution_record");
    return instance;
}

/// An instant as the store keeps it, to the microsecond.
[[nodiscard]] std::chrono::system_clock::time_point
stored(std::chrono::system_clock::time_point t) {
    return std::chrono::floor<std::chrono::microseconds>(t);
}

/// Whether a reason of the surface category applies to a new record, or to a delete.
enum class reason_use : std::uint8_t { create, withdraw };

[[nodiscard]] bool
reason_applies(const ores::database::context& ctx, const std::string& code, reason_use use) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select ores_dq_change_reason_applies_fn($1, 'surface', $2)::text",
        // A withdrawal closes the row, so the reason it states is one that applies to a delete.
        {code, use == reason_use::create ? std::string("create") : std::string("delete")},
        surface_resolution_record_lg(),
        "Reading whether a surface reason applies");
    return !rows.empty() && rows.front()[0] && *rows.front()[0] == "true";
}

/// What a resolution needs of the blueprint it acts on.
struct blueprint_facts final {
    boost::uuids::uuid party_id;
    /// The series a swaption surface reads its quotes from; an FX surface mixes several.
    std::optional<boost::uuids::uuid> source_series_id;
};

/// The facts of a blueprint of a kind, or none when the caller cannot read one.
[[nodiscard]] std::optional<blueprint_facts> blueprint_facts_of(const ores::database::context& ctx,
                                                                const std::string& kind,
                                                                const std::string& id) {
    if (kind == "ir_vol_surface") {
        const auto found =
            ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(ctx, id);
        if (!found.empty())
            return blueprint_facts{.party_id = found.front().party_id,
                                   .source_series_id = found.front().source_series_id};
    } else if (kind == "fx_vol_surface") {
        const auto found =
            ores::refdata::repository::fx_vol_surface_blueprint_repository{}.read_latest(ctx, id);
        if (!found.empty())
            return blueprint_facts{.party_id = found.front().party_id, .source_series_id = {}};
    }
    return std::nullopt;
}

/// Whether @p series holds a quote at @p address at the as-of, so an exclusion acts on something.
[[nodiscard]] bool quotes_at(const ores::database::context& ctx,
                             const boost::uuids::uuid& series,
                             const std::string& address,
                             std::chrono::system_clock::time_point as_of) {
    for (const auto& obs : ores::marketdata::repository::market_observation_repository{}.read_as_of(
             ctx, series, stored(as_of)))
        if (obs.oresmd_uri == address)
            return true;
    return false;
}

/// The point an override marks, in the codec's spelling, or why the surface has no such point.
[[nodiscard]] std::expected<std::string, std::string>
marked_address_of(const ores::database::context& ctx,
                  const std::string& blueprint_id,
                  const std::string& target,
                  double mark) {
    const auto found = ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
        ctx, blueprint_id);
    if (found.empty())
        return std::unexpected("No ir_vol_surface blueprint you can read has the id " +
                               blueprint_id + ".");
    const auto& blueprint = found.front();
    // A normal volatility in decimal is a few hundredths, so a mark of one or more is a slip, such
    // as a percentage typed for a decimal. A flat cap volatility may be quoted lognormal, which
    // runs higher, so its ceiling is wider.
    const double ceiling = blueprint.smile_model == "pass_through" ? 10.0 : 1.0;
    if (mark >= ceiling)
        return std::unexpected("A mark of " + std::to_string(mark) + " is not a volatility of " +
                               blueprint.name + ", whose marks are below " +
                               std::to_string(ceiling) + ". State it in decimal.");
    const auto series = ores::marketdata::repository::market_series_repository{}.read_latest(
        ctx, boost::uuids::to_string(blueprint.output_series_id));
    if (series.empty())
        return std::unexpected("The output series of " + blueprint.name + " is not stored.");
    const auto series_datum =
        ores::marketdata::datum::oresmd_uri_codec::read(series.front().oresmd_uri);
    if (!series_datum)
        return std::unexpected("The output series of " + blueprint.name + " is not a series URI.");
    const auto marked = marked_point_of(target,
                                        *series_datum,
                                        {.expiries = blueprint.output_expiries,
                                         .terms = blueprint.output_terms,
                                         .levels = blueprint.output_strike_levels,
                                         .smile_model = blueprint.smile_model},
                                        mark);
    if (!marked)
        return std::unexpected(marked.error());
    return marked->address;
}

/// The cell and parameter a pin keeps, in the one spelling, or why the surface has no such cell.
[[nodiscard]] std::expected<std::string, std::string>
pinned_target_of(const ores::database::context& ctx,
                 const std::string& blueprint_id,
                 const std::string& target,
                 double value) {
    const auto found = ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
        ctx, blueprint_id);
    if (found.empty())
        return std::unexpected("No ir_vol_surface blueprint you can read has the id " +
                               blueprint_id + ".");
    const auto& blueprint = found.front();
    const auto pin = pin_of(target,
                            {.expiries = blueprint.output_expiries,
                             .terms = blueprint.output_terms,
                             .levels = blueprint.output_strike_levels,
                             .smile_model = blueprint.smile_model},
                            value);
    if (!pin)
        return std::unexpected(pin.error());
    return pin->target;
}

/// The exclusion in its one spelling, or why the blueprint has no such source at that pillar.
[[nodiscard]] std::expected<std::string, std::string>
fx_excluded_source_of(const ores::database::context& ctx,
                      const boost::uuids::uuid& blueprint_id,
                      const std::string& target) {
    const auto exclusion = fx_exclusion_of(target);
    if (!exclusion)
        return std::unexpected(exclusion.error());
    ores::refdata::messaging::fx_vol_surface_pillars_filter of_blueprint;
    of_blueprint.blueprint_id = blueprint_id;
    const auto pillars = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return ores::refdata::repository::fx_vol_surface_pillar_repository{}.read_latest(
            ctx, offset, limit, {}, of_blueprint);
    });
    const auto pillar = std::ranges::find_if(pillars, [&](const auto& p) {
        return p.expiry_code == exclusion->expiry && p.strike_label == exclusion->label;
    });
    if (pillar == pillars.end())
        return std::unexpected("The surface has no pillar " + exclusion->expiry + "/" +
                               exclusion->label + ".");
    ores::refdata::messaging::fx_vol_surface_pillar_sources_filter of_pillar;
    of_pillar.pillar_id_one_of = {pillar->id};
    const auto sources = read_all_pages([&](std::uint32_t offset, std::uint32_t limit) {
        return ores::refdata::repository::fx_vol_surface_pillar_source_repository{}.read_latest(
            ctx, offset, limit, {}, of_pillar);
    });
    if (std::ranges::none_of(sources, [&](const auto& source) {
            return source.market_series_id == exclusion->series_id;
        }))
        return std::unexpected("The series " + boost::uuids::to_string(exclusion->series_id) +
                               " is not a source of the pillar " + exclusion->expiry + "/" +
                               exclusion->label + ".");
    return exclusion->target;
}

/// The words that say what is wrong with a statement, or none when its parts are sound.
[[nodiscard]] std::optional<std::string> refusal_of(const ores::database::context& ctx,
                                                    const surface_resolution_statement& s) {
    if (s.surface_kind != "ir_vol_surface" && s.surface_kind != "fx_vol_surface")
        return "Name the kind of the surface: ir_vol_surface or fx_vol_surface.";
    if (s.resolution_kind == "exclude_quote") {
        // An FX pillar mixes the quotes of several series that share one address, so an FX
        // exclusion names the series as well as the pillar.
        if (s.surface_kind == "fx_vol_surface") {
            if (const auto exclusion = fx_exclusion_of(s.target); !exclusion)
                return exclusion.error();
        } else if (!s.target.starts_with("oresmd://")) {
            return "Name the quote to exclude by the oresmd address of its point.";
        }
    } else if (s.resolution_kind == "roll_forward") {
        if (!s.target.empty())
            return "A roll forward acts on the whole surface, so it names no point.";
    } else if (s.resolution_kind == "override_mark") {
        if (!s.target.starts_with("oresmd://"))
            return "Name the point to mark by the oresmd address of the surface's point.";
        if (!std::isfinite(s.value) || s.value <= 0.0)
            return "State the mark as a volatility greater than zero.";
        if (s.surface_kind == "fx_vol_surface")
            return "An FX surface calibration does not take a mark yet.";
    } else if (s.resolution_kind == "switch_source") {
        if (s.target.empty())
            return "Name the series to calibrate from by its id.";
        if (s.surface_kind == "fx_vol_surface")
            return "An FX surface calibration does not switch its source yet.";
    } else if (s.resolution_kind == "pin_parameter") {
        if (s.target.empty())
            return "Name the cell and parameter to pin, as expiry=10Y&term=2Y&parameter=rho.";
        if (!std::isfinite(s.value))
            return "State the pinned value as a number.";
        if (s.surface_kind == "fx_vol_surface")
            return "An FX surface calibration does not take a pin yet.";
    } else {
        return "Name what the resolution does: exclude_quote, roll_forward, override_mark, "
               "pin_parameter or switch_source.";
    }
    if (s.resolution_kind != "override_mark" && s.resolution_kind != "pin_parameter" &&
        s.value != 0.0)
        return "Only an override or a pin states a value.";
    if (!reason_applies(ctx, s.reason_code, reason_use::create))
        return "Say why, with a reason of the surface category that applies to a new "
               "resolution.";
    if (s.commentary.empty())
        return "Explain the resolution, so the person who approves the surface reads why.";
    return std::nullopt;
}

/**
 * @brief Holds one point of one calibration for the rest of the transaction.
 *
 * Two records of the same point raised at the same instant would both read no
 * resolution that stands. The unique index refuses the second insert, but with a
 * database error rather than a reason; the lock makes the second record read after
 * the first has committed, so it is refused with the resolution that stands.
 */
void lock_point(const ores::database::context& tx,
                const boost::uuids::uuid& blueprint_id,
                const surface_resolution_statement& s) {
    const auto at =
        std::chrono::duration_cast<std::chrono::microseconds>(stored(s.as_of).time_since_epoch())
            .count();
    // A calibration reads one source, so every switch of it holds the same lock.
    const auto point = s.resolution_kind == "switch_source" ? std::string("source") : s.target;
    const auto key = "marketdata.surface_resolution:" + tx.tenant_id().to_string() + ":" +
                     boost::uuids::to_string(blueprint_id) + ":" + std::to_string(at) + ":" + point;
    ores::database::query_builder::execute_parameterized_multi_column_query(
        tx,
        "select (pg_advisory_xact_lock(hashtextextended($1, 0)) is null)::text",
        {key},
        surface_resolution_record_lg(),
        "Holding one point of one calibration for one resolution");
}

/// The resolution that stands for the same point of the surface, or any switch for a switch.
[[nodiscard]] std::optional<domain::surface_resolution>
standing_like(const ores::database::context& ctx,
              const boost::uuids::uuid& blueprint_id,
              const surface_resolution_statement& s) {
    for (const auto& r : standing_surface_resolutions(ctx, blueprint_id, s.as_of))
        if (r.target == s.target ||
            (s.resolution_kind == "switch_source" && r.resolution_kind == "switch_source"))
            return r;
    return std::nullopt;
}

}

surface_resolution_result record_surface_resolution(const ores::database::context& ctx,
                                                    const surface_resolution_statement& statement) {
    surface_resolution_result result;
    // The rules below are the table's own checks, stated first so the refusal is in words a
    // person reads. The table stays the authority.
    if (const auto refusal = refusal_of(ctx, statement)) {
        result.message = *refusal;
        return result;
    }
    boost::uuids::uuid blueprint_id;
    try {
        blueprint_id = boost::uuids::string_generator{}(statement.blueprint_id);
    } catch (const std::exception&) {
        result.message = "No blueprint has the id " + statement.blueprint_id + ".";
        return result;
    }
    const auto blueprint = blueprint_facts_of(ctx, statement.surface_kind, statement.blueprint_id);
    if (!blueprint) {
        result.message = "No " + statement.surface_kind + " blueprint you can read has the id " +
                         statement.blueprint_id + ".";
        return result;
    }
    if (statement.resolution_kind == "exclude_quote" && blueprint->source_series_id &&
        !quotes_at(ctx, *blueprint->source_series_id, statement.target, statement.as_of)) {
        result.message = "The surface's source holds no quote at " + statement.target +
                         " at the as-of, so there is nothing to exclude.";
        return result;
    }

    auto stated = statement;
    if (statement.resolution_kind == "exclude_quote" &&
        statement.surface_kind == "fx_vol_surface") {
        const auto excluded = fx_excluded_source_of(ctx, blueprint_id, statement.target);
        if (!excluded) {
            result.message = excluded.error();
            return result;
        }
        stated.target = *excluded;
    } else if (statement.resolution_kind == "override_mark") {
        const auto address =
            marked_address_of(ctx, statement.blueprint_id, statement.target, statement.value);
        if (!address) {
            result.message = address.error();
            return result;
        }
        stated.target = *address;
    } else if (statement.resolution_kind == "pin_parameter") {
        const auto pinned =
            pinned_target_of(ctx, statement.blueprint_id, statement.target, statement.value);
        if (!pinned) {
            result.message = pinned.error();
            return result;
        }
        stated.target = *pinned;
    } else if (statement.resolution_kind == "switch_source") {
        const auto found =
            ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(
                ctx, statement.blueprint_id);
        if (found.empty()) {
            result.message = "No ir_vol_surface blueprint you can read has the id " +
                             statement.blueprint_id + ".";
            return result;
        }
        const auto chosen = switched_source_of(ctx, found.front(), statement.target);
        if (!chosen) {
            result.message = chosen.error();
            return result;
        }
        stated.target = boost::uuids::to_string(*chosen);
    }

    ores::database::repository::unit_of_work uow(ctx);
    const auto& tx = uow.ctx();
    lock_point(tx, blueprint_id, stated);
    if (const auto standing = standing_like(tx, blueprint_id, stated)) {
        result.message = "Resolution " + boost::uuids::to_string(standing->id) + " already " +
                         standing->resolution_kind +
                         (stated.resolution_kind == "switch_source" ?
                              " the source of this calibration." :
                              " for this point of the surface at the as-of.") +
                         " Withdraw it first.";
        return result;
    }

    domain::surface_resolution record;
    record.id = boost::uuids::random_generator{}();
    record.tenant_id = tx.tenant_id();
    record.blueprint_id = blueprint_id;
    record.as_of = stored(stated.as_of);
    record.resolution_kind = stated.resolution_kind;
    record.target = stated.target;
    record.value = stated.value;
    record.party_id = blueprint->party_id;
    record.surface_kind = stated.surface_kind;
    record.modified_by = ores::service::messaging::delegated_actor(tx);
    record.performed_by = tx.service_account();
    record.change_reason_code = stated.reason_code;
    record.change_commentary = stated.commentary;
    ores::marketdata::repository::surface_resolution_repository{}.write(tx, record);
    uow.commit();

    ORES_LOG_SEV(surface_resolution_record_lg(), info)
        << "Recorded " << stated.resolution_kind << " of " << stated.blueprint_id
        << " as resolution " << record.id;
    result.success = true;
    result.id = boost::uuids::to_string(record.id);
    return result;
}

surface_resolution_result withdraw_surface_resolution(const ores::database::context& ctx,
                                                      const std::string& id,
                                                      const std::string& reason_code,
                                                      const std::string& commentary) {
    surface_resolution_result result;
    if (!reason_applies(ctx, reason_code, reason_use::withdraw)) {
        result.message = "Say why, with a reason of the surface category that applies to a "
                         "withdrawal.";
        return result;
    }
    if (commentary.empty()) {
        result.message = "Explain why the resolution no longer stands.";
        return result;
    }

    ores::database::repository::unit_of_work uow(ctx);
    const auto& tx = uow.ctx();
    ores::marketdata::repository::surface_resolution_repository repo;
    const auto found = repo.read_latest(tx, id);
    if (found.empty()) {
        result.message = "No resolution that stands has the id " + id + ".";
        return result;
    }
    // The last version carries the withdrawal's reason, so the history keeps who withdrew the
    // resolution and why once the delete has closed it.
    auto last = found.front();
    last.modified_by = ores::service::messaging::delegated_actor(tx);
    last.performed_by = tx.service_account();
    last.change_reason_code = reason_code;
    last.change_commentary = commentary;
    repo.write(tx, last);
    repo.remove(tx, id);
    uow.commit();

    ORES_LOG_SEV(surface_resolution_record_lg(), info) << "Withdrew resolution " << id;
    result.success = true;
    result.id = id;
    return result;
}

std::vector<domain::surface_resolution>
standing_surface_resolutions(const ores::database::context& ctx,
                             const boost::uuids::uuid& blueprint_id,
                             std::chrono::system_clock::time_point as_of) {
    constexpr std::uint32_t page = 500;
    messaging::surface_resolutions_filter filter;
    filter.blueprint_id = blueprint_id;
    filter.as_of = stored(as_of);
    ores::marketdata::repository::surface_resolution_repository repo;
    std::vector<domain::surface_resolution> out;
    for (std::uint32_t offset = 0;; offset += page) {
        const auto rows = repo.read_latest(ctx, offset, page, {}, filter);
        out.insert(out.end(), rows.begin(), rows.end());
        if (rows.size() < page)
            break;
    }
    return out;
}

std::expected<boost::uuids::uuid, std::string>
switched_source_of(const ores::database::context& ctx,
                   const ores::refdata::domain::ir_vol_surface_blueprint& blueprint,
                   const std::string& target) {
    boost::uuids::uuid chosen;
    try {
        chosen = boost::uuids::string_generator{}(target);
    } catch (const std::exception&) {
        return std::unexpected("A source switch names the chosen series by its id, and " + target +
                               " is not one.");
    }
    if (chosen == blueprint.source_series_id)
        return std::unexpected("The series " + target + " is already the source of " +
                               blueprint.name + ".");
    if (chosen == blueprint.output_series_id)
        return std::unexpected("The series " + target + " is the surface " + blueprint.name +
                               " writes, and a calibration cannot read the surface it writes.");
    ores::marketdata::repository::market_series_repository series_repo;
    const auto source =
        series_repo.read_latest(ctx, boost::uuids::to_string(blueprint.source_series_id));
    if (source.empty())
        return std::unexpected("The source series of " + blueprint.name + " is not stored.");
    const auto found = series_repo.read_latest(ctx, boost::uuids::to_string(chosen));
    if (found.empty())
        return std::unexpected("No series you can read has the id " + target + ".");
    const auto& series = found.front();
    if (series.party_id != blueprint.party_id)
        return std::unexpected("The series " + target + " belongs to another party, and " +
                               blueprint.name + " reads only what its party holds.");
    if (series.oresmd_uri != source.front().oresmd_uri)
        return std::unexpected("The series " + target + " quotes " + series.oresmd_uri +
                               ", and the source of " + blueprint.name + " quotes " +
                               source.front().oresmd_uri + ".");
    return chosen;
}

}
