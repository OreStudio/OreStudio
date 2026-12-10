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
#ifndef ORES_SYNTHETIC_API_FEEDS_IR_CURVE_TEMPLATE_RESOLVER_HPP
#define ORES_SYNTHETIC_API_FEEDS_IR_CURVE_TEMPLATE_RESOLVER_HPP

#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.refdata.api/domain/instrument_code.hpp"
#include "ores.refdata.api/domain/payment_frequency.hpp"
#include "ores.refdata.api/domain/tenor.hpp"
#include "ores.refdata.api/domain/tenor_convention.hpp"
#include "ores.refdata.api/domain/tenor_convention_resolution.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/domain/ir_curve_template_entry.hpp"
#include "ores.synthetic.api/export.hpp"
#include <chrono>
#include <cstddef>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @brief Year-fraction one IR curve feed tick represents, matching the "1 tick == 1 calendar
 * day" convention documented on resolve() below. Passed as i_yield_curve_process::dt wherever a
 * process is constructed for this feed (auto-start, on-demand start, path simulation, shape
 * preview) so every consumer of that convention shares one definition rather than each
 * redeclaring its own copy.
 */
inline constexpr double ir_curve_feed_dt = 1.0 / 365.0;

/**
 * @brief One fixed-leg payment date of a Swap entry's schedule, reduced to what
 * curve_instrument_pricer::swap_par_rate() needs.
 */
struct ir_curve_schedule_step final {
    std::size_t ticks_ahead = 0;
    double accrual_fraction = 0.0;
};

/**
 * @brief One ir_curve_template_entry, reduced to what a tick loop needs to derive its rate from a
 * i_yield_curve_process::discount_factor() every tick, without re-touching the refdata catalog.
 *
 * Ticks are calendar days from the config's horizon (see resolve()'s doc for why): a Phase-1
 * simplification appropriate for a synthetic PoC curve, deliberately not the full business-day/
 * calendar convention machinery real trade-date generation needs.
 */
struct ir_curve_resolved_entry final {
    int sequence_index = 0;
    std::string point_id;         // end_tenor_code
    std::string start_tenor_code; // SPOT for the entry that starts at spot
    std::string curve_role;       // DEPOSIT, FRA, SWAP or XCCY_BASIS
    std::string instrument_code;
    std::size_t ticks_ahead_start = 0;
    std::size_t ticks_ahead_end = 0;
    double year_fraction = 0.0; // accrual from start to end (Deposit/FRA)
    std::vector<ir_curve_schedule_step> fixed_leg_schedule; // Swap and basis swap
    /// The currency's basis against USD, as a rate, for an XCCY_BASIS entry: its curve
    /// sits this far below the process's. resolve() leaves it zero and the feed sets it from
    /// its config, so a reader that prices without a config, as the preview does, quotes zero.
    double xccy_basis = 0.0;
    std::chrono::year_month_day start_date; // the entry's start, as the calendar has it
    std::chrono::year_month_day end_date;   // the entry's end
};

/**
 * @brief Refdata inputs resolve() needs, gathered once at feed construction (never touched again
 * from the tick loop) — the same "resolve once, tick many" shape fx_spot_feed's own construction
 * (process, subject) already follows.
 */
struct ir_curve_refdata_context final {
    std::map<std::string, ores::refdata::domain::tenor> tenors_by_code;
    std::map<std::string, ores::refdata::domain::instrument_code> instrument_codes_by_code;
    std::map<std::string, ores::refdata::domain::payment_frequency> payment_frequencies_by_code;
    ores::refdata::domain::tenor_convention convention;
    std::map<std::string, ores::refdata::domain::tenor_convention_resolution> resolutions_by_tenor;
    std::chrono::year_month_day horizon;
    std::chrono::year_month_day spot; // == horizon: see resolve()'s doc
    // The event-lookup schedule's date set (FOMC meeting dates), sorted
    // ascending -- the requirement of the SCHEDULE_STEP walk's
    // nth_on_or_after. Only SCHEDULE_STEP conventions consult it; the
    // standard ANCHOR_OFFSET conventions never do.
    std::optional<std::vector<std::chrono::year_month_day>> schedule_dates;
};

/**
 * @brief The tenor of the floating-rate index an IR curve generation config stands for, as the
 * `tenor` identity field of the series its pillars land in: "1D" for an overnight index (the
 * config's tenor is empty) and for the meeting-dated FOMC variant of an overnight index, and the
 * config's own period, such as "3M" or "6M", for a term index.
 *
 * The feed and the bootstrap that reads its pillars both state this tenor, so the series one
 * writes is the series the other looks for.
 */
ORES_SYNTHETIC_API_EXPORT std::string
ir_curve_index_tenor(const ores::synthetic::domain::ir_curve_generation_config& cfg);

/**
 * @brief The tenor convention an IR curve's pillars resolve under: the meeting-dated FOMC
 * variant (tenor "FOMC") resolves under RATES_SPOT_FOMC; everything else under
 * RATES_SPOT_FORWARD.
 */
ORES_SYNTHETIC_API_EXPORT std::string
ir_curve_tenor_convention_code(const ores::synthetic::domain::ir_curve_generation_config& cfg);

/**
 * @brief Whether an IR curve is the one that discounts its currency: a discount or
 * self-discounting curve on the overnight index, whose config tenor is empty.
 *
 * The run's board holds one curve for each collection and currency, and a surface strikes its
 * expiries against it, so only this curve writes there. A projection curve and the meeting-dated
 * FOMC short end are other curves of the same currency, and they end before a surface's longest
 * expiry.
 */
ORES_SYNTHETIC_API_EXPORT bool
ir_curve_discounts_its_currency(const ores::synthetic::domain::ir_curve_generation_config& cfg);

/**
 * @brief The curve whose process a currency's rates move by, or null when no curve states one.
 *
 * It is the enabled curve that discounts the currency and runs a process: the one that starts
 * with the service, or any that can, the first by id where two tie.
 */
ORES_SYNTHETIC_API_EXPORT const ores::synthetic::domain::ir_curve_generation_config*
process_curve_of(std::span<const ores::synthetic::domain::ir_curve_generation_config> curves,
                 std::string_view currency_code);

/**
 * @brief Resolves a Curve Template's raw (tenor code, instrument code) entries into the tick
 * counts, year fractions, and (for Swap entries) fixed-leg schedules curve_instrument_pricer
 * needs, sorted by sequence_index.
 *
 * Design decisions, deliberately simplified for this Phase-1 synthetic PoC (see the parent
 * task's Analysis section for the broader rationale of keeping this feed self-contained):
 *
 * - *1 tick == 1 calendar day.* i_yield_curve_process::discount_factor()'s ticks_ahead is
 *   process-internal simulation time with no fixed calendar unit; ticks_per_hour governs
 *   real-time publish cadence only, not the model's own step size. A day-per-tick convention
 *   is the simplest mapping that lets every tenor (1M, 2Y, ...) resolve to a whole number of
 *   ticks without inventing a second calibration parameter no config field carries.
 * - *spot == horizon (T+0).* ir_curve_template_entry's own doc establishes SPOT as "a genuine
 *   zero-duration PERIOD/DAY tenor ... resolving directly to the horizon's spot date" — a
 *   currency-specific spot lag (e.g. T+2) is FX settlement machinery this synthetic IR curve
 *   generator does not model.
 * - *Actual/365 fixed* day-count for year fractions — no day-count-convention catalog lookup;
 *   consistent with the "no business-day calendar" simplification above.
 * - *Swap fixed-leg schedule* is built by repeatedly stepping the payment frequency's own
 *   period_unit/period_multiplier from spot via the same ANCHOR_OFFSET arithmetic
 *   resolve_end_date() uses for tenors (this is exactly the reuse payment_frequency's own doc
 *   comment calls for), clamping the final step to the entry's own resolved maturity date so an
 *   irregular final stub is folded into the last accrual period rather than silently dropped.
 */
ORES_SYNTHETIC_API_EXPORT std::vector<ir_curve_resolved_entry>
resolve(const std::vector<ores::synthetic::domain::ir_curve_template_entry>& entries,
        const ir_curve_refdata_context& ctx,
        const std::string& fixed_leg_payment_frequency_code);

/**
 * @brief The curve a run's board holds: the spot date at one, then the discount factor of
 * each resolved entry's end date, as the process implies it now.
 *
 * Written into @p out rather than returned, because a feed calls this on every tick and
 * @p out is the feed's own buffer: after the first tick of a curve of this size the call
 * allocates nothing. Entries whose end date does not advance are left out, so the points
 * answer in ascending date order, which is what a reader interpolates over.
 */
ORES_SYNTHETIC_API_EXPORT void
append_curve_points(std::chrono::year_month_day spot_date,
                    const std::vector<ir_curve_resolved_entry>& entries,
                    const ores::analytics::quant::domain::i_yield_curve_process& process,
                    std::vector<ores::analytics::quant::domain::curve_point>& out);

/**
 * @brief Builds the refdata inputs resolve() needs by reading the tenor/instrument_code/
 * payment_frequency/tenor_convention_resolution catalogs once per call. The convention is
 * selected per config by the caller via ir_curve_tenor_convention_code(); a RATES_SPOT_FOMC
 * convention additionally reads the event store for the schedule walk's meeting dates. Shared
 * by auto-start (once per config at service startup) and the on-demand start control-plane
 * (once per start request) -- cheap enough to rebuild per call given the catalog sizes involved
 * (tens of rows each).
 *
 * @param tenor_convention_code The convention the config's series resolves under.
 * @return An empty optional if the convention is not found (a misconfigured environment, not a
 * per-request error) -- callers should treat that as fatal to the feed being started.
 */
ORES_SYNTHETIC_API_EXPORT std::optional<ir_curve_refdata_context>
build_ir_curve_refdata_context(const ores::database::context& ctx,
                               const std::string& tenor_convention_code);

/**
 * @brief Derives one resolved entry's published rate from a short-rate process's
 * discount_factor()s, dispatching on curve_role (DEPOSIT/FRA/SWAP) to the matching
 * curve_instrument_pricer formula.
 *
 * An XCCY_BASIS entry quotes the spread s of a swap that pays the process's index plus s
 * against USD overnight flat, with both notional exchanges. The USD leg is worth par, so the
 * currency's leg is worth zero on the currency's USD-collateral curve, which sits xccy_basis
 * below the process's: P_x(t) = P(t) exp(-xccy_basis t), with t in years from the horizon.
 * The leg pays on the entry's schedule.
 *
 * Shared by ir_curve_feed's tick loop and the stateless curve-shape preview handler
 * (ir_curve_preview_handler) -- both need "one process state -> one entry's rate", so this is
 * factored out rather than duplicated between them.
 */
ORES_SYNTHETIC_API_EXPORT double
price_ir_curve_entry(const ores::analytics::quant::domain::i_yield_curve_process& process,
                     const ir_curve_resolved_entry& entry);

/**
 * @brief The entry that states the curve's own index rate, or nothing when it states none.
 *
 * The index's rate is the rate from spot to the index's own tenor: the deposit at that
 * tenor, or, for a tenor past the last deposit, the forward rate agreement that ends on it,
 * which states that period's rate. A curve whose grid begins past the index's tenor, such
 * as a meeting-dated short end, states no rate for the index, and its fixings would describe
 * a rate the curve does not name.
 */
ORES_SYNTHETIC_API_EXPORT std::optional<std::size_t>
index_entry_of(const std::vector<ir_curve_resolved_entry>& entries, const std::string& index_tenor);

}

#endif
