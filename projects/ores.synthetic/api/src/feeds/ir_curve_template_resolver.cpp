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
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include "ores.analytics.quant/service/curve_instrument_pricer.hpp"
#include "ores.refdata.api/domain/tenor_resolution.hpp"
#include "ores.refdata.core/repository/calendar_event_repository.hpp"
#include "ores.refdata.core/repository/instrument_code_repository.hpp"
#include "ores.refdata.core/repository/payment_frequency_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_resolution_repository.hpp"
#include "ores.refdata.core/repository/tenor_repository.hpp"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <stdexcept>

namespace ores::synthetic::feed {

namespace {

using ores::refdata::domain::resolve_end_date;
using ores::refdata::domain::tenor;
using ores::refdata::domain::tenor_convention_resolution;

std::size_t days_between(std::chrono::year_month_day a, std::chrono::year_month_day b) {
    return static_cast<std::size_t>((std::chrono::sys_days(b) - std::chrono::sys_days(a)).count());
}

double years_between(std::chrono::year_month_day a, std::chrono::year_month_day b) {
    return static_cast<double>(days_between(a, b)) / 365.0;
}

const tenor& find_tenor(const ir_curve_refdata_context& ctx, const std::string& code) {
    auto it = ctx.tenors_by_code.find(code);
    if (it == ctx.tenors_by_code.end())
        throw std::invalid_argument("ir_curve_template_resolver: unknown tenor code '" + code +
                                    "'");
    return it->second;
}

const tenor_convention_resolution& find_resolution(const ir_curve_refdata_context& ctx,
                                                   const std::string& tenor_code) {
    auto it = ctx.resolutions_by_tenor.find(tenor_code);
    if (it == ctx.resolutions_by_tenor.end())
        throw std::invalid_argument("ir_curve_template_resolver: tenor '" + tenor_code +
                                    "' has no resolution row under convention '" +
                                    ctx.convention.code + "'");
    return it->second;
}

std::chrono::year_month_day resolve_tenor_code(const ir_curve_refdata_context& ctx,
                                               const std::string& code) {
    if (code == "SPOT")
        return ctx.spot;
    return resolve_end_date(find_tenor(ctx, code),
                            ctx.convention,
                            find_resolution(ctx, code),
                            ctx.horizon,
                            ctx.spot,
                            ctx.schedule_dates);
}

// Builds the fixed-leg schedule for a Swap entry by stepping the payment frequency's own
// period_unit/period_multiplier from spot, via an in-memory (not catalog-persisted) tenor +
// resolution pair — legitimate reuse of resolve_end_date()'s pure ANCHOR_OFFSET arithmetic, since
// only convention.measured_from/resolution_algorithm (both real, fetched rows) drive the anchor;
// the ad hoc tenor/resolution below carry no catalog identity of their own. Steps stop once they
// reach or pass the entry's own resolved maturity; the final step is clamped to that maturity
// exactly, so an irregular stub period is folded into the last accrual rather than silently
// dropped or overshooting past the entry's own end_tenor_code.
std::vector<ir_curve_schedule_step>
build_swap_schedule(const ir_curve_refdata_context& ctx,
                    const ores::refdata::domain::payment_frequency& freq,
                    std::chrono::year_month_day maturity) {
    std::vector<ir_curve_schedule_step> steps;

    if (freq.period_unit == "NONE" || !freq.period_multiplier || *freq.period_multiplier <= 0) {
        // "Once" (or a malformed row): a single bullet payment at maturity.
        steps.push_back({days_between(ctx.horizon, maturity), years_between(ctx.spot, maturity)});
        return steps;
    }

    tenor step_tenor;
    step_tenor.kind = "PERIOD";
    step_tenor.unit = freq.period_unit;

    tenor_convention_resolution step_resolution;
    step_resolution.convention_code = ctx.convention.code;

    auto previous = ctx.spot;
    int multiple = 1;
    for (;;) {
        step_tenor.multiplier = multiple * (*freq.period_multiplier);
        auto date =
            resolve_end_date(step_tenor, ctx.convention, step_resolution, ctx.horizon, ctx.spot);
        if (date >= maturity) {
            steps.push_back(
                {days_between(ctx.horizon, maturity), years_between(previous, maturity)});
            break;
        }
        steps.push_back({days_between(ctx.horizon, date), years_between(previous, date)});
        previous = date;
        ++multiple;
    }
    return steps;
}

} // namespace

std::string ir_curve_index_tenor(const ores::synthetic::domain::ir_curve_generation_config& cfg) {
    return cfg.tenor.empty() || cfg.tenor == "FOMC" ? std::string("1D") : cfg.tenor;
}

std::string
ir_curve_tenor_convention_code(const ores::synthetic::domain::ir_curve_generation_config& cfg) {
    return cfg.tenor == "FOMC" ? std::string("RATES_SPOT_FOMC") : std::string("RATES_SPOT_FORWARD");
}

bool ir_curve_discounts_its_currency(
    const ores::synthetic::domain::ir_curve_generation_config& cfg) {
    return cfg.role != "projection" && cfg.tenor.empty();
}

const ores::synthetic::domain::ir_curve_generation_config*
process_curve_of(std::span<const ores::synthetic::domain::ir_curve_generation_config> curves,
                 std::string_view currency_code) {
    const ores::synthetic::domain::ir_curve_generation_config* best = nullptr;
    for (const auto& cfg : curves) {
        if (cfg.currency_code != currency_code || !cfg.enabled || cfg.rate_source != "process" ||
            !ir_curve_discounts_its_currency(cfg))
            continue;
        const bool first =
            best == nullptr ||
            (cfg.auto_start != best->auto_start ? cfg.auto_start : cfg.id < best->id);
        if (first)
            best = &cfg;
    }
    return best;
}

std::vector<ir_curve_resolved_entry>
resolve(const std::vector<ores::synthetic::domain::ir_curve_template_entry>& entries,
        const ir_curve_refdata_context& ctx,
        const std::string& fixed_leg_payment_frequency_code) {
    std::vector<ir_curve_resolved_entry> out;
    out.reserve(entries.size());

    for (const auto& e : entries) {
        const auto start_date = resolve_tenor_code(ctx, e.start_tenor_code);
        const auto end_date = resolve_tenor_code(ctx, e.end_tenor_code);

        auto ic_it = ctx.instrument_codes_by_code.find(e.instrument_code);
        if (ic_it == ctx.instrument_codes_by_code.end())
            throw std::invalid_argument("ir_curve_template_resolver: unknown instrument code '" +
                                        e.instrument_code + "'");

        ir_curve_resolved_entry re;
        re.sequence_index = e.sequence_index;
        re.point_id = e.end_tenor_code;
        re.start_tenor_code = e.start_tenor_code;
        re.start_date = start_date;
        re.end_date = end_date;
        re.curve_role = ic_it->second.curve_role;
        re.instrument_code = e.instrument_code;
        re.ticks_ahead_start = days_between(ctx.horizon, start_date);
        re.ticks_ahead_end = days_between(ctx.horizon, end_date);
        re.year_fraction = years_between(start_date, end_date);

        if (re.curve_role == "SWAP") {
            auto pf_it = ctx.payment_frequencies_by_code.find(fixed_leg_payment_frequency_code);
            if (pf_it == ctx.payment_frequencies_by_code.end())
                throw std::invalid_argument("ir_curve_template_resolver: unknown payment "
                                            "frequency code '" +
                                            fixed_leg_payment_frequency_code + "'");
            re.fixed_leg_schedule = build_swap_schedule(ctx, pf_it->second, end_date);
        }

        out.push_back(std::move(re));
    }

    std::sort(out.begin(), out.end(), [](const auto& a, const auto& b) {
        return a.sequence_index < b.sequence_index;
    });

    // A basis swap pays on the ends of the basis pillars before it and its own, which is the
    // schedule the bootstrap reads off the blueprint's grid, so the quote and the curve built
    // from it agree. The entries are in sequence order, which the bootstrap requires to be
    // maturity order, so an end that does not follow the last is no payment date.
    std::vector<std::chrono::year_month_day> basis_grid;
    for (auto& re : out) {
        if (re.curve_role != "XCCY_BASIS")
            continue;
        basis_grid.push_back(re.end_date);
        auto previous = re.start_date;
        for (const auto& d : basis_grid) {
            if (!(previous < d))
                continue;
            re.fixed_leg_schedule.push_back(
                {days_between(ctx.horizon, d), years_between(previous, d)});
            previous = d;
        }
    }
    return out;
}

std::optional<ir_curve_refdata_context>
build_ir_curve_refdata_context(const ores::database::context& ctx,
                               const std::string& tenor_convention_code) {
    namespace refdata_repo = ores::refdata::repository;

    refdata_repo::instrument_code_repository instrument_code_repo;
    refdata_repo::payment_frequency_repository payment_frequency_repo;
    refdata_repo::tenor_repository tenor_repo;
    refdata_repo::tenor_convention_repository convention_repo;
    refdata_repo::tenor_convention_resolution_repository resolution_repo(ctx);

    const auto conventions = convention_repo.read_latest(ctx, tenor_convention_code);
    if (conventions.empty())
        return std::nullopt;

    ir_curve_refdata_context refctx;
    refctx.convention = conventions.front();
    for (const auto& t : tenor_repo.read_latest(ctx))
        refctx.tenors_by_code.emplace(t.code, t);
    for (const auto& ic : instrument_code_repo.read_latest(ctx, 0, 10000))
        refctx.instrument_codes_by_code.emplace(ic.code, ic);
    for (const auto& pf : payment_frequency_repo.read_latest(ctx))
        refctx.payment_frequencies_by_code.emplace(pf.code, pf);
    for (const auto& r : resolution_repo.read_latest_by_convention(refctx.convention.code))
        refctx.resolutions_by_tenor.emplace(r.tenor_code, r);
    refctx.horizon = std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now());
    refctx.spot = refctx.horizon; // T+0: see resolve()'s doc.

    // A SCHEDULE_STEP convention walks event-lookup schedules (FOMC_MEETING);
    // the standard ANCHOR_OFFSET conventions have no schedule rows and never
    // consult the date set. Sorted ascending explicitly: the walk's
    // nth_on_or_after silently yields a wrong "n-th meeting" on unsorted
    // input, and the repository's diary-entry-type read orders by id, not by
    // event_date.
    if (refctx.convention.resolution_algorithm == "SCHEDULE_STEP") {
        refdata_repo::calendar_event_repository event_repo;
        std::vector<std::chrono::year_month_day> dates;
        for (const auto& e :
             event_repo.read_latest_by_diary_entry_type(ctx, "central_bank_meeting", 0, 10000))
            dates.push_back(e.event_date);
        std::sort(dates.begin(), dates.end());
        refctx.schedule_dates = std::move(dates);
    }

    return refctx;
}

double price_ir_curve_entry(const ores::analytics::quant::domain::i_yield_curve_process& process,
                            const ir_curve_resolved_entry& e) {
    using ores::analytics::quant::service::curve_instrument_pricer;

    const double df_end = process.discount_factor(e.ticks_ahead_end);

    if (e.curve_role == "DEPOSIT")
        return curve_instrument_pricer::deposit_rate(df_end, e.year_fraction);

    if (e.curve_role == "FRA") {
        const double df_start = process.discount_factor(e.ticks_ahead_start);
        return curve_instrument_pricer::fra_rate(df_start, df_end, e.year_fraction);
    }

    if (e.curve_role == "SWAP") {
        const double df_start = process.discount_factor(e.ticks_ahead_start);
        std::vector<double> dfs, accruals;
        dfs.reserve(e.fixed_leg_schedule.size());
        accruals.reserve(e.fixed_leg_schedule.size());
        for (const auto& step : e.fixed_leg_schedule) {
            dfs.push_back(process.discount_factor(step.ticks_ahead));
            accruals.push_back(step.accrual_fraction);
        }
        return curve_instrument_pricer::swap_par_rate(df_start, df_end, dfs, accruals);
    }

    if (e.curve_role == "XCCY_BASIS") {
        const auto collateral = [&](std::size_t ticks) {
            return process.discount_factor(ticks) *
                   std::exp(-e.xccy_basis * static_cast<double>(ticks) / 365.0);
        };
        double annuity = 0.0;
        double floating = 0.0;
        auto previous = e.ticks_ahead_start;
        for (const auto& step : e.fixed_leg_schedule) {
            const double forward_growth =
                process.discount_factor(previous) / process.discount_factor(step.ticks_ahead) - 1.0;
            annuity += step.accrual_fraction * collateral(step.ticks_ahead);
            floating += forward_growth * collateral(step.ticks_ahead);
            previous = step.ticks_ahead;
        }
        if (annuity <= 0.0)
            throw std::invalid_argument("price_ir_curve_entry: XCCY_BASIS entry '" + e.point_id +
                                        "' has no payment after its start");
        return (collateral(e.ticks_ahead_start) - collateral(e.ticks_ahead_end) - floating) /
               annuity;
    }

    throw std::invalid_argument("price_ir_curve_entry: unsupported curve_role '" + e.curve_role +
                                "'");
}

std::optional<std::size_t> index_entry_of(const std::vector<ir_curve_resolved_entry>& entries,
                                          const std::string& index_tenor) {
    // A deposit from spot to the index's tenor states the index's rate outright, and a forward
    // rate agreement that ends on that tenor states it as the period's rate, which is how a
    // curve whose tenor is past its last deposit carries its index.
    std::optional<std::size_t> forward;
    for (std::size_t i = 0; i < entries.size(); ++i) {
        if (entries[i].point_id != index_tenor)
            continue;
        if (entries[i].curve_role == "DEPOSIT")
            return i;
        if (entries[i].curve_role == "FRA" && !forward)
            forward = i;
    }
    return forward;
}

void append_curve_points(std::chrono::year_month_day spot_date,
                         const std::vector<ir_curve_resolved_entry>& entries,
                         const ores::analytics::quant::domain::i_yield_curve_process& process,
                         std::vector<ores::analytics::quant::domain::curve_point>& out) {
    using ores::analytics::quant::domain::curve_point;

    out.clear();
    out.reserve(entries.size() + 1);
    out.push_back(curve_point{.date = spot_date, .discount_factor = 1.0});
    for (const auto& e : entries) {
        if (!(out.back().date < e.end_date))
            continue;
        out.push_back(curve_point{.date = e.end_date,
                                  .discount_factor = process.discount_factor(e.ticks_ahead_end)});
    }
}

}
