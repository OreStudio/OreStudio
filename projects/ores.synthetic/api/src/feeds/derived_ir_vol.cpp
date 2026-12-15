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
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include <algorithm>
#include <array>
#include <charconv>
#include <cmath>
#include <format>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <string_view>
#include <tuple>
#include <utility>

namespace ores::synthetic::feed {

namespace qm = ores::analytics::quant::math;

std::optional<double> derived_ir_tenor_years(std::string_view tenor) {
    if (tenor.size() < 2)
        return std::nullopt;
    double count = 0.0;
    const auto* first = tenor.data();
    const auto* last = tenor.data() + tenor.size() - 1;
    const auto read = std::from_chars(first, last, count);
    if (read.ec != std::errc{} || read.ptr != last || !(count > 0.0))
        return std::nullopt;
    switch (tenor.back()) {
        case 'D':
            return count / 365.0;
        case 'W':
            return count * 7.0 / 365.0;
        case 'M':
            return count / 12.0;
        case 'Y':
            return count;
        default:
            return std::nullopt;
    }
}

const qm::vol_derivation_kind& ir_vol_derivation() {
    return qm::ir_vol_derivation();
}

boost::uuids::uuid derived_ir_method_id() {
    return qm::method_id_of(ir_vol_derivation());
}

std::optional<double> derived_ir_strike_distance(std::string_view level) {
    // Only a level of the ladder is a strike this source quotes, so the ladder is read first and
    // the distance is the label's own sign and number.
    if (!std::ranges::contains(derived_ir_strike_levels, level))
        return std::nullopt;
    if (level == "ATM")
        return 0.0;
    if (level.empty())
        return std::nullopt;
    const bool negative = level.front() == '-';
    const auto digits = level.substr(negative || level.front() == '+' ? 1 : 0);
    double magnitude = 0.0;
    const auto read = std::from_chars(digits.data(), digits.data() + digits.size(), magnitude);
    if (digits.empty() || read.ec != std::errc{} || read.ptr != digits.data() + digits.size())
        return std::nullopt;
    return negative ? -magnitude : magnitude;
}

std::vector<std::string> derived_ir_expiry_ladder(std::span<const std::string> labels) {
    std::vector<std::pair<double, std::string>> ladder;
    ladder.reserve(labels.size());
    for (const auto& label : labels)
        if (const auto years = derived_ir_tenor_years(label))
            ladder.emplace_back(*years, label);
    // Two labels of one length, such as 12M and 1Y, are ordered by label, so the ladder does not
    // depend on the order of the labels it was read from.
    std::ranges::sort(ladder, [](const auto& a, const auto& b) {
        return std::tie(a.first, a.second) < std::tie(b.first, b.second);
    });
    std::vector<std::string> out;
    out.reserve(ladder.size());
    for (auto& [years, label] : ladder)
        out.push_back(std::move(label));
    return out;
}

std::string derived_ir_external_id(const derived_ir_quote_id& id) {
    return id.ccy + "/" + id.expiry + "/" + id.term + "/" + id.strike;
}

std::optional<derived_ir_quote_id> parse_derived_ir_external_id(std::string_view external_id) {
    std::array<std::string_view, 4> fields;
    std::size_t start = 0;
    for (std::size_t i = 0; i < fields.size(); ++i) {
        const auto end = external_id.find('/', start);
        const bool last = i == fields.size() - 1;
        if ((last && end != std::string_view::npos) || (!last && end == std::string_view::npos))
            return std::nullopt;
        fields[i] = external_id.substr(start, (last ? external_id.size() : end) - start);
        start = end + 1;
        if (fields[i].empty())
            return std::nullopt;
    }
    if (!derived_ir_tenor_years(fields[1]) || !derived_ir_tenor_years(fields[2]) ||
        !derived_ir_strike_distance(fields[3]))
        return std::nullopt;
    return derived_ir_quote_id{.ccy = std::string(fields[0]),
                               .expiry = std::string(fields[1]),
                               .term = std::string(fields[2]),
                               .strike = std::string(fields[3])};
}

namespace {

auto& derived_ir_vol_lg() {
    static auto instance = ores::logging::make_logger("ores.synthetic.api.derived_ir_vol");
    return instance;
}

/// The longest a publisher's fixings pause for a weekend and its longest holiday closure. A pause
/// longer than this is a series that stopped and started again, as the US Treasury's 30Y yield
/// did from 2002 to 2006.
constexpr std::chrono::days longest_pause{14};

/// The part of @p levels after its last break: a return across years of silence is not a day's
/// move, and read as one it would inflate every window that spans it.
std::span<const qm::dated_level> since_last_break(std::span<const qm::dated_level> levels) {
    std::size_t start = 0;
    for (std::size_t i = 1; i < levels.size(); ++i)
        if (std::chrono::sys_days{levels[i].date} - std::chrono::sys_days{levels[i - 1].date} >
            longest_pause)
            start = i;
    return levels.subspan(start);
}

}

namespace {

/// The government par yield curves a currency's terms are read from, where it has one.
constexpr std::array<std::pair<std::string_view, std::string_view>, 1> government_curves{
    {{"US-TREASURY", "USD"}}};

}

derived_ir_term_selection
derived_ir_term_sources(std::span<const std::pair<std::string, std::string>> listed) {
    namespace datum = ores::marketdata::datum;
    derived_ir_term_selection out;
    std::set<std::string> seen;
    std::map<std::string, std::vector<derived_ir_term_source>> government;
    std::map<std::string, std::vector<derived_ir_term_source>> swap;
    for (const auto& [uri, provider] : listed) {
        const auto index = datum::oresmd_uri_codec::read_index(uri);
        if (!index)
            continue;
        const auto* term = index->get("tenor");
        if (term == nullptr || !derived_ir_tenor_years(*term) ||
            !seen.insert(uri + "|" + provider).second)
            continue;
        if (index->family() == datum::index_family::cmb) {
            for (const auto& [curve, ccy] : government_curves)
                if (index->subject() == curve)
                    government[std::string(ccy)].push_back({.ccy = std::string(ccy),
                                                            .term = *term,
                                                            .uri = uri,
                                                            .provider_code = provider});
        } else if (index->family() == datum::index_family::swap && index->get("tag") == nullptr) {
            swap[index->subject()].push_back(
                {.ccy = index->subject(), .term = *term, .uri = uri, .provider_code = provider});
        }
    }
    for (auto& [ccy, sources] : government)
        std::ranges::move(sources, std::back_inserter(out.sources));
    for (auto& [ccy, sources] : swap) {
        const auto curve = std::ranges::find(government_curves,
                                             std::string_view(ccy),
                                             [](const auto& entry) { return entry.second; });
        if (curve == government_curves.end()) {
            std::ranges::move(sources, std::back_inserter(out.sources));
            continue;
        }
        if (!government.contains(ccy))
            out.waiting.emplace_back(ccy, std::string(curve->first));
    }
    return out;
}

std::expected<qm::short_rate_projection, std::string>
short_rate_projection_of(std::string_view process_type,
                         const std::map<std::string, double>& parameters) {
    using qm::short_rate_model;
    static const std::map<std::string_view, short_rate_model> models{
        {"VASICEK", short_rate_model::vasicek},
        {"HULL_WHITE", short_rate_model::hull_white},
        {"COX_INGERSOLL_ROSS", short_rate_model::cox_ingersoll_ross},
        {"BLACK_KARASINSKI", short_rate_model::black_karasinski},
        {"TWO_FACTOR_GAUSSIAN", short_rate_model::two_factor_gaussian}};
    const auto model = models.find(process_type);
    if (model == models.end())
        return std::unexpected(
            std::format("the process {} names no short-rate model", process_type));

    const auto required = [&](const std::string& name) -> std::expected<double, std::string> {
        const auto found = parameters.find(name);
        if (found == parameters.end())
            return std::unexpected(std::format("the process {} states no {}", process_type, name));
        return found->second;
    };
    const auto kappa =
        required(model->second == short_rate_model::two_factor_gaussian ? "kappa_x" : "kappa");
    if (!kappa)
        return std::unexpected(kappa.error());
    qm::short_rate_projection out{.model = model->second, .mean_reversion = *kappa};
    if (model->second != short_rate_model::cox_ingersoll_ross)
        return out;

    for (const auto& [name, field] :
         {std::pair{"sigma", &qm::short_rate_projection::sigma},
          std::pair{"theta", &qm::short_rate_projection::long_run_rate},
          std::pair{"initial_rate", &qm::short_rate_projection::rate}}) {
        const auto value = required(name);
        if (!value)
            return std::unexpected(value.error());
        out.*field = *value;
    }
    const auto shift = parameters.find("shift");
    out.shift = shift == parameters.end() ? 0.0 : shift->second;
    return out;
}

std::string derived_ir_series_uri(std::string_view ccy) {
    return "oresmd://ir/" + std::string(ccy) +
           "?type=series&instrument=swaption&quote=" + std::string(derived_ir_field);
}

std::string derived_ir_quote_uri(const derived_ir_quote_id& id) {
    auto out = "oresmd://ir/" + id.ccy +
               "?type=quote&instrument=swaption&quote=" + std::string(derived_ir_field) +
               "&expiry=" + id.expiry + "&term=" + id.term;
    // A swaption's datum says whether the quote is at the money or on the smile, and states a
    // level only on the smile. The level is the standardised distance, and the money states none.
    const auto distance = derived_ir_strike_distance(id.strike);
    if (!distance || *distance == 0.0)
        return out + "&dimension=ATM";
    return out + "&dimension=Smile&strike_level=" + std::format("{}", *distance);
}

std::expected<derived_ir_derivation, std::string> derive_ir_quotes(const derived_ir_input& input) {
    if (input.expiries.empty())
        return std::unexpected("the ladder is empty: a surface needs at least one expiry");
    if (input.histories.empty())
        return std::unexpected(std::format("the currency {} holds no term history", input.ccy));

    // The ladder the batch measures: every expiry it can state, and the lengths they name.
    std::vector<double> years;
    std::vector<std::string> ladder;
    for (const auto& label : derived_ir_expiry_ladder(input.expiries)) {
        years.push_back(*derived_ir_tenor_years(label));
        ladder.push_back(label);
    }
    if (ladder.empty())
        return std::unexpected(
            std::format("the currency {} names no expiry that is a tenor", input.ccy));

    // The surface is stated at one day, so the day is the newest the histories reach. A term that
    // stops short of it is refused rather than quoted at a day it never observed: the quotes of a
    // surface are read against one another, and a pillar measured three weeks earlier than its
    // neighbours is not the same market.
    std::chrono::year_month_day as_of{};
    for (const auto& history : input.histories)
        if (derived_ir_tenor_years(history.term) && !history.levels.empty() &&
            history.levels.back().date > as_of)
            as_of = history.levels.back().date;

    // The terms are the rows: a term with no history, or one whose label is not a tenor, is
    // refused by name and left out of the run rather than guessed at.
    std::vector<std::span<const qm::dated_level>> series;
    std::vector<double> terms;
    std::vector<std::string> labels;
    derived_ir_derivation out{.method_id = derived_ir_method_id(),
                              .method_version = ir_vol_derivation().version,
                              .as_of = as_of,
                              .quotes = {},
                              .refusals = {}};
    for (const auto& history : input.histories) {
        const auto length = derived_ir_tenor_years(history.term);
        if (!length) {
            out.refusals.push_back(
                std::format("{}: the term {} is not a tenor", input.ccy, history.term));
            continue;
        }
        if (history.levels.empty()) {
            out.refusals.push_back(
                std::format("{}: the term {} holds no history", input.ccy, history.term));
            continue;
        }
        if (history.levels.back().date != as_of) {
            out.refusals.push_back(
                std::format("{}: the term {} reaches {}, and the surface is stated at {}",
                            input.ccy,
                            history.term,
                            history.levels.back().date,
                            as_of));
            continue;
        }
        const auto kept = since_last_break(history.levels);
        if (kept.size() < history.levels.size())
            ORES_LOG_SEV(derived_ir_vol_lg(), ores::logging::info)
                << input.ccy << " " << history.term << " breaks on " << kept.front().date
                << ": its history is read from there, " << kept.size() << " of "
                << history.levels.size() << " fixing(s)";
        series.emplace_back(kept);
        terms.push_back(*length);
        labels.push_back(history.term);
    }
    if (series.empty())
        return out;

    const auto measured =
        qm::measure_batch(series, years, qm::volatility_transform::difference, input.settings);
    if (!measured)
        return std::unexpected(measured.error());

    const auto projection = qm::project_ir_vols(*measured, terms, input.model);
    if (!projection)
        return std::unexpected(projection.error());

    const double premium = ir_vol_derivation().risk_premium;
    const auto shape = qm::ir_smile_shape();
    std::vector<double> distances;
    for (const auto& level : derived_ir_strike_levels)
        distances.push_back(*derived_ir_strike_distance(level));

    // The risk-neutral ATM of each quoted cell, keyed by term and expiry, for the co-terminal
    // triangles once every row is placed.
    std::map<std::pair<std::string, std::string>, double> implied_by_cell;
    for (std::size_t row = 0; row < series.size(); ++row) {
        const std::size_t first = measured->offset_of(row);
        // The last expiry of the row that was quoted, which the next one's calendar is read
        // against: a refused cell is not a smile, so the check skips over it.
        std::optional<qm::sabr_expiry> previous;
        for (std::size_t cell = 0; cell < ladder.size(); ++cell) {
            const std::size_t at = first + cell;
            const auto refuse = [&](std::string_view why) {
                out.refusals.push_back(
                    std::format("{} {} {}: {}", input.ccy, labels[row], ladder[cell], why));
            };
            if (measured->states[at] != qm::vol_cell_state::quoted) {
                const auto stated = measured->reason_at(row, cell);
                refuse(stated.empty() ? "no reason was stated" : stated);
                continue;
            }
            const double atm = projection->atms[at];
            const double implied = atm * (1.0 + premium);
            const auto smile = qm::place_normal_sabr(implied, years[cell], shape, distances);
            if (!smile) {
                refuse(smile.error());
                continue;
            }
            const qm::sabr_expiry here{.expiry_years = years[cell], .atm = implied};
            if (previous) {
                const auto breach = qm::calendar_breach(*previous, here, shape, distances);
                if (!breach.empty()) {
                    refuse(breach);
                    continue;
                }
            }
            previous = here;
            implied_by_cell[{labels[row], ladder[cell]}] = implied;
            for (std::size_t k = 0; k < distances.size(); ++k)
                out.quotes.push_back({.id = {.ccy = input.ccy,
                                             .expiry = ladder[cell],
                                             .term = labels[row],
                                             .strike = std::string(derived_ir_strike_levels[k])},
                                      .volatility = (*smile)[k],
                                      .window = measured->window_returns[at],
                                      .level = measured->levels[at],
                                      .atm = atm,
                                      .risk_premium = premium,
                                      .implied_atm = implied,
                                      .shape = shape});
        }
    }

    // A long swaption of term a + b from an expiry spans a swaption of term a from it and one of
    // term b from its end: every triple the quoted cells hold is measured.
    const auto expiry_label = [&](double target) -> std::optional<std::string> {
        for (std::size_t i = 0; i < ladder.size(); ++i)
            if (std::abs(years[i] - target) < 1e-9)
                return ladder[i];
        return std::nullopt;
    };
    for (const auto& [long_cell, long_vol] : implied_by_cell) {
        const auto& [long_term, expiry] = long_cell;
        const double whole = *derived_ir_tenor_years(long_term);
        const double start = *derived_ir_tenor_years(expiry);
        for (const auto& [first_cell, first_vol] : implied_by_cell) {
            const auto& [first_term, first_expiry] = first_cell;
            const double a = *derived_ir_tenor_years(first_term);
            if (first_expiry != expiry || !(a < whole))
                continue;
            const auto second_expiry = expiry_label(start + a);
            if (!second_expiry)
                continue;
            for (const auto& [second_cell, second_vol] : implied_by_cell) {
                const auto& [second_term, at_expiry] = second_cell;
                if (at_expiry != *second_expiry ||
                    std::abs(*derived_ir_tenor_years(second_term) - (whole - a)) > 1e-9)
                    continue;
                out.co_terminals.push_back({.expiry = expiry,
                                            .term = long_term,
                                            .first_term = first_term,
                                            .second_expiry = *second_expiry,
                                            .second_term = second_term,
                                            .residual = qm::co_terminal_residual(
                                                long_vol, first_vol, a, second_vol, whole - a)});
            }
        }
    }
    return out;
}

}
