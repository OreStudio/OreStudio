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
#include "ores.refdata.core/service/calendar_materialisation_service.hpp"
#include "ores.analytics.quant/domain/calendar_rule.hpp"
#include "ores.analytics.quant/domain/calendar_ruleset.hpp"
#include "ores.analytics.quant/service/calendar_rule_engine.hpp"
#include "ores.refdata.api/domain/calendar.hpp"
#include "ores.refdata.api/domain/calendar_date.hpp"
#include "ores.refdata.api/domain/calendar_exception.hpp"
#include "ores.refdata.api/domain/calendar_rule.hpp"
#include "ores.refdata.core/mapping/quant_codes.hpp"
#include "ores.refdata.core/repository/calendar_date_repository.hpp"
#include "ores.refdata.core/repository/calendar_date_span_repository.hpp"
#include "ores.refdata.core/repository/calendar_exception_repository.hpp"
#include "ores.refdata.core/repository/calendar_name_repository.hpp"
#include "ores.refdata.core/repository/calendar_repository.hpp"
#include "ores.refdata.core/repository/calendar_rule_repository.hpp"
#include "ores.refdata.core/repository/currency_calendar_repository.hpp"
#include "ores.refdata.core/repository/currency_pair_convention_calendar_repository.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <algorithm>
#include <bitset>
#include <chrono>
#include <cstddef>
#include <exception>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <vector>

namespace ores::refdata::service {

using namespace ores::logging;
namespace quant_domain = ores::analytics::quant::domain;
namespace quant_service = ores::analytics::quant::service;

namespace {

quant_domain::calendar_rule_kind parse_kind(const std::string& s) {
    if (s == "fixed_date")
        return quant_domain::calendar_rule_kind::fixed_date;
    if (s == "nth_weekday_of_month")
        return quant_domain::calendar_rule_kind::nth_weekday_of_month;
    if (s == "last_weekday_of_month")
        return quant_domain::calendar_rule_kind::last_weekday_of_month;
    if (s == "easter_offset")
        return quant_domain::calendar_rule_kind::easter_offset;
    throw std::runtime_error("Unknown calendar_rule kind: " + s);
}

// The shift codes are spelled once, in the quant_codes mapping.
// This wrapper only restates a bad code in the exception type the rest of
// this service throws, so the two never drift apart.
quant_domain::observance_shift parse_shift(const std::string& s) {
    try {
        return mapping::parse_observance_shift_code(s);
    } catch (const std::invalid_argument&) {
        throw std::runtime_error("Unknown observance_shift: " + s);
    }
}

quant_domain::calendar_rule to_quant_rule(const domain::calendar_rule& v) {
    quant_domain::calendar_rule r;
    r.kind = parse_kind(v.kind);
    if (v.month)
        r.month = std::chrono::month{static_cast<unsigned>(*v.month)};
    if (v.day)
        r.day = static_cast<unsigned>(*v.day);
    if (v.weekday)
        r.weekday = std::chrono::weekday{static_cast<unsigned>(*v.weekday)};
    if (v.occurrence)
        r.occurrence = static_cast<unsigned>(*v.occurrence);
    r.day_offset = v.day_offset;
    r.shift = parse_shift(v.shift);
    if (v.effective_from)
        r.effective_from = std::chrono::year{*v.effective_from};
    if (v.effective_to)
        r.effective_to = std::chrono::year{*v.effective_to};
    return r;
}

quant_domain::calendar_exception to_quant_exception(const domain::calendar_exception& v) {
    return quant_domain::calendar_exception{.date = v.exception_date,
                                            .is_business_day = v.is_business_day};
}

// Default materialisation horizon, used when the corresponding
// calendar.materialisation.* system_setting is not configured for this
// tenant -- keeps this service usable before that seed data exists.
constexpr int k_default_start_offset_years = -2;
constexpr int k_default_end_horizon_year = 2050;
// Ceiling on how far out a caller-supplied end_year (from the NATS
// regenerate_calendar_dates_request, or the system-setting fallback) may
// push the materialisation horizon -- without it, an unbounded end_year
// forces the day-by-day loop below to synthesise and write an unbounded
// number of calendar_date rows.
constexpr int k_max_horizon_years_ahead = 100;

int clamp_horizon_year(int horizon_year) {
    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const int max_year = static_cast<int>(today_y) + k_max_horizon_years_ahead;
    return std::min(horizon_year, max_year);
}

// A calendar setting is this component's own, so variability holds no
// registered default for it: the fallback is the caller's to state. The value
// is read through variability's in-process service rather than its store,
// because the store is the component's business and the service is what it
// publishes.
int read_int_setting(ores::variability::service::system_settings_service& settings,
                     const std::string& name,
                     int fallback) {
    const auto raw = settings.get(name);
    if (!raw)
        return fallback;
    try {
        return std::stoi(*raw);
    } catch (const std::exception&) {
        return fallback;
    }
}

std::chrono::year_month_day year_end(std::chrono::year y) {
    return std::chrono::year_month_day{y / std::chrono::December / std::chrono::last};
}

std::chrono::year_month_day year_start(std::chrono::year y) {
    return y / std::chrono::January / 1;
}

bool is_weekend(std::chrono::weekday wd, const std::bitset<7>& weekend_mask) {
    return weekend_mask.test(static_cast<std::size_t>(wd.c_encoding()));
}

} // namespace

calendar_materialisation_service::calendar_materialisation_service(const context& ctx)
    : ctx_(ctx) {}

namespace {

/// One calendar's days over the build's range, as a flag for each day.
struct calendar_days final {
    std::vector<bool> business;
    std::string source;
    std::string commentary;
};

}

std::size_t calendar_materialisation_service::build(const std::vector<std::string>& codes,
                                                    std::optional<std::chrono::year> end_year,
                                                    const progress_callback& progress,
                                                    bool stop_on_error) {
    // Everything the build reads, it reads once: the calendars, the settings,
    // the rules, the exceptions and the span of days already held.
    repository::calendar_repository calendar_repo;
    std::map<std::string, domain::calendar> calendars;
    for (auto& c : calendar_repo.read_latest(ctx_)) {
        const auto own = c.tenant_id == ctx_.tenant_id();
        const auto [it, added] = calendars.try_emplace(c.code, c);
        if (!added && own)
            it->second = std::move(c);
    }

    ores::variability::service::system_settings_service settings(ctx_);
    settings.refresh();
    const auto start_offset = read_int_setting(
        settings, "calendar.materialisation.start_offset_years", k_default_start_offset_years);
    const auto horizon_year =
        clamp_horizon_year(end_year ? static_cast<int>(*end_year) :
                                      read_int_setting(settings,
                                                       "calendar.materialisation.end_horizon",
                                                       k_default_end_horizon_year));
    const auto today_y = std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(
                                                         std::chrono::system_clock::now())}
                             .year();
    const auto range_start = year_start(today_y + std::chrono::years{start_offset});
    const auto range_end = year_end(std::chrono::year{horizon_year});
    const auto first_day = std::chrono::sys_days{range_start};
    const auto day_count =
        range_end < range_start ?
            std::size_t{0} :
            static_cast<std::size_t>((std::chrono::sys_days{range_end} - first_day).count() + 1);

    std::map<std::string, std::vector<domain::calendar_rule>> rules_of;
    for (auto& r : repository::calendar_rule_repository().read_latest(ctx_))
        rules_of[r.calendar_code].push_back(std::move(r));
    // The stored days are the installation's answer to the calendar, so only
    // the installation's exceptions shape them. A party's own exceptions are
    // applied over the stored days when the party reads them, and they are
    // never written into the one copy.
    std::map<std::string, std::vector<domain::calendar_exception>> exceptions_of;
    for (auto& e : repository::calendar_exception_repository().read_latest(ctx_))
        if (!e.party_id)
            exceptions_of[e.calendar_code].push_back(std::move(e));

    std::map<std::string, repository::calendar_date_span> span_of;
    for (auto& s : repository::calendar_date_span_repository().read_own(ctx_))
        span_of.emplace(s.calendar_code, std::move(s));

    // The calendars this session builds: each requested one it owns. A tenant
    // that reads a shared calendar reads the installation's copy, which the
    // installation builds.
    std::vector<std::string> owned;
    for (const auto& code : codes) {
        const auto found = calendars.find(code);
        if (found == calendars.end()) {
            if (stop_on_error)
                throw std::runtime_error("No such calendar: " + code);
            ORES_LOG_SEV(lg(), error)
                << "Failed to materialise calendar " << code << ": no such calendar";
            continue;
        }
        if (found->second.tenant_id != ctx_.tenant_id()) {
            ORES_LOG_SEV(lg(), debug)
                << "Calendar " << code
                << " belongs to the installation, so its days are read and not built here.";
            continue;
        }
        owned.push_back(code);
    }

    // A based calendar's days are its base's with its own exceptions over them,
    // so every calendar at the root of a chain is computed, once, in one call
    // of the rule engine.
    std::map<std::string, std::string> root_of;
    std::string chain_error;
    const auto resolve_root = [&](const std::string& code) -> std::optional<std::string> {
        std::unordered_set<std::string> visited;
        auto current = code;
        while (true) {
            if (!visited.insert(current).second) {
                chain_error = "base_calendar_code cycle detected at: " + current;
                return std::nullopt;
            }
            const auto found = calendars.find(current);
            if (found == calendars.end()) {
                chain_error = "Invalid base_calendar_code: " + current;
                return std::nullopt;
            }
            if (!found->second.base_calendar_code)
                return current;
            current = *found->second.base_calendar_code;
        }
    };
    std::vector<std::string> buildable;
    for (const auto& code : owned) {
        const auto root = resolve_root(code);
        if (!root) {
            if (stop_on_error)
                throw std::runtime_error(chain_error);
            ORES_LOG_SEV(lg(), error)
                << "Failed to materialise calendar " << code << ": " << chain_error;
            continue;
        }
        root_of.emplace(code, *root);
        buildable.push_back(code);
    }

    std::vector<std::string> roots;
    for (const auto& [code, root] : root_of)
        if (std::ranges::find(roots, root) == roots.end())
            roots.push_back(root);

    std::vector<quant_domain::calendar_ruleset> rulesets(roots.size());
    for (std::size_t i = 0; i < roots.size(); ++i) {
        for (const auto& r : rules_of[roots[i]])
            rulesets[i].rules.push_back(to_quant_rule(r));
        for (const auto& e : exceptions_of[roots[i]])
            rulesets[i].exceptions.push_back(to_quant_exception(e));
    }
    const auto holidays = quant_service::calendar_rule_engine::instantiate_holidays_batch(
        rulesets, range_start, range_end);

    std::map<std::string, calendar_days> root_days;
    for (std::size_t i = 0; i < roots.size(); ++i) {
        calendar_days days;
        days.business.resize(day_count);
        for (std::size_t d = 0; d < day_count; ++d) {
            const auto wd = std::chrono::weekday{first_day + std::chrono::days{d}};
            days.business[d] = !is_weekend(wd, rulesets[i].weekend_mask);
        }
        days.source =
            calendars.at(roots[i]).source == "user" ? "user_defined" : "quantlib_computed";
        days.commentary = "Materialised from calendar_rule/calendar_exception";
        root_days.emplace(roots[i], std::move(days));
    }
    for (const auto& h : holidays) {
        const auto offset = (std::chrono::sys_days{h.date} - first_day).count();
        if (offset >= 0 && static_cast<std::size_t>(offset) < day_count)
            root_days.at(roots[h.calendar_index]).business[static_cast<std::size_t>(offset)] =
                false;
    }

    // The rows of each calendar are the days it does not hold yet. When the
    // days it holds fill their span, the span says which they are; otherwise
    // that calendar's days are read.
    const auto actor = ctx_.actor().empty() ? std::string{"system"} : ctx_.actor();
    const auto tenant = ctx_.tenant_id().to_string();
    repository::calendar_date_repository date_repo(ctx_);
    const auto held_days = [&](const std::string& code) {
        std::vector<char> held(day_count, 0);
        const auto span = span_of.find(code);
        if (span == span_of.end())
            return held;
        const auto mark = [&](std::chrono::year_month_day day) {
            const auto offset = (std::chrono::sys_days{day} - first_day).count();
            if (offset >= 0 && static_cast<std::size_t>(offset) < day_count)
                held[static_cast<std::size_t>(offset)] = 1;
        };
        if (span->second.is_whole()) {
            for (auto d = std::chrono::sys_days{span->second.first};
                 d <= std::chrono::sys_days{span->second.last};
                 d += std::chrono::days{1})
                mark(std::chrono::year_month_day{d});
        } else {
            ORES_LOG_SEV(lg(), debug)
                << "The days held of " << code << " leave gaps in their span, reading them";
            for (const auto& row : date_repo.read_latest_by_calendar(code))
                if (row.tenant_id == tenant)
                    mark(row.date);
        }
        return held;
    };

    struct finished_calendar final {
        std::string code;
        std::size_t rows = 0;
    };
    std::vector<domain::calendar_date> batch;
    std::vector<finished_calendar> finished;
    std::size_t written = 0;
    std::size_t done = 0;
    const auto total = buildable.size();

    // The span read found none of these days, so each is claimed as new
    // without a read of its own. A materialisation that ran since is refused
    // with already_exists, and none of the set lands; a run that follows skips
    // the days that exist.
    const auto write_rows = [&](std::vector<domain::calendar_date> rows) {
        const std::vector<ores::utility::domain::precondition> claims(
            rows.size(), {ores::utility::domain::precondition_kind::must_not_exist, std::nullopt});
        date_repo.write(rows, claims);
        written += rows.size();
        std::map<std::string, std::pair<std::chrono::year_month_day, std::chrono::year_month_day>>
            spans;
        for (const auto& row : rows) {
            const auto [span, added] = spans.try_emplace(row.calendar_code, row.date, row.date);
            span->second.first = std::min(span->second.first, row.date);
            span->second.second = std::max(span->second.second, row.date);
        }
        for (const auto& [code, span] : spans)
            record_change(code, span.first, span.second);
    };

    const auto flush = [&] {
        if (!batch.empty()) {
            try {
                write_rows(batch);
            } catch (const std::exception& e) {
                if (stop_on_error)
                    throw;
                // One calendar's refusal must not cost the others their days,
                // so the set is written again one calendar at a time. The rows
                // of a calendar sit together in the set.
                ORES_LOG_SEV(lg(), warn) << "A set of " << batch.size()
                                         << " calendar_date rows was refused, writing it one "
                                            "calendar at a time: "
                                         << e.what();
                for (auto first = batch.begin(); first != batch.end();) {
                    const auto last = std::find_if(first, batch.end(), [&](const auto& row) {
                        return row.calendar_code != first->calendar_code;
                    });
                    try {
                        write_rows({first, last});
                    } catch (const std::exception& calendar_error) {
                        ORES_LOG_SEV(lg(), error)
                            << "Failed to materialise calendar " << first->calendar_code << ": "
                            << calendar_error.what();
                    }
                    first = last;
                }
            }
        }
        for (const auto& c : finished) {
            ++done;
            if (c.rows > 0)
                ORES_LOG_SEV(lg(), info)
                    << "Materialised " << c.rows << " calendar_date rows for " << c.code;
            if (progress)
                progress(done, total, c.code);
        }
        batch.clear();
        finished.clear();
    };

    for (const auto& code : buildable) {
        const auto& cal = calendars.at(code);
        const auto& root = root_of.at(code);
        auto days = root_days.at(root);
        if (code != root) {
            // Each calendar on the way from the root lays its own exceptions
            // over its base's days, in order.
            std::vector<std::string> chain;
            for (auto c = code; c != root; c = *calendars.at(c).base_calendar_code)
                chain.push_back(c);
            for (auto it = chain.rbegin(); it != chain.rend(); ++it)
                for (const auto& e : exceptions_of[*it]) {
                    const auto offset =
                        (std::chrono::sys_days{e.exception_date} - first_day).count();
                    if (offset >= 0 && static_cast<std::size_t>(offset) < day_count)
                        days.business[static_cast<std::size_t>(offset)] = e.is_business_day;
                }
            days.source = "user_adjustment";
            days.commentary = "Materialised from base " + *cal.base_calendar_code +
                              " + calendar_exception overlay";
        }

        // A calendar's rows may span sets: each set stays within batch_rows,
        // and a calendar counts as done once the set that ends it is written.
        const auto held = held_days(code);
        std::size_t rows = 0;
        for (std::size_t d = 0; d < day_count; ++d) {
            if (held[d])
                continue;
            domain::calendar_date row;
            row.tenant_id = tenant;
            row.calendar_code = code;
            row.date = std::chrono::year_month_day{first_day + std::chrono::days{d}};
            row.is_business_day = days.business[d];
            row.source = days.source;
            row.modified_by = actor;
            row.performed_by = "system";
            row.change_reason_code = "system.calendar_materialisation";
            row.change_commentary = days.commentary;
            batch.push_back(std::move(row));
            ++rows;
            if (batch.size() == batch_rows)
                flush();
        }
        finished.push_back({.code = code, .rows = rows});
        if (rows > 0 && batch.empty())
            flush();
    }
    flush();
    return written;
}

std::size_t
calendar_materialisation_service::regenerate(const std::string& calendar_code,
                                             std::optional<std::chrono::year> end_year) {
    return build({calendar_code}, end_year, {}, true);
}

void calendar_materialisation_service::record_change(const std::string& calendar_code,
                                                     std::chrono::year_month_day first,
                                                     std::chrono::year_month_day last) {
    const auto found =
        std::ranges::find(changes_, calendar_code, &messaging::calendar_days_change::calendar_code);
    if (found == changes_.end()) {
        changes_.push_back(
            {.calendar_code = calendar_code, .first_date = first, .last_date = last});
        return;
    }
    found->first_date = std::min(found->first_date, first);
    found->last_date = std::max(found->last_date, last);
}

std::size_t
calendar_materialisation_service::regenerate_all(std::optional<std::chrono::year> end_year,
                                                 const progress_callback& progress) {
    std::vector<std::string> codes;
    for (const auto& c : repository::calendar_repository().read_latest(ctx_))
        if (std::ranges::find(codes, c.code) == codes.end())
            codes.push_back(c.code);
    return build(codes, end_year, progress, false);
}

calendar_materialisation_service::purge_result
calendar_materialisation_service::purge_shared_copies(std::optional<std::string> calendar_code) {
    ORES_LOG_SEV(lg(), debug) << "Purging the tenant's copies of the installation's days."
                              << " calendar_code: " << (calendar_code ? *calendar_code : "all");

    const auto own = ctx_.tenant_id();
    repository::calendar_repository calendars;
    std::set<std::string> owned;
    std::set<std::string> shared;
    for (const auto& c : calendars.read_latest(ctx_)) {
        if (c.tenant_id == own)
            owned.insert(c.code);
        else
            shared.insert(c.code);
    }
    for (const auto& code : owned)
        shared.erase(code);

    if (calendar_code) {
        if (owned.contains(*calendar_code))
            return {};
        if (!shared.contains(*calendar_code))
            throw std::runtime_error("No such calendar: " + *calendar_code);
        shared = {*calendar_code};
    }

    purge_result out;
    repository::calendar_date_repository days(ctx_);
    const auto own_id = own.to_string();
    for (const auto& code : shared) {
        std::size_t removed = 0;
        std::optional<std::chrono::year_month_day> first;
        std::optional<std::chrono::year_month_day> last;
        for (const auto& d : days.read_latest_by_calendar(code)) {
            if (d.tenant_id != own_id)
                continue;
            ++removed;
            first = first ? std::min(*first, d.date) : d.date;
            last = last ? std::max(*last, d.date) : d.date;
        }
        if (removed == 0)
            continue;
        ORES_LOG_SEV(lg(), info) << "Purging " << removed << " day(s) of " << code
                                 << " that the installation holds.";
        days.remove_by_calendar(code);
        record_change(code, *first, *last);
        out.rows_removed += removed;
        ++out.calendars_purged;
    }
    return out;
}

std::size_t
calendar_materialisation_service::regenerate_in_use(std::optional<std::chrono::year> end_year,
                                                    const progress_callback& progress) {
    std::set<std::string> codes;
    for (const auto& link : repository::currency_calendar_repository(ctx_).read_latest())
        codes.insert(link.calendar_code);
    for (const auto& link :
         repository::currency_pair_convention_calendar_repository(ctx_).read_latest())
        codes.insert(link.calendar_code);

    // A name can stand for a calendar that is not defined, such as the null
    // calendar of ORE. Such a code has nothing to build and is left out, so
    // that it does not fail the run.
    std::set<std::string> defined;
    for (const auto& calendar : repository::calendar_repository().read_latest(ctx_))
        defined.insert(calendar.code);
    for (const auto& name : repository::calendar_name_repository().read_latest(ctx_)) {
        std::string_view members{name.calendar_expression};
        while (!members.empty()) {
            const auto comma = members.find(',');
            auto member = members.substr(0, comma);
            members =
                comma == std::string_view::npos ? std::string_view{} : members.substr(comma + 1);
            const auto first = member.find_first_not_of(' ');
            if (first == std::string_view::npos)
                continue;
            member = member.substr(first, member.find_last_not_of(' ') - first + 1);
            if (const auto found = defined.find(std::string{member}); found != defined.end())
                codes.insert(*found);
        }
    }

    return build({codes.begin(), codes.end()}, end_year, progress, true);
}

}
