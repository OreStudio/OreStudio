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
#include "ore_engine_run.hpp"
#include "ores.ore.core/domain/script_library_projection.hpp"
#include "ores.ore.core/log/engine_log.hpp"
#include "ores.ore.core/results/metric_reader.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.platform/process/pid.hpp"
#include "ores.synthetic.core/service/scripted_twins.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.trading.core/repository/script_calibration_repository.hpp"
#include "ores.trading.core/repository/script_calibration_strike_repository.hpp"
#include "ores.trading.core/repository/script_coarsening_repository.hpp"
#include "ores.trading.core/repository/script_repository.hpp"
#include "ores.trading.core/repository/script_result_repository.hpp"
#include "ores.trading.core/repository/script_variant_repository.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <filesystem>
#include <format>
#include <fstream>
#include <iterator>
#include <map>
#include <optional>
#include <regex>
#include <set>
#include <sstream>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

/**
 * @file generated_trade_ore_engine_tests.cpp
 * @brief Runs the ORE engine on the recorded generated trades.
 *
 * Every recorded portfolio goes into one portfolio, which ORE prices with the
 * configuration of its Products example. Each error ORE raises reading or
 * building a trade must be named in the known list, and each line of the list
 * must still be raised, so a family that fixes its trades removes its lines.
 *
 * The same run values each scripted twin and its native trade, and each pair
 * must agree, or its trade type must be on the known list of the pairs that do
 * not, with the reason.
 *
 * ORES_ORE_EXECUTABLE names the engine. ORES_ORE_LIBRARY_PATH, when set, is
 * where the engine finds its shared libraries. The test runs only on Linux,
 * because the ORE engine is built only for Linux; elsewhere it skips.
 */

#if defined(__linux__)
namespace {

namespace fs = std::filesystem;
using ores::synthetic::tests::run_engine;
using ores::synthetic::tests::valuation;
using ores::synthetic::tests::valuations_of;

const std::string recorded_dir = "projects/ores.synthetic/core/tests/data/generated_trades";
const std::string known_errors_file =
    "projects/ores.synthetic/core/tests/data/generated_trades_known_ore_errors.txt";
const std::string twin_differences_file =
    "projects/ores.synthetic/core/tests/data/generated_trades_twin_differences.txt";
const std::string twin_values_file =
    "projects/ores.synthetic/core/tests/data/generated_trades_twin_values.tsv";
const std::string unsampled_file =
    "projects/ores.synthetic/core/tests/data/ore_sample_value_unsampled.txt";
const std::string unsampled_bounds_file =
    "projects/ores.synthetic/core/tests/data/generated_trades_unsampled_bounds.txt";

std::string text_of(const fs::path& path) {
    return ores::platform::filesystem::file::read_content(path);
}

/// A recorded trade: its type, the id it is recorded with and its text.
struct recorded_trade {
    std::string trade_type;
    std::string id;
    std::string text;
};

/// The merged portfolio, and each trade it holds by its id in the run.
struct merged_trades {
    std::string portfolio;
    std::map<std::string, recorded_trade> trades;
};

/// Every recorded trade, each renamed for its file so the merged ids are unique.
merged_trades merged_portfolio() {
    std::vector<fs::path> files;
    for (const auto& entry :
         fs::directory_iterator(ores::testing::project_root::resolve(recorded_dir)))
        if (entry.path().extension() == ".xml")
            files.push_back(entry.path());
    std::sort(files.begin(), files.end());

    const std::regex trade_pattern(R"(<Trade\b[\s\S]*?</Trade>)");
    const std::regex id_pattern(R"re(^<Trade\b[^>]*?\bid="([^"]*)")re");
    const std::regex type_pattern(R"(<TradeType>(\w+)</TradeType>)");
    merged_trades out;
    out.portfolio = "<?xml version=\"1.0\"?>\n<Portfolio>\n";
    for (const auto& file : files) {
        const auto text = text_of(file);
        int count = 0;
        for (auto it = std::sregex_iterator(text.begin(), text.end(), trade_pattern);
             it != std::sregex_iterator();
             ++it) {
            const auto id = file.stem().string() + "-" + std::to_string(++count);
            const auto trade = it->str();
            std::smatch opening;
            REQUIRE(std::regex_search(trade, opening, id_pattern));
            std::smatch type;
            REQUIRE(std::regex_search(trade, type, type_pattern));
            out.trades[id] = {.trade_type = type.str(1), .id = opening.str(1), .text = trade};
            const auto tag = opening.str();
            out.portfolio += tag.substr(0, tag.rfind("id=\"")) + "id=\"" + id + "\"" +
                             trade.substr(tag.size()) + "\n";
        }
    }
    out.portfolio += "</Portfolio>\n";
    return out;
}

/// The script library the store holds, which is the system tenant's.
ores::ore::domain::script_library_rows script_library_from_store() {
    namespace repo = ores::trading::repository;
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context().with_tenant(ores::utility::uuid::tenant_id::system(), h.db_user());
    ores::ore::domain::script_library_rows rows;
    rows.scripts = repo::script_repository().read_latest(ctx);
    rows.variants = repo::script_variant_repository().read_latest(ctx);
    rows.results = repo::script_result_repository().read_latest(ctx);
    rows.calibrations = repo::script_calibration_repository().read_latest(ctx);
    rows.calibration_strikes = repo::script_calibration_strike_repository().read_latest(ctx);
    rows.coarsenings = repo::script_coarsening_repository().read_latest(ctx);
    return rows;
}

/// The example's configuration, pricing only, so the run builds every trade once.
std::map<std::string, recorded_trade> stage_input(const fs::path& input) {
    auto merged = merged_portfolio();
    ores::synthetic::tests::stage_products_input(input, merged.portfolio);

    // The run reads the script library the store holds, not the copy ORE ships,
    // so a script the rows lose fails the run that needs it.
    const auto library = script_library_from_store();
    REQUIRE(library.scripts.size() == 54u);
    ores::platform::filesystem::file::write_content(
        input / "scriptlibrary.xml", ores::ore::domain::write_script_library(library));
    return std::move(merged.trades);
}

/// What one ORE run over the recorded trades leaves behind.
struct engine_run {
    fs::path dir;
    int exit_code = -1;
    std::string structured_log;
    std::string npv_report;
    std::map<std::string, recorded_trade> trades;
};

/// The one ORE run every test here reads, made on first use.
const engine_run& the_engine_run(const std::string& executable) {
    static const engine_run run = [&] {
        engine_run out;
        // A failed run leaves its directory behind, so ORE's output can be read;
        // a run that succeeds is held in memory and its directory removed.
        out.dir =
            fs::temp_directory_path() / ("ores_generated_trades_ore_engine_" +
                                         std::to_string(ores::platform::process::current_pid()));
        fs::remove_all(out.dir);
        out.trades = stage_input(out.dir / "Input");
        out.exit_code = run_engine(executable, out.dir);
        if (const auto log = out.dir / "Output" / "log_structured.json"; fs::exists(log))
            out.structured_log = text_of(log);
        if (const auto npv = out.dir / "Output" / "npv.csv"; fs::exists(npv))
            out.npv_report = text_of(npv);
        if (out.exit_code == 0 && !out.structured_log.empty() && !out.npv_report.empty())
            fs::remove_all(out.dir);
        return out;
    }();
    return run;
}

std::set<std::string> known_errors() {
    std::set<std::string> lines;
    std::istringstream text(text_of(ores::testing::project_root::resolve(known_errors_file)));
    for (std::string line; std::getline(text, line);) {
        if (line.ends_with('\r'))
            line.pop_back();
        if (!line.empty() && !line.starts_with("#"))
            lines.insert(line);
    }
    return lines;
}

/*
 * The kind of an error, from its message alone. A message that names something
 * the run's market or reference data lacks is market data; one that names a
 * pricing engine or builder the configuration lacks is engine configuration.
 * Anything else is the trade's own fault, which no known list may hold.
 */
struct error_pattern {
    std::string_view kind;
    std::regex message;
};

const std::vector<error_pattern>& error_patterns() {
    static const std::vector<error_pattern> patterns = {
        {"market_data", std::regex(R"(^did not find object '.*' of type .* under configuration )")},
        {"market_data", std::regex(R"(^did not find object \S+ in \w+Curves$)")},
        {"market_data", std::regex(R"(^No CreditIndex (reference|constituents) data for )")},
        {"market_data", std::regex(R"(needs credit index reference data for ID )")},
        {"market_data",
         std::regex(
             R"(BondFactory: could not build bond '.*': no reference data given or no suitable builder)")},
        // A bond that names its security with no reference data for it in the
        // run, as a CBO's basket bond does, states none of the security's terms.
        {"market_data",
         std::regex(R"(^BondData invalid: missing .* - check if reference data is set up for )")},
        /*
         * A CBO takes its structure from the reference data its structure id
         * names. When the run holds none, ORE lists every structure element as
         * missing; a structure missing only some is the trade's own fault. The
         * list is the one ORE 3d75a6908 states, in cbo.cpp.
         */
        {"market_data",
         std::regex(R"(^CBO \S+ expects SeniorFee SubordinatedFee EquityKicker FeeDayCounter )"
                    R"(Currency DayCounter PaymentConvention ScheduleData BondBasketData )"
                    R"(TrancheData elements$)")},
        {"engine_configuration",
         std::regex(R"(^No Pricing Engine configuration was provided for trade type )")},
        {"engine_configuration", std::regex(R"(^No EngineBuilder for )")},
    };
    return patterns;
}

std::string kind_of(const std::string& message) {
    for (const auto& pattern : error_patterns())
        if (std::regex_search(message, pattern.message))
            return std::string(pattern.kind);
    return "trade";
}

std::set<std::string> raised_errors(const std::string& structured_log) {
    using namespace ores::ore::log;
    std::set<std::string> lines;
    for (const auto& event : parse_engine_log_json(structured_log, "log_structured.json"))
        if (event.scope == "Trade")
            lines.insert(kind_of(event.message) + "\t" + field_of(event, "tradeType") + "\t" +
                         field_of(event, "exceptionType") + "\t" + event.message);
    return lines;
}

/*
 * Rewrites the known list as the errors the run raised, keeping the comments
 * that head the file. A trade's own error is never written: it must be fixed,
 * so the run still fails on it.
 */
void record_known_errors(const std::set<std::string>& raised) {
    const auto path = ores::testing::project_root::resolve(known_errors_file);
    std::string out;
    std::istringstream text(text_of(path));
    for (std::string line; std::getline(text, line) && line.starts_with("#");)
        out += line + "\n";
    for (const auto& line : raised)
        if (!line.starts_with("trade\t"))
            out += line + "\n";
    std::ofstream file(path, std::ios::binary);
    file << out;
    REQUIRE(file.good());
}

std::string lines_of(const std::set<std::string>& lines) {
    std::string out;
    for (const auto& line : lines)
        out += "\n  " + line;
    return out;
}

/// A native trade and its scripted twin, as the run values them.
struct twin_pair {
    std::string trade_type;
    std::string native_id;
    valuation native;
    valuation twin;
};

/*
 * Two values agree when they differ by no more than a millionth of the larger,
 * and by at least a cent, so values near zero still agree. Both trades price on
 * the same engines and inputs, so a pair that agrees agrees to the cent.
 */
constexpr double relative_tolerance = 1e-6;
constexpr double absolute_floor = 0.01;

bool agrees(const twin_pair& pair) {
    if (!pair.native.npv || !pair.twin.npv || pair.native.currency != pair.twin.currency)
        return false;
    const auto a = *pair.native.npv;
    const auto b = *pair.twin.npv;
    return std::abs(a - b) <=
           std::max(relative_tolerance * std::max(std::abs(a), std::abs(b)), absolute_floor);
}

/// The pairs the run values, and the natives of a twinned type with no twin recorded.
struct twin_pairing {
    std::vector<twin_pair> pairs;
    std::set<std::string> unpaired;
};

/// Every recorded native trade whose twin is recorded too, with the two values.
twin_pairing twin_pairs(const engine_run& run) {
    const auto values = valuations_of(run.npv_report);
    const auto value_of = [&](const std::string& run_id) {
        const auto it = values.find(run_id);
        return it == values.end() ? valuation{} : it->second;
    };
    std::map<std::string, std::string> scripted;
    for (const auto& [run_id, trade] : run.trades)
        if (trade.trade_type == "ScriptedTrade")
            REQUIRE(scripted.emplace(trade.id, run_id).second);

    twin_pairing out;
    std::set<std::string> twinned;
    std::vector<recorded_trade> alone;
    for (const auto& [run_id, trade] : run.trades) {
        if (trade.trade_type == "ScriptedTrade")
            continue;
        const auto twin_id = boost::uuids::to_string(ores::synthetic::service::twin_id_for(
            boost::uuids::string_generator()(trade.id), trade.trade_type));
        const auto twin = scripted.find(twin_id);
        if (twin == scripted.end()) {
            alone.push_back(trade);
            continue;
        }
        twinned.insert(trade.trade_type);
        out.pairs.push_back({.trade_type = trade.trade_type,
                             .native_id = trade.id,
                             .native = value_of(run_id),
                             .twin = value_of(twin->second)});
    }
    for (const auto& trade : alone)
        if (twinned.contains(trade.trade_type))
            out.unpaired.insert(trade.trade_type + " " + trade.id);
    std::ranges::sort(out.pairs, [](const auto& l, const auto& r) {
        return std::tie(l.trade_type, l.native_id) < std::tie(r.trade_type, r.native_id);
    });
    return out;
}

/*
 * A trade type whose pairs do not agree. The bound is the largest relative
 * difference its pairs may show, or "unvalued" when one trade of each pair has
 * no value, so a listed type does not hide a pair that differs further.
 */
struct known_difference {
    std::string bound;
    std::string reason;
};

bool within(const twin_pair& pair, const std::string& bound) {
    if (bound == "unvalued")
        return !pair.native.npv || !pair.twin.npv;
    if (!pair.native.npv || !pair.twin.npv || pair.native.currency != pair.twin.currency)
        return false;
    const auto a = *pair.native.npv;
    const auto b = *pair.twin.npv;
    return std::abs(a - b) <= std::stod(bound) * std::max(std::abs(a), std::abs(b));
}

/// The known list: each trade type whose pairs do not agree, its bound and the reason.
std::map<std::string, known_difference> twin_differences() {
    std::map<std::string, known_difference> out;
    std::istringstream text(text_of(ores::testing::project_root::resolve(twin_differences_file)));
    for (std::string line; std::getline(text, line);) {
        if (line.ends_with('\r'))
            line.pop_back();
        if (line.empty() || line.starts_with("#"))
            continue;
        const auto first = line.find('\t');
        const auto second = line.find('\t', first == std::string::npos ? first : first + 1);
        INFO("known difference line: " << line);
        REQUIRE(second != std::string::npos);
        out[line.substr(0, first)] = {.bound = line.substr(first + 1, second - first - 1),
                                      .reason = line.substr(second + 1)};
    }
    return out;
}

std::string figure_of(const valuation& v) {
    return v.npv ? std::format("{:.2f}", *v.npv) : std::string("unvalued");
}

/// Writes each pair's two values and their difference, for a reader to review.
void record_twin_values(const std::vector<twin_pair>& pairs) {
    std::string out =
        "# Each scripted twin's value beside its native trade's, from the ORE run of\n"
        "# the recorded trades. ORES_UPDATE_GENERATED_TRADES=1 rewrites it.\n"
        "trade_type\tnative_id\tnative_npv\tnative_currency\ttwin_npv\t"
        "twin_currency\tdifference\tagrees\n";
    for (const auto& p : pairs) {
        std::string difference = "-";
        if (p.native.npv && p.twin.npv) {
            const auto d = *p.twin.npv - *p.native.npv;
            // Half a cent either way prints as zero, so the report shows no -0.00.
            difference = std::format("{:.2f}", std::abs(d) < 0.005 ? 0.0 : d);
        }
        out += p.trade_type + "\t" + p.native_id + "\t" + figure_of(p.native) + "\t" +
               p.native.currency + "\t" + figure_of(p.twin) + "\t" + p.twin.currency + "\t" +
               difference + "\t" + (agrees(p) ? "yes" : "no") + "\n";
    }
    std::ofstream file(ores::testing::project_root::resolve(twin_values_file), std::ios::binary);
    file << out;
    REQUIRE(file.good());
}

/// Each recorded pair's trade type, native id and whether it agrees, from the report.
std::set<std::string> recorded_agreement() {
    std::set<std::string> out;
    std::istringstream text(text_of(ores::testing::project_root::resolve(twin_values_file)));
    for (std::string line; std::getline(text, line);) {
        if (line.empty() || line.starts_with("#") || line.starts_with("trade_type\t"))
            continue;
        const auto first = line.find('\t');
        const auto second = line.find('\t', first + 1);
        const auto last = line.rfind('\t');
        REQUIRE(second != std::string::npos);
        out.insert(line.substr(0, second) + "\t" + line.substr(last + 1));
    }
    return out;
}

/// The lines of a tab-separated data file, without its comments, each split at its tabs.
std::vector<std::vector<std::string>> fields_of(const std::string& file) {
    std::vector<std::vector<std::string>> out;
    std::istringstream text(text_of(ores::testing::project_root::resolve(file)));
    for (std::string line; std::getline(text, line);) {
        if (line.ends_with('\r'))
            line.pop_back();
        if (line.empty() || line.starts_with("#"))
            continue;
        std::vector<std::string> fields;
        std::istringstream split(line);
        for (std::string field; std::getline(split, field, '\t');)
            fields.push_back(field);
        out.push_back(std::move(fields));
    }
    return out;
}

/// Whether every recorded trade of a type values within its bound, beyond it, or not at all.
enum class bound_state { within, breaches, unvalued };

/// The bound a type ORE ships no sample of is held to, and why.
struct value_bound {
    double bound = 0.0;
    bound_state state = bound_state::within;
    std::string reason;
};

std::map<std::string, value_bound> unsampled_bounds() {
    const std::map<std::string, bound_state> states = {{"within", bound_state::within},
                                                       {"breaches", bound_state::breaches},
                                                       {"unvalued", bound_state::unvalued}};
    std::map<std::string, value_bound> out;
    for (const auto& fields : fields_of(unsampled_bounds_file)) {
        INFO("bound line: " << fields.front());
        REQUIRE(fields.size() == 4u);
        const auto state = states.find(fields[2]);
        REQUIRE(state != states.end());
        REQUIRE_FALSE(fields[3].empty());
        REQUIRE_FALSE(out.contains(fields[0]));
        std::size_t parsed = 0;
        const auto bound = std::stod(fields[1], &parsed);
        REQUIRE(parsed == fields[1].size());
        out[fields[0]] = {.bound = bound, .state = state->second, .reason = fields[3]};
    }
    return out;
}

/// A recorded trade's absolute NPV against its notional, and where the notional came from.
struct value_ratio {
    std::string trade;
    double ratio = 0.0;
    std::string notional_source;
};

/// The first amount a trade states in the element, if it states one.
std::optional<double> stated_amount(const std::string& trade, const std::string& element) {
    std::smatch match;
    if (!std::regex_search(trade, match, std::regex("<" + element + R"(>\s*(-?[0-9.]+)\s*<)")))
        return std::nullopt;
    return std::stod(match.str(1));
}

/*
 * Each valued trade of the run's unsampled types, as the ratio of its absolute
 * NPV to its notional. The notional is the one ORE reports, against the NPV in
 * the base currency; where ORE reports none, it is the trade's own Notional, or
 * else its Quantity, against the NPV in the trade's currency.
 */
/// Each unsampled type's valued trades, and how many trades of it the run holds.
struct unsampled_values {
    std::map<std::string, std::vector<value_ratio>> ratios;
    std::map<std::string, std::size_t> recorded;
};

unsampled_values unsampled_ratios(const engine_run& run, const std::set<std::string>& types) {
    const auto read = ores::ore::results::read_metrics_for_file(run.npv_report, "npv.csv");
    REQUIRE(read.refusals.empty());
    std::map<std::string, std::map<std::string, double>> measures;
    std::set<std::string> failed;
    for (const auto& metric : read.metrics) {
        measures[metric.subject][metric.measure] = metric.value;
        for (const auto& [name, value] : metric.qualifiers)
            if (name == "TradeType" && value == "Failed")
                failed.insert(metric.subject);
    }
    unsampled_values out;
    for (const auto& [run_id, trade] : run.trades) {
        if (!types.contains(trade.trade_type))
            continue;
        ++out.recorded[trade.trade_type];
        if (failed.contains(run_id) || !measures.contains(run_id))
            continue;
        const auto& m = measures.at(run_id);
        const auto measure = [&](const std::string& name) -> std::optional<double> {
            const auto it = m.find(name);
            return it == m.end() ? std::nullopt : std::optional<double>(it->second);
        };
        auto ratio = value_ratio{.trade = run_id};
        if (const auto notional = measure("Notional(Base)"); notional && *notional != 0.0) {
            ratio.ratio = std::abs(measure("NPV(Base)").value_or(0.0) / *notional);
            ratio.notional_source = "ORE";
        } else {
            const auto stated = stated_amount(trade.text, "Notional");
            const auto amount = stated ? stated : stated_amount(trade.text, "Quantity");
            INFO(run_id << " has no notional ORE reports, and states no Notional or Quantity");
            REQUIRE(amount);
            REQUIRE(*amount != 0.0);
            ratio.ratio = std::abs(measure("NPV").value_or(0.0) / *amount);
            ratio.notional_source = stated ? "Notional" : "Quantity";
        }
        out.ratios[trade.trade_type].push_back(ratio);
    }
    return out;
}
}
#endif

TEST_CASE("the ORE engine raises only the known errors on the recorded trades",
          "[synthetic][ore][generated][ore_engine][external]") {
#if !defined(__linux__)
    SKIP("The ORE engine is built only for Linux.");
#else
    const auto executable =
        ores::platform::environment::environment::get_value("ORES_ORE_EXECUTABLE");
    if (!executable || executable->empty())
        SKIP("ORES_ORE_EXECUTABLE names no ORE engine.");

    const auto& run = the_engine_run(*executable);
    INFO("run directory, kept when the run fails: " << run.dir.string());
    REQUIRE(run.exit_code == 0);
    REQUIRE_FALSE(run.structured_log.empty());

    const auto raised = raised_errors(run.structured_log);
    if (ores::platform::environment::environment::get_value("ORES_UPDATE_GENERATED_TRADES") == "1")
        record_known_errors(raised);
    const auto known = known_errors();
    std::set<std::string> unexpected;
    std::set<std::string> no_longer_raised;
    std::ranges::set_difference(raised, known, std::inserter(unexpected, unexpected.end()));
    std::ranges::set_difference(
        known, raised, std::inserter(no_longer_raised, no_longer_raised.end()));

    std::set<std::string> of_the_trade;
    for (const auto& line : raised)
        if (line.starts_with("trade\t"))
            of_the_trade.insert(line);

    INFO("raised but not known:" << lines_of(unexpected));
    INFO("known but no longer raised:" << lines_of(no_longer_raised));
    INFO("errors the trade causes, which must be fixed, not listed:" << lines_of(of_the_trade));
    CHECK(unexpected.empty());
    CHECK(no_longer_raised.empty());
    CHECK(of_the_trade.empty());
#endif
}

TEST_CASE("each scripted twin values as its native trade does, or is known to differ",
          "[synthetic][ore][generated][ore_engine][external]") {
#if !defined(__linux__)
    SKIP("The ORE engine is built only for Linux.");
#else
    const auto executable =
        ores::platform::environment::environment::get_value("ORES_ORE_EXECUTABLE");
    if (!executable || executable->empty())
        SKIP("ORES_ORE_EXECUTABLE names no ORE engine.");

    const auto& run = the_engine_run(*executable);
    INFO("run directory, kept when the run fails: " << run.dir.string());
    REQUIRE(run.exit_code == 0);
    REQUIRE_FALSE(run.npv_report.empty());

    const auto pairing = twin_pairs(run);
    const auto& pairs = pairing.pairs;
    REQUIRE_FALSE(pairs.empty());
    INFO("natives of a twinned type whose twin is not recorded:" << lines_of(pairing.unpaired));
    CHECK(pairing.unpaired.empty());
    if (ores::platform::environment::environment::get_value("ORES_UPDATE_GENERATED_TRADES") == "1")
        record_twin_values(pairs);

    const auto known = twin_differences();
    std::set<std::string> differing;
    std::set<std::string> beyond_bound;
    std::set<std::string> agreement;
    std::string report;
    for (const auto& p : pairs) {
        report += "\n  " + p.trade_type + " " + p.native_id + ": native " + figure_of(p.native) +
                  " " + p.native.currency + ", twin " + figure_of(p.twin) + " " + p.twin.currency;
        agreement.insert(p.trade_type + "\t" + p.native_id + "\t" + (agrees(p) ? "yes" : "no"));
        if (agrees(p))
            continue;
        differing.insert(p.trade_type);
        const auto listed = known.find(p.trade_type);
        if (listed != known.end() && !within(p, listed->second.bound))
            beyond_bound.insert(p.trade_type + " " + p.native_id);
    }
    std::set<std::string> listed;
    for (const auto& [type, difference] : known) {
        listed.insert(type);
        INFO("the known difference of " << type << " states no reason");
        CHECK_FALSE(difference.reason.empty());
    }
    std::set<std::string> unexplained;
    std::set<std::string> now_agreeing;
    std::ranges::set_difference(differing, listed, std::inserter(unexplained, unexplained.end()));
    std::ranges::set_difference(listed, differing, std::inserter(now_agreeing, now_agreeing.end()));

    INFO("pairs:" << report);
    INFO("differ but not known:" << lines_of(unexplained));
    INFO("known but now agree, so remove them:" << lines_of(now_agreeing));
    INFO("known but beyond the bound their line states:" << lines_of(beyond_bound));
    CHECK(unexplained.empty());
    CHECK(now_agreeing.empty());
    CHECK(beyond_bound.empty());

    // The report a reader reviews states the pairs the run values.
    INFO("rerun with ORES_UPDATE_GENERATED_TRADES=1 to record the report again");
    CHECK(agreement == recorded_agreement());
#endif
}

TEST_CASE("each type ORE ships no sample of values within its stated bound",
          "[synthetic][ore][generated][ore_engine][external]") {
#if !defined(__linux__)
    SKIP("The ORE engine is built only for Linux.");
#else
    const auto executable =
        ores::platform::environment::environment::get_value("ORES_ORE_EXECUTABLE");
    if (!executable || executable->empty())
        SKIP("ORES_ORE_EXECUTABLE names no ORE engine.");

    const auto& run = the_engine_run(*executable);
    INFO("run directory, kept when the run fails: " << run.dir.string());
    REQUIRE(run.exit_code == 0);
    REQUIRE_FALSE(run.npv_report.empty());

    std::set<std::string> unsampled;
    for (const auto& fields : fields_of(unsampled_file))
        unsampled.insert(fields.front());
    const auto bounds = unsampled_bounds();
    std::set<std::string> bounded;
    for (const auto& [type, bound] : bounds)
        bounded.insert(type);
    std::set<std::string> unbounded;
    std::set<std::string> not_unsampled;
    std::ranges::set_difference(unsampled, bounded, std::inserter(unbounded, unbounded.end()));
    std::ranges::set_difference(
        bounded, unsampled, std::inserter(not_unsampled, not_unsampled.end()));
    INFO("unsampled types with no bound:" << lines_of(unbounded));
    INFO("bounds of types the unsampled list does not name:" << lines_of(not_unsampled));
    CHECK(unbounded.empty());
    CHECK(not_unsampled.empty());

    const auto values = unsampled_ratios(run, unsampled);
    static const std::vector<value_ratio> none;
    std::string report;
    std::set<std::string> wrong_state;
    std::set<std::string> partly_valued;
    for (const auto& [type, bound] : bounds) {
        const auto it = values.ratios.find(type);
        const auto& valued = it == values.ratios.end() ? none : it->second;
        const auto recorded = values.recorded.contains(type) ? values.recorded.at(type) : 0u;
        // A type whose trades value is judged on all of them, so a trade that stops building fails.
        if (!valued.empty() && valued.size() != recorded)
            partly_valued.insert(std::format("{}: {} of {} value", type, valued.size(), recorded));
        // A cent's rounding on a ratio of exactly the bound, as cash gives, stays within it.
        const auto beyond = std::ranges::count_if(
            valued, [&](const auto& r) { return r.ratio > bound.bound * (1.0 + 1e-9); });
        for (const auto& r : valued)
            report += std::format("\n  {} {} {:.4g} against {} bound {:g}",
                                  type,
                                  r.trade,
                                  r.ratio,
                                  r.notional_source,
                                  bound.bound);
        const auto state = valued.empty() ? bound_state::unvalued :
                           beyond > 0     ? bound_state::breaches :
                                            bound_state::within;
        if (state != bound.state)
            wrong_state.insert(type);
    }
    INFO("ratios:" << report);
    INFO("types whose recorded trades are not in the state their bound states:"
         << lines_of(wrong_state));
    CHECK(wrong_state.empty());
    INFO("types some of whose recorded trades do not value:" << lines_of(partly_valued));
    CHECK(partly_valued.empty());
#endif
}
