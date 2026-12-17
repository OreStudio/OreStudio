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
#include "ores.logging/logger.hpp"
#include "ores.ore.core/planner/ore_import_planner.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.testing/calendar_names_seed.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.trading.api/domain/instrument.hpp"
#include "test_helpers.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <filesystem>
#include <set>
#include <stdexcept>
#include <variant>

namespace {

// Build a minimal scan_result pointing at a legacy ORE example directory
ores::ore::scanner::scan_result make_scan_result(const std::filesystem::path& root) {
    ores::ore::scanner::scan_result r;
    r.root = root;

    // Look for currencyconfig.xml / currencies.xml
    const auto currency_xml = root / "currencies.xml";
    const auto currency_cfg = root / "currencyconfig.xml";
    if (std::filesystem::exists(currency_cfg))
        r.currency_files.push_back(currency_cfg);
    else if (std::filesystem::exists(currency_xml))
        r.currency_files.push_back(currency_xml);

    // Collect portfolio XML files
    for (const auto& entry : std::filesystem::recursive_directory_iterator(root)) {
        if (!entry.is_regular_file())
            continue;
        if (entry.path().extension() != ".xml")
            continue;
        const auto fname = entry.path().filename().string();
        if (fname.starts_with("portfolio"))
            r.portfolio_files.push_back(entry.path());
    }
    return r;
}

ores::ore::planner::import_choices default_choices(const std::filesystem::path& /*root*/) {
    ores::ore::planner::import_choices c;
    c.parent_portfolio_name = "Example1";
    c.create_parent_portfolio = true;
    c.hierarchy_strip = {"Input"};
    return c;
}

// Copy one ORE example document into a fresh temporary directory at the
// given path relative to that directory's root. The caller owns the
// directory and removes it when done.
std::filesystem::path stage_document(const std::filesystem::path& source,
                                     const std::filesystem::path& relative) {
    const auto root = std::filesystem::temp_directory_path() /
                      ("ore_upload_" + boost::uuids::to_string(boost::uuids::random_generator()()));
    std::filesystem::create_directories((root / relative).parent_path());
    std::filesystem::copy_file(source, root / relative);
    return root;
}

ores::ore::scanner::scan_result scan_one_portfolio(const std::filesystem::path& root,
                                                   const std::filesystem::path& relative) {
    ores::ore::scanner::scan_result sr;
    sr.root = root;
    sr.portfolio_files = {root / relative};
    return sr;
}

}

using ores::ore::planner::ore_import_planner;
using ores::ore::planner::currency_import_mode;
using namespace ores::logging;

// =============================================================================
// Currency tests
// =============================================================================

namespace {

// The domain holds a calendar date; the ORE XML holds its ISO-8601 spelling.
[[maybe_unused]] std::string ore_iso(const std::chrono::year_month_day& d) {
    return ores::platform::time::datetime::to_iso8601_date(d);
}

[[maybe_unused]] std::string ore_iso(const std::optional<std::chrono::year_month_day>& d) {
    return d ? ores::platform::time::datetime::to_iso8601_date(*d) : std::string{};
}

} // namespace

TEST_CASE("plan_includes_all_currencies_when_mode_is_all", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1/Input");
    const auto sr = make_scan_result(root);

    if (sr.currency_files.empty()) {
        SUCCEED("No currency file in Example_1/Input — skipping");
        return;
    }

    auto choices = default_choices(root);
    choices.currency_mode = currency_import_mode::all;

    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    ORES_LOG_SEV(lg, info) << "Currencies in plan: " << plan.currencies.size();
    CHECK(!plan.currencies.empty());
}

TEST_CASE("plan_skips_existing_iso_codes_when_mode_is_missing_only",
          "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1/Input");
    const auto sr = make_scan_result(root);

    if (sr.currency_files.empty()) {
        SUCCEED("No currency file in Example_1/Input — skipping");
        return;
    }

    auto choices = default_choices(root);
    choices.currency_mode = currency_import_mode::missing_only;

    // First run — no existing codes
    ore_import_planner planner_all(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan_all = planner_all.plan();
    const std::size_t total = plan_all.currencies.size();
    ORES_LOG_SEV(lg, info) << "All currencies: " << total;

    // Collect all ISO codes from the plan
    std::set<std::string> all_codes;
    for (const auto& c : plan_all.currencies)
        all_codes.insert(c.iso_code);

    // Second run — mark all as existing → plan should have zero currencies
    ore_import_planner planner_none(sr, all_codes, choices, ores::testing::seeded_calendar_names());
    const auto plan_none = planner_none.plan();

    ORES_LOG_SEV(lg, info) << "Currencies after filtering: " << plan_none.currencies.size();
    CHECK(plan_none.currencies.empty());

    // Third run — mark only half as existing
    if (total >= 2) {
        std::set<std::string> half_codes;
        std::size_t idx = 0;
        for (const auto& c : plan_all.currencies) {
            if (idx++ % 2 == 0)
                half_codes.insert(c.iso_code);
        }
        ore_import_planner planner_half(
            sr, half_codes, choices, ores::testing::seeded_calendar_names());
        const auto plan_half = planner_half.plan();
        ORES_LOG_SEV(lg, info) << "Currencies with half filtered: " << plan_half.currencies.size();
        CHECK(plan_half.currencies.size() < total);
        CHECK(plan_half.currencies.size() > 0);
    }
}

// =============================================================================
// Portfolio / book tests
// =============================================================================

TEST_CASE("plan_creates_portfolios_and_books_from_portfolio_files",
          "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1");
    auto sr = make_scan_result(root / "Input");
    sr.root = root;

    // Add Input/ portfolio files relative to root
    sr.portfolio_files.clear();
    for (const auto& entry : std::filesystem::recursive_directory_iterator(root)) {
        if (!entry.is_regular_file())
            continue;
        if (entry.path().extension() != ".xml")
            continue;
        if (entry.path().filename().string().starts_with("portfolio"))
            sr.portfolio_files.push_back(entry.path());
    }

    if (sr.portfolio_files.empty()) {
        SUCCEED("No portfolio files in Example_1 — skipping");
        return;
    }

    auto choices = default_choices(root);
    choices.create_parent_portfolio = true;
    choices.parent_portfolio_name = "Example1";

    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    ORES_LOG_SEV(lg, info) << "Portfolios: " << plan.portfolios.size()
                           << ", Books: " << plan.books.size()
                           << ", Trades: " << plan.trades.size();

    // With create_parent_portfolio, we always have at least one portfolio
    CHECK(!plan.portfolios.empty());
    // We must have at least one book per portfolio file
    CHECK(plan.books.size() >= sr.portfolio_files.size());
}

// The import is run more than once by design: an operator re-runs it after a
// failure, and a nightly job re-runs it over a directory that grew. A second run
// that named the trades afresh would book every one of them again, so the plan is
// the same plan twice.
TEST_CASE("the_same_import_planned_twice_names_the_same_trades", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1");
    auto sr = make_scan_result(root / "Input");
    sr.root = root;
    sr.portfolio_files.clear();
    for (const auto& entry : std::filesystem::recursive_directory_iterator(root)) {
        if (!entry.is_regular_file() || entry.path().extension() != ".xml")
            continue;
        if (entry.path().filename().string().starts_with("portfolio"))
            sr.portfolio_files.push_back(entry.path());
    }
    if (sr.portfolio_files.empty()) {
        SUCCEED("No portfolio files in Example_1 — skipping");
        return;
    }

    auto choices = default_choices(root);
    choices.create_parent_portfolio = true;
    choices.parent_portfolio_name = "Example1";

    const auto first =
        ore_import_planner(sr, {}, choices, ores::testing::seeded_calendar_names()).plan();
    const auto second =
        ore_import_planner(sr, {}, choices, ores::testing::seeded_calendar_names()).plan();

    REQUIRE(!first.trades.empty());
    REQUIRE(first.trades.size() == second.trades.size());

    std::vector<std::string> first_ids;
    std::vector<std::string> second_ids;
    for (const auto& trade : first.trades)
        first_ids.push_back(boost::uuids::to_string(trade.anchor.id));
    for (const auto& trade : second.trades)
        second_ids.push_back(boost::uuids::to_string(trade.anchor.id));

    ORES_LOG_SEV(lg, info) << "Planned " << first_ids.size() << " trades twice";
    CHECK(first_ids == second_ids);
    // Distinct within one plan, or the second trade of a file would collide
    // with the first when it is booked.
    const std::set<std::string> distinct(first_ids.begin(), first_ids.end());
    CHECK(distinct.size() == first_ids.size());
}

// A portfolio directory above the books is what gives every book a parent.
// The wrapping parent portfolio sits above that directory, so it adds one
// portfolio to the plan and nothing else.
TEST_CASE("plan_with_parent_portfolio_has_one_extra_portfolio", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto source =
        ores::testing::ore_path("examples/Products/Example_Trades/Cash_BondRepo_and_Bond.xml");
    if (!std::filesystem::exists(source)) {
        SUCCEED("No Cash_BondRepo_and_Bond.xml — skipping");
        return;
    }
    const auto root = stage_document(source, "Books/portfolio_nested.xml");
    const auto sr = scan_one_portfolio(root, "Books/portfolio_nested.xml");

    // Run once without parent portfolio
    auto choices_no_parent = default_choices(root);
    choices_no_parent.create_parent_portfolio = false;
    ore_import_planner p1(sr, {}, choices_no_parent, ores::testing::seeded_calendar_names());
    const auto plan_no_parent = p1.plan();

    // Run with parent portfolio
    auto choices_with_parent = default_choices(root);
    choices_with_parent.create_parent_portfolio = true;
    choices_with_parent.parent_portfolio_name = "Root";
    ore_import_planner p2(sr, {}, choices_with_parent, ores::testing::seeded_calendar_names());
    const auto plan_with_parent = p2.plan();

    ORES_LOG_SEV(lg, info) << "Without parent: " << plan_no_parent.portfolios.size()
                           << " portfolios. With parent: " << plan_with_parent.portfolios.size()
                           << " portfolios.";

    CHECK(plan_with_parent.portfolios.size() == plan_no_parent.portfolios.size() + 1);

    std::error_code ec;
    std::filesystem::remove_all(root, ec);
}

// A flat upload holds its portfolio files at the root, so the hierarchy
// builder makes book nodes with no portfolio above them. The wrapping
// parent portfolio is the only thing that can give those books a parent,
// and a book without one cannot be saved.
TEST_CASE("plan_rejects_a_flat_upload_with_no_parent_portfolio", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto source =
        ores::testing::ore_path("examples/Products/Example_Trades/Cash_BondRepo_and_Bond.xml");
    if (!std::filesystem::exists(source)) {
        SUCCEED("No Cash_BondRepo_and_Bond.xml — skipping");
        return;
    }
    const auto root = stage_document(source, "portfolio_flat.xml");
    const auto sr = scan_one_portfolio(root, "portfolio_flat.xml");

    auto choices = default_choices(root);
    choices.parent_portfolio_name.clear();
    choices.create_parent_portfolio = true;

    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    CHECK_THROWS_AS(planner.plan(), std::runtime_error);

    // Naming the portfolio is what the shell's --parent-portfolio-name
    // supplies, and it is enough to make the same upload plan cleanly.
    choices.parent_portfolio_name = "Flat Upload";
    ore_import_planner named_planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = named_planner.plan();

    REQUIRE(plan.portfolios.size() == 1);
    REQUIRE(plan.books.size() == 1);
    CHECK(plan.books.front().parent_portfolio_id == plan.portfolios.front().id);

    std::error_code ec;
    std::filesystem::remove_all(root, ec);
}

// =============================================================================
// Trade tests
// =============================================================================

TEST_CASE("plan_trades_have_book_id_and_portfolio_id_stamped", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1");
    auto sr = make_scan_result(root);
    sr.root = root;

    if (sr.portfolio_files.empty()) {
        SUCCEED("No portfolio files — skipping");
        return;
    }

    auto choices = default_choices(root);
    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    if (plan.trades.empty()) {
        SUCCEED("No trades in plan — skipping");
        return;
    }

    // Every trade is booked into a book, and its booking names its anchor.
    boost::uuids::uuid nil;
    for (const auto& item : plan.trades) {
        INFO("Trade: " << item.ore_id);
        CHECK(item.booking.book_id != nil);
        CHECK(item.booking.trade_id == item.anchor.id);
    }

    ORES_LOG_SEV(lg, info) << "All " << plan.trades.size() << " trades have a book";
}

TEST_CASE("plan_instrument_trade_id_matches_minted_trade_id", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1");
    auto sr = make_scan_result(root);
    sr.root = root;

    if (sr.portfolio_files.empty()) {
        SUCCEED("No portfolio files — skipping");
        return;
    }

    auto choices = default_choices(root);
    ores::ore::planner::ore_import_planner planner(
        sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    if (plan.trades.empty()) {
        SUCCEED("No trades in plan — skipping");
        return;
    }

    // The planner mints a fresh trade UUID per item so repeated imports do not
    // collide. The instrument is keyed by that UUID, so each mapped instrument
    // must carry it or the economics cannot be reached from the trade.
    const boost::uuids::uuid nil{};
    int checked = 0;
    for (const auto& item : plan.trades) {
        INFO("Trade external_id: " << item.ore_id);
        REQUIRE(item.anchor.id != nil);

        std::visit(
            [&](const auto& r) {
                using ores::trading::domain::swap_instrument_data;
                using ores::trading::domain::fx_instrument_data;
                using ores::trading::domain::equity_instrument_data;
                using ores::trading::domain::composite_instrument_data;
                using ores::trading::domain::commodity_instrument_data;
                using ores::trading::domain::bond_instrument_data;
                using ores::trading::domain::credit_instrument_data;
                using T = std::decay_t<decltype(r)>;
                if constexpr (std::is_same_v<T, std::monostate>) {
                    // No instrument mapping for this trade type — skip.
                } else if constexpr (std::is_same_v<T, swap_instrument_data>) {
                    INFO("Instrument variant index checked");
                    CHECK(r.header.identity.trade_id == item.anchor.id);
                    ++checked;
                } else if constexpr (std::is_same_v<T, fx_instrument_data>) {
                    ores::trading::domain::visit_fx_products(
                        [&](const auto& instr) {
                            INFO("FX carrier row checked");
                            CHECK(instr.identity.trade_id == item.anchor.id);
                            ++checked;
                        },
                        r);
                } else if constexpr (std::is_same_v<T, equity_instrument_data>) {
                    std::visit(
                        [&](const auto& instr) {
                            INFO("Instrument variant index checked");
                            CHECK(instr.identity.trade_id == item.anchor.id);
                            ++checked;
                        },
                        r.instrument);
                } else if constexpr (std::is_same_v<T, composite_instrument_data>) {
                    CHECK(r.instrument.identity.trade_id == item.anchor.id);
                    ++checked;
                } else if constexpr (std::is_same_v<T, commodity_instrument_data>) {
                    CHECK(r.instrument.identity.trade_id == item.anchor.id);
                    ++checked;
                } else if constexpr (std::is_same_v<T, bond_instrument_data> ||
                                     std::is_same_v<T, credit_instrument_data>) {
                    CHECK(r.instrument.identity.trade_id == item.anchor.id);
                    ++checked;
                } else if constexpr (std::is_same_v<
                                         T,
                                         ores::trading::domain::multi_asset_instrument_data>) {
                    // Each product array holds the row of the one product the trade is.
                    std::apply(
                        [&](const auto... member) {
                            (
                                [&] {
                                    for (const auto& instr : r.*member) {
                                        CHECK(instr.identity.trade_id == item.anchor.id);
                                        ++checked;
                                    }
                                }(),
                                ...);
                        },
                        ores::trading::domain::detail::multi_asset_instrument_arrays);
                } else {
                    // scripted — the script's row carries the identity.
                    CHECK(r.instrument.identity.trade_id == item.anchor.id);
                    ++checked;
                }
            },
            item.instrument);
    }

    CHECK(checked > 0);
    ORES_LOG_SEV(lg, info) << "Verified instrument.trade_id key for " << checked << " trade(s)";
}

TEST_CASE("plan_trade_defaults_override_parsed_values", "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto root = ores::testing::ore_path("examples/Legacy/Example_1");
    auto sr = make_scan_result(root);
    sr.root = root;

    if (sr.portfolio_files.empty()) {
        SUCCEED("No portfolio files — skipping");
        return;
    }

    auto choices = default_choices(root);
    choices.defaults.trade_date = "2026-01-01";
    choices.defaults.activity_type_code = "novation";

    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    if (plan.trades.empty()) {
        SUCCEED("No trades — skipping");
        return;
    }

    for (const auto& item : plan.trades) {
        INFO("Trade: " << item.ore_id);
        CHECK(ore_iso(item.booking.trade_date) == "2026-01-01");
        CHECK(item.activity_type_code == "novation");
    }
}

// An import into a sandbox puts everything it creates in the sandbox: the
// wrapping portfolio, the portfolios of the tree and the books, which are
// virtual books that never reach the ledger.
TEST_CASE("plan_into_a_sandbox_creates_only_sandbox_portfolios_and_virtual_books",
          "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto source =
        ores::testing::ore_path("examples/Products/Example_Trades/Cash_BondRepo_and_Bond.xml");
    if (!std::filesystem::exists(source)) {
        SUCCEED("No Cash_BondRepo_and_Bond.xml — skipping");
        return;
    }
    const auto root = stage_document(source, "Books/portfolio_nested.xml");
    const auto sr = scan_one_portfolio(root, "Books/portfolio_nested.xml");

    const auto sandbox_id = boost::uuids::random_generator()();
    auto choices = default_choices(root);
    choices.sandbox_id = sandbox_id;
    ore_import_planner planner(sr, {}, choices, ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    REQUIRE(!plan.portfolios.empty());
    REQUIRE(!plan.books.empty());
    for (const auto& p : plan.portfolios) {
        CHECK(p.sandbox_id == sandbox_id);
    }
    for (const auto& b : plan.books) {
        CHECK(b.sandbox_id == sandbox_id);
        CHECK(b.book_purpose_type == "Test");
        CHECK(b.ledger_feed_type == "None");
    }

    std::error_code ec;
    std::filesystem::remove_all(root, ec);
}

TEST_CASE("plan_without_a_sandbox_creates_official_portfolios_and_books",
          "[ore][planner][import_planner]") {
    auto lg(make_logger(test_suite));

    const auto source =
        ores::testing::ore_path("examples/Products/Example_Trades/Cash_BondRepo_and_Bond.xml");
    if (!std::filesystem::exists(source)) {
        SUCCEED("No Cash_BondRepo_and_Bond.xml — skipping");
        return;
    }
    const auto root = stage_document(source, "Books/portfolio_nested.xml");
    const auto sr = scan_one_portfolio(root, "Books/portfolio_nested.xml");

    ore_import_planner planner(
        sr, {}, default_choices(root), ores::testing::seeded_calendar_names());
    const auto plan = planner.plan();

    REQUIRE(!plan.books.empty());
    for (const auto& p : plan.portfolios) {
        CHECK(!p.sandbox_id.has_value());
    }
    for (const auto& b : plan.books) {
        CHECK(!b.sandbox_id.has_value());
        CHECK(b.book_purpose_type == "Trading");
    }

    std::error_code ec;
    std::filesystem::remove_all(root, ec);
}
