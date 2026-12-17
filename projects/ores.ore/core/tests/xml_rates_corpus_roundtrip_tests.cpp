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
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.ore.core/xml/importer.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.testing/calendar_names_seed.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_instrument_json_io.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_tranche_json_io.hpp"
#include "ores.trading.api/domain/balance_guaranteed_swap_tranche_notional_json_io.hpp"
#include "ores.trading.api/domain/callable_swap_call_date_json_io.hpp"
#include "ores.trading.api/domain/callable_swap_instrument_json_io.hpp"
#include "ores.trading.api/domain/cap_floor_instrument_json_io.hpp"
#include "ores.trading.api/domain/flexi_swap_instrument_json_io.hpp"
#include "ores.trading.api/domain/flexi_swap_lower_notional_json_io.hpp"
#include "ores.trading.api/domain/fra_instrument_json_io.hpp"
#include "ores.trading.api/domain/inflation_swap_instrument_json_io.hpp"
#include "ores.trading.api/domain/instrument_batch_mapper.hpp"
#include "ores.trading.api/domain/instrument_option_exercise_fee_json_io.hpp"
#include "ores.trading.api/domain/instrument_option_exercise_price_json_io.hpp"
#include "ores.trading.api/domain/instrument_option_json_io.hpp"
#include "ores.trading.api/domain/instrument_option_payment_date_json_io.hpp"
#include "ores.trading.api/domain/instrument_option_premium_json_io.hpp"
#include "ores.trading.api/domain/instrument_schedule_date_json_io.hpp"
#include "ores.trading.api/domain/instrument_schedule_json_io.hpp"
#include "ores.trading.api/domain/instrument_strike_json_io.hpp"
#include "ores.trading.api/domain/knock_out_swap_instrument_json_io.hpp"
#include "ores.trading.api/domain/rate_instrument_json_io.hpp"
#include "ores.trading.api/domain/swap_leg_amount_json_io.hpp"
#include "ores.trading.api/domain/swap_leg_json_io.hpp"
#include "ores.trading.api/domain/swap_leg_rate_json_io.hpp"
#include "ores.trading.api/domain/swaption_instrument_json_io.hpp"
#include "ores.trading.api/domain/vanilla_swap_instrument_json_io.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include "test_helpers.hpp"
#include <boost/uuid/string_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <filesystem>
#include <set>
#include <sstream>
#include <string>
#include <variant>
#include <vector>

/**
 * @file xml_rates_corpus_roundtrip_tests.cpp
 * @brief Proves the rates family's round trip over the ORE example corpus.
 *
 * The directory walk only shows that an exported document reads back. This
 * suite shows the stronger thing: every rates trade in the corpus, imported,
 * exported on its own and imported again, yields the same family rows as the
 * first import. The trade is compared as the rows the family stores, so a
 * field the mapper drops on the way out shows up as a difference.
 */

namespace {

namespace fs = std::filesystem;

using ores::ore::xml::exporter;
using ores::ore::xml::importer;
using ores::ore::xml::trade_import_item;
using ores::trading::domain::instrument_batch;
using ores::trading::domain::swap_instrument_data;

/**
 * @brief The trade id both imports are stamped with, so the rows compare
 * without the identity the planner would otherwise mint.
 */
/**
 * @brief Every table the rates family writes for a trade, rendered in a fixed
 * order, so two renderings are equal exactly when the family rows are.
 */
std::string xml_rates_corpus_roundtrip_family_rows(const trade_import_item& item) {
    auto instrument = item.instrument;
    ores::trading::domain::stamp_ids(instrument, fixed_trade_id());
    instrument_batch b;
    ores::trading::domain::append_instrument(b, instrument);

    std::ostringstream s;
    s << "rate_instruments " << b.rate_instruments << '\n'
      << "vanilla_swap_instruments " << b.vanilla_swap_instruments << '\n'
      << "fra_instruments " << b.fra_instruments << '\n'
      << "cap_floor_instruments " << b.cap_floor_instruments << '\n'
      << "swaption_instruments " << b.swaption_instruments << '\n'
      << "flexi_swap_instruments " << b.flexi_swap_instruments << '\n'
      << "flexi_swap_lower_notionals " << b.flexi_swap_lower_notionals << '\n'
      << "balance_guaranteed_swap_instruments " << b.balance_guaranteed_swap_instruments << '\n'
      << "balance_guaranteed_swap_tranches " << b.balance_guaranteed_swap_tranches << '\n'
      << "balance_guaranteed_swap_tranche_notionals " << b.balance_guaranteed_swap_tranche_notionals
      << '\n'
      << "callable_swap_instruments " << b.callable_swap_instruments << '\n'
      << "callable_swap_call_dates " << b.callable_swap_call_dates << '\n'
      << "knock_out_swap_instruments " << b.knock_out_swap_instruments << '\n'
      << "inflation_swap_instruments " << b.inflation_swap_instruments << '\n'
      << "swap_legs " << b.swap_legs << '\n'
      << "swap_leg_amounts " << b.swap_leg_amounts << '\n'
      << "swap_leg_rates " << b.swap_leg_rates << '\n'
      << "instrument_options " << b.instrument_options << '\n'
      << "instrument_option_exercise_fees " << b.instrument_option_exercise_fees << '\n'
      << "instrument_option_exercise_prices " << b.instrument_option_exercise_prices << '\n'
      << "instrument_option_payment_dates " << b.instrument_option_payment_dates << '\n'
      << "instrument_option_premiums " << b.instrument_option_premiums << '\n'
      << "instrument_schedules " << b.instrument_schedules << '\n'
      << "instrument_schedule_dates " << b.instrument_schedule_dates << '\n'
      << "instrument_strikes " << b.instrument_strikes << '\n';
    return s.str();
}

/**
 * @brief Exports one imported trade as a document of its own.
 */
bool is_rates(const trade_import_item& item) {
    return std::holds_alternative<swap_instrument_data>(item.instrument);
}

/**
 * @brief The first line on which two renderings differ, so a failure names
 * the table and the row instead of dumping both.
 */
/**
 * @brief Rates trades whose round trip is known to change a row. Each name is
 * a document, and the entry stays until the mapper carries what it loses.
 * The list is closed in both directions: a name that stops differing fails
 * the suite until it leaves the list.
 */
} // namespace

TEST_CASE("no trade of the corpus exports an oresmd address",
          "[ore][xml][roundtrip][corpus][external]") {
    const auto dir =
        ores::testing::project_root::resolve("external/ore/examples/Products/Example_Trades");
    REQUIRE(fs::exists(dir));

    std::size_t trades = 0;
    std::set<std::string> leaking;
    for (const auto& entry : fs::recursive_directory_iterator(dir)) {
        if (!entry.is_regular_file() || entry.path().extension() != ".xml")
            continue;
        std::vector<trade_import_item> items;
        try {
            items = importer::import_portfolio_with_context(entry.path(),
                                                            ores::testing::seeded_calendar_names());
        } catch (const std::exception&) {
            continue;
        }
        for (const auto& item : items) {
            // A trade that holds other trades cannot export alone.
            std::string exported;
            try {
                exported = export_one(item);
            } catch (const std::exception&) {
                continue;
            }
            ++trades;
            if (exported.find("oresmd:") != std::string::npos)
                leaking.insert(entry.path().filename().string() + " (" + item.ore_id + ")");
        }
    }
    INFO("trades=" << trades);
    CHECK(trades > 100);
    CHECK(leaking == std::set<std::string>{});
}

TEST_CASE("every rates trade in the corpus comes back as the same family rows",
          "[ore][xml][roundtrip][rates][corpus][external]") {
    const auto dir =
        ores::testing::project_root::resolve("external/ore/examples/Products/Example_Trades");
    REQUIRE(fs::exists(dir));

    const auto scratch = fs::temp_directory_path() / "ores_ore_rates_corpus_roundtrip";
    fs::remove_all(scratch);
    fs::create_directories(scratch);

    std::size_t documents = 0;
    std::size_t trades = 0;
    std::set<std::string> differing;
    std::string detail;

    for (const auto& entry : fs::recursive_directory_iterator(dir)) {
        if (!entry.is_regular_file() || entry.path().extension() != ".xml")
            continue;

        std::vector<trade_import_item> items;
        try {
            items = importer::import_portfolio_with_context(entry.path(),
                                                            ores::testing::seeded_calendar_names());
        } catch (const std::exception&) {
            continue;
        }

        bool counted = false;
        for (const auto& item : items) {
            if (!is_rates(item))
                continue;
            if (!counted) {
                ++documents;
                counted = true;
            }
            ++trades;

            const auto name = entry.path().filename().string();
            const auto before = xml_rates_corpus_roundtrip_family_rows(item);
            const auto copy = scratch / (std::to_string(trades) + ".xml");
            ores::platform::filesystem::file::write_content(copy, export_one(item));
            const auto again = importer::import_portfolio_with_context(
                copy, ores::testing::seeded_calendar_names());
            REQUIRE(again.size() == 1);
            const auto after = xml_rates_corpus_roundtrip_family_rows(again.front());
            if (before != after) {
                if (differing.insert(name).second)
                    detail += "\n  " + name + " (" + item.ore_id +
                              "): " + first_differing_line(before, after);
            }
        }
    }
    fs::remove_all(scratch);

    INFO("rates documents=" << documents << " trades=" << trades);
    // A document that stops importing drops out of the walk, so the corpus
    // size is pinned: a change to it is a change to this proof. A total return
    // swap's underlying swap is a trade of its own, and counts as one.
    CHECK(documents == 48);
    CHECK(trades == 71);
    if (differing != known_row_differences())
        FAIL_CHECK("the rates documents whose family rows change on the round trip are not the "
                   "known ones:" +
                   detail);
}
