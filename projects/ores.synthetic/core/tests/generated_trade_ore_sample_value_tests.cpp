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
#include "ore_example_conventions.hpp"
#include "ores.marketdata.api/conventions/convention_lookup.hpp"
#include "ores.marketdata.api/datum/market_reference.hpp"
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.platform/process/pid.hpp"
#include "ores.testing/calendar_names_seed.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.trading.api/builders/fx_builders.hpp"
#include "ores.trading.api/builders/rate_builders.hpp"
#include "ores.trading.api/builders/vanilla_swap_builder.hpp"
#include "ores.trading.api/domain/instrument_batch_mapper.hpp"
#include "ores.trading.api/domain/trade_instrument.hpp"
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <expected>
#include <filesystem>
#include <format>
#include <functional>
#include <map>
#include <regex>
#include <set>
#include <sstream>
#include <string>
#include <vector>

/**
 * @file generated_trade_ore_sample_value_tests.cpp
 * @brief Prices each generated type's builder on the terms of ORE's own sample.
 *
 * Each case names a trade of ORE's Products example and builds the same trade
 * through the builder the generator uses, from the sample's terms. One ORE run
 * on the example's market values every sample beside its built twin, and each
 * pair must agree within the tolerance below, or be named in the known list
 * with the reason. A generated type with no case is named in the unsampled
 * list with the reason, so the lists can only shrink.
 *
 * ORES_ORE_EXECUTABLE names the engine, as for the recorded trades' run; the
 * test skips without it, and runs only on Linux. ORES_KEEP_ORE_RUN=1 keeps
 * the run directory, with the merged portfolio and ORE's output.
 */

#if defined(__linux__)

namespace ore_sample_values {

namespace fs = std::filesystem;
namespace conv = ores::marketdata::conventions;
using namespace std::chrono_literals;
using namespace ores::trading::builders;
using ores::synthetic::tests::valuation;
using ores::utility::decimal::decimal;

const std::string samples_dir = "external/ore/examples/Products/Example_Trades";
const std::string recorded_dir = "projects/ores.synthetic/core/tests/data/generated_trades";
const std::string differences_file =
    "projects/ores.synthetic/core/tests/data/ore_sample_value_differences.txt";
const std::string unsampled_file =
    "projects/ores.synthetic/core/tests/data/ore_sample_value_unsampled.txt";

constexpr auto euribor_6m = "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=6M";
constexpr auto euribor_3m = "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=3M";
constexpr auto eur_usd_tr20h = "oresmd://fx/EUR?type=fixing&index=fx&source=TR20H&ccy=USD";
constexpr auto jpy_usd_tr20h = "oresmd://fx/JPY?type=fixing&index=fx&source=TR20H&ccy=USD";
constexpr auto eur_jpy_tr20h = "oresmd://fx/EUR?type=fixing&index=fx&source=TR20H&ccy=JPY";

using built_trade = std::expected<ores::trading::domain::trade_instrument, std::string>;

/// One ORE sample and the builder that makes the same trade from its terms.
struct sample_case {
    std::string trade_type;
    std::string sample_file;
    std::string trade_id;
    double notional;
    std::function<built_trade(const conv::convention_lookup&)> build;
    /// The edit the case makes to the sample, for a term the generator never books.
    std::function<std::string(std::string)> edit_sample = nullptr;

    [[nodiscard]] std::string name() const {
        return sample_file + "/" + trade_id;
    }
};

template <typename Result>
built_trade built(Result result) {
    if (!result)
        return std::unexpected(result.error().term + ": " + result.error().message);
    return ores::trading::domain::trade_instrument{*std::move(result)};
}

decimal number(const char* text) {
    return *decimal::from_string(text);
}

ores::marketdata::datum::market_reference reference(const char* uri) {
    return *ores::marketdata::datum::market_reference::parse(uri);
}

/**
 * @brief The example's conventions and one more swap convention, which a case
 * states so the builder follows the sample's fixed leg.
 */
conv::convention_set with_swap(std::string id,
                               std::string index,
                               std::string uri,
                               std::string fixed_frequency,
                               std::string fixed_convention,
                               std::string fixed_day_count) {
    auto out = ores::synthetic::tests::ore_example_conventions();
    ores::refdata::domain::swap_convention swap;
    swap.id = std::move(id);
    swap.fixed_frequency = std::move(fixed_frequency);
    swap.fixed_convention = std::move(fixed_convention);
    swap.fixed_day_count_fraction = std::move(fixed_day_count);
    swap.index = std::move(index);
    swap.oresmd_uri = std::move(uri);
    ores::refdata::domain::swap_convention_fixed_calendar calendar;
    calendar.id = swap.id + "|TARGET";
    calendar.convention_id = swap.id;
    calendar.calendar_code = "TARGET";
    out.swaps.push_back(std::move(swap));
    out.swap_fixed_calendars.push_back(std::move(calendar));
    return out;
}

/// The exchange of the FX samples: a million euros against 1.1 million dollars.
fx_exchange eur_usd_exchange() {
    return {.bought_currency = std::string("EUR"),
            .bought_amount = number("1000000"),
            .sold_currency = std::string("USD"),
            .sold_amount = number("1100000")};
}

/// An FX option on the samples' exchange, bought, with the given kind and expiry.
fx_option_terms
fx_long(fx_exchange exchange, option_kind kind, std::chrono::year_month_day expiry) {
    return {.exchange = std::move(exchange),
            .kind = kind,
            .expiry = expiry,
            .position = option_position::long_option};
}

/// The text with every element of the name removed.
std::string without_element(const std::string& text, const std::string& name) {
    return std::regex_replace(text, std::regex("<" + name + R"(>[\s\S]*?</)" + name + ">"), "");
}

const std::vector<sample_case>& sample_cases() {
    static const std::vector<sample_case> cases = {
        {.trade_type = "Swap",
         .sample_file = "IR_Swap_Vanilla",
         .trade_id = "Swap_20y",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 const vanilla_swap_terms terms{.notional = number("10000000"),
                                                .currency = std::string("EUR"),
                                                .start = 2023y / 2 / 21,
                                                .maturity = 2043y / 2 / 21,
                                                .fixed_rate = number("0.021"),
                                                .index = reference(euribor_6m),
                                                .fixed_side = side::receive};
                 // The sample's fixed leg counts A360 where the convention counts 30/360.
                 return built(vanilla_swap_builder(lookup, terms).fixed_day_count("A360").build());
             }},
        {.trade_type = "ForwardRateAgreement",
         .sample_file = "IR_FRA",
         .trade_id = "FRA",
         .notional = 100'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 const forward_rate_agreement_terms terms{
                     .period = {.notional = number("100000000"),
                                .currency = std::string("EUR"),
                                .start = 2026y / 10 / 19,
                                .maturity = 2027y / 4 / 20,
                                .fixed_rate = number("0.005"),
                                .index = reference(euribor_6m),
                                .fixed_side = side::receive},
                     .position = option_position::long_option};
                 return built(forward_rate_agreement_builder(lookup, terms).build());
             }},
        {.trade_type = "CapFloor",
         .sample_file = "IR_Cap_on_IBOR",
         .trade_id = "Cap_Euribor",
         .notional = 3'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 const cap_floor_terms terms{.swap = {.notional = number("3000000"),
                                                      .currency = std::string("EUR"),
                                                      .start = 2023y / 10 / 11,
                                                      .maturity = 2038y / 10 / 10,
                                                      .fixed_rate = number("0.025"),
                                                      .index = reference(euribor_6m),
                                                      .fixed_side = side::receive},
                                             .kind = cap_floor_kind::cap,
                                             .position = option_position::short_option};
                 // The sample's leg counts ACT/365 where the Euribor convention counts A360.
                 return built(cap_floor_builder(lookup, terms).day_count("A365").build());
             }},
        {.trade_type = "Swaption",
         .sample_file = "IR_Swaption_European",
         .trade_id = "SwaptionCashPremium",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 // The sample's fixed leg counts ACT/ACT and rolls Following.
                 const conv::convention_lookup lookup(with_swap("EUR-EURIBOR-3M-SAMPLE",
                                                                "EUR-EURIBOR-3M",
                                                                euribor_3m,
                                                                "Annual",
                                                                "F",
                                                                "ACT/ACT.ISDA"));
                 const swaption_terms terms{.swap = {.notional = number("10000000"),
                                                     .currency = std::string("EUR"),
                                                     .start = 2033y / 2 / 20,
                                                     .maturity = 2043y / 2 / 21,
                                                     .fixed_rate = number("0.02"),
                                                     .index = reference(euribor_3m),
                                                     .fixed_side = side::receive,
                                                     .convention = "EUR-EURIBOR-3M-SAMPLE"},
                                            .expiry = 2033y / 2 / 20,
                                            .position = option_position::long_option,
                                            .settles = settlement::cash};
                 return built(swaption_builder(lookup, terms).build());
             },
         // The generator books no premium, so the sample is valued without its own.
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "BalanceGuaranteedSwap",
         .sample_file = "IR_BalanceGuaranteedSwap",
         .trade_id = "BGS1",
         .notional = 1'500'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 const balance_guaranteed_swap_terms terms{.swap = {.notional = number("1500000"),
                                                                    .currency = std::string("EUR"),
                                                                    .start = 2021y / 12 / 27,
                                                                    .maturity = 2035y / 12 / 28,
                                                                    .fixed_rate = number("0.004"),
                                                                    .index = reference(euribor_6m),
                                                                    .fixed_side = side::receive},
                                                           .reference_security =
                                                               std::string("ISIN:XS0983610930")};
                 return built(balance_guaranteed_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "FxForward",
         .sample_file = "FX_Forward",
         .trade_id = "FXFWD_EURUSD_10Y",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_forward_builder({.exchange = eur_usd_exchange(),
                                                  .value_date = 2033y / 2 / 20,
                                                  .settles = settlement::cash})
                                  .build());
             }},
        {.trade_type = "FxSwap",
         .sample_file = "FX_Swap",
         .trade_id = "FXSWP_EURUSD_10Y",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_swap_builder({.near_leg = eur_usd_exchange(),
                                               .near_date = 2025y / 8 / 23,
                                               .far_date = 2035y / 8 / 24,
                                               .far_bought_amount = number("1300000"),
                                               .far_sold_amount = number("1000000")})
                                  .build());
             }},
        {.trade_type = "FxDigitalOption",
         .sample_file = "FX_Digital_Option",
         .trade_id = "FX_DIGITAL_CALL_OPTION_EURUSD_10Y",
         .notional = 100,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_digital_option_builder<fx_digital_product::digital>(
                                  {.foreign_currency = std::string("EUR"),
                                   .domestic_currency = std::string("USD"),
                                   .payoff_amount = number("100"),
                                   .kind = option_kind::call,
                                   .expiry = 2033y / 2 / 20,
                                   .position = option_position::long_option,
                                   .strike = number("1.1"),
                                   .barriers = {},
                                   .fx_index = reference(eur_usd_tr20h)})
                                  .build());
             }},
        {.trade_type = "FxBarrierOption",
         .sample_file = "FX_Barrier_Option",
         .trade_id = "FX_UPIN_BARRIER_CALL_OPTION_EURUSD_10Y",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     fx_barrier_option_builder<fx_barrier_product::barrier>(
                         {.option = {.exchange = eur_usd_exchange(),
                                     .kind = option_kind::call,
                                     .expiry = 2033y / 2 / 20,
                                     .position = option_position::long_option},
                          .barriers = std::vector<fx_barrier>{{"UpAndIn", {number("1.2")}}},
                          .fx_index = reference(eur_usd_tr20h)})
                         .build());
             }},
        {.trade_type = "FxTouchOption",
         .sample_file = "FX_NoTouch_option",
         .trade_id = "FX_NO-TOUCH_OPTION",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_digital_option_builder<fx_digital_product::touch>(
                                  {.foreign_currency = std::string("JPY"),
                                   .domestic_currency = std::string("USD"),
                                   .payoff_amount = number("10000000"),
                                   .kind = option_kind::put,
                                   .expiry = 2027y / 7 / 24,
                                   .position = option_position::long_option,
                                   .strike = std::nullopt,
                                   .barriers = {{"DownAndOut", {number("0.009")}}},
                                   .fx_index = reference(jpy_usd_tr20h)})
                                  .build());
             }},
        {.trade_type = "FxDoubleTouchOption",
         .sample_file = "FX_DoubleTouch_Option",
         .trade_id = "FX_DOUBLE_ONE-TOUCH_OPTION",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_digital_option_builder<fx_digital_product::double_touch>(
                                  {.foreign_currency = std::string("JPY"),
                                   .domestic_currency = std::string("USD"),
                                   .payoff_amount = number("10000000"),
                                   .kind = option_kind::call,
                                   .expiry = 2026y / 2 / 12,
                                   .position = option_position::long_option,
                                   .strike = std::nullopt,
                                   .barriers = {{"KnockIn", {number("0.008"), number("0.01025")}}},
                                   .fx_index = reference(jpy_usd_tr20h)})
                                  .build());
             }},
        {.trade_type = "FxDoubleBarrierOption",
         .sample_file = "FX_DoubleBarrierOption",
         .trade_id = "FX_DOUBLE_BARRIER_OPTION",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     fx_barrier_option_builder<fx_barrier_product::double_barrier>(
                         {.option = fx_long(eur_usd_exchange(), option_kind::call, 2031y / 9 / 15),
                          .barriers =
                              std::vector<fx_barrier>{{"KnockOut", {number("1.0"), number("1.3")}}},
                          .fx_index = reference(eur_usd_tr20h)})
                         .build());
             },
         // The generator books no premium, so the sample is valued without its own.
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "FxDigitalBarrierOption",
         .sample_file = "FX_Digital_Barrier_Option",
         .trade_id = "FX_UPIN_DIGITAL_BARRIER_CALL_OPTION_EURUSD_10Y",
         .notional = 100,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_digital_option_builder<fx_digital_product::digital_barrier>(
                                  {.foreign_currency = std::string("EUR"),
                                   .domestic_currency = std::string("USD"),
                                   .payoff_amount = number("100"),
                                   .kind = option_kind::call,
                                   .expiry = 2033y / 2 / 20,
                                   .position = option_position::long_option,
                                   .strike = number("1.1"),
                                   .barriers = {{"UpAndIn", {number("1.2")}}},
                                   .fx_index = reference(eur_usd_tr20h)})
                                  .build());
             }},
        {.trade_type = "FxEuropeanBarrierOption",
         .sample_file = "FX_FxEuropeanBarrierOption",
         .trade_id = "FX_EUROPEAN_BARRIER_OPTION",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const fx_exchange exchange{.bought_currency = std::string("EUR"),
                                            .bought_amount = number("1000000"),
                                            .sold_currency = std::string("JPY"),
                                            .sold_amount = number("125000000")};
                 return built(
                     fx_barrier_option_builder<fx_barrier_product::european_barrier>(
                         {.option = fx_long(exchange, option_kind::call, 2027y / 12 / 24),
                          .barriers = std::vector<fx_barrier>{{"UpAndIn", {number("130")}}},
                          .fx_index = reference(eur_jpy_tr20h)})
                         .build());
             },
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "FxKIKOBarrierOption",
         .sample_file = "FX_KIKO_Barrier_Option",
         .trade_id = "FX_BARRIER_OPTION",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     fx_barrier_option_builder<fx_barrier_product::kiko>(
                         {.option = fx_long(eur_usd_exchange(), option_kind::call, 2031y / 2 / 21),
                          .barriers = std::vector<fx_barrier>{{"UpAndIn", {number("1.3")}},
                                                              {"DownAndOut", {number("1.1")}}},
                          .fx_index = reference(eur_usd_tr20h)})
                         .build());
             },
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "FxAverageForward",
         .sample_file = "FX_Average_Forward",
         .trade_id = "FX_AVG_FWD",
         .notional = 10'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_average_forward_builder({.fx_index = reference(eur_usd_tr20h),
                                                          .reference_currency = std::string("EUR"),
                                                          .reference_notional = number("8614"),
                                                          .settlement_currency = std::string("USD"),
                                                          .settlement_notional = number("10000"),
                                                          .start = 2025y / 9 / 2,
                                                          .payment_date = 2025y / 9 / 30,
                                                          .fixed_payer = true})
                                  .build());
             }},
        {.trade_type = "FxVarianceSwap",
         .sample_file = "FX_Variance_Swap",
         .trade_id = "Fx_Vol_Swap",
         .notional = 50'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_variance_swap_builder({.fx_index = reference(eur_usd_tr20h),
                                                        .currency = std::string("USD"),
                                                        .start = 2025y / 10 / 22,
                                                        .end = 2026y / 4 / 26,
                                                        .strike = 0.02,
                                                        .notional = number("50000"),
                                                        .position = option_position::long_option})
                                  .build());
             }},
        {.trade_type = "FxOption",
         .sample_file = "FX_Option_American",
         .trade_id = "AMERICAN_FX_CALL_OPTION",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_option_builder(
                                  fx_long(eur_usd_exchange(), option_kind::put, 2033y / 2 / 20))
                                  .build());
             },
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "FxGenericBarrierOption",
         .sample_file = "Exotic_FxGenericBarrierOption",
         .trade_id = "generic_fx_barrier_option",
         .notional = 100'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const fx_exchange exchange{.bought_currency = std::string("EUR"),
                                            .bought_amount = number("100000000"),
                                            .sold_currency = std::string("USD"),
                                            .sold_amount = number("120000000")};
                 return built(fx_generic_barrier_option_builder(
                                  {.option = fx_long(exchange, option_kind::call, 2028y / 12 / 20),
                                   .barrier = fx_barrier{"DownAndOut", {number("1.1")}},
                                   .fx_index = reference(eur_usd_tr20h),
                                   .monitoring_start = 2027y / 1 / 24})
                                  .build());
             },
         .edit_sample = [](std::string text) { return without_element(text, "Premiums"); }},
        {.trade_type = "FxTaRF",
         .sample_file = "Exotic_FxTaRF",
         .trade_id = "FX_TARF",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_tarf_builder({.fx_index = reference(eur_usd_tr20h),
                                               .currency = std::string("USD"),
                                               .fixing_amount = number("1000000"),
                                               .strike = number("1.1"),
                                               .target_amount = number("100000"),
                                               .start = 2024y / 8 / 12,
                                               .end = 2033y / 8 / 11,
                                               .position = option_position::long_option})
                                  .build());
             }},
        {.trade_type = "FxAccumulator",
         .sample_file = "Exotic_FxAccumulator",
         .trade_id = "FX_Accumulator-AKO",
         .notional = 350'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(fx_accumulator_builder({.fx_index = reference(eur_jpy_tr20h),
                                                      .currency = std::string("JPY"),
                                                      .fixing_amount = number("350000"),
                                                      .strike = number("122"),
                                                      .knock_out = number("126"),
                                                      .start = 2026y / 1 / 12,
                                                      .end = 2026y / 3 / 3,
                                                      .position = option_position::long_option})
                                  .build());
             }},
    };
    return cases;
}

std::string text_of(const fs::path& path) {
    return ores::platform::filesystem::file::read_content(path);
}

/// The one Trade element of the text whose id is given, renamed.
std::string
trade_renamed(const std::string& text, const std::string& id, const std::string& renamed) {
    const std::regex trade_pattern(R"(<Trade\b[\s\S]*?</Trade>)");
    const std::regex id_pattern(R"re(^<Trade\b[^>]*?\bid="([^"]*)")re");
    for (auto it = std::sregex_iterator(text.begin(), text.end(), trade_pattern);
         it != std::sregex_iterator();
         ++it) {
        const auto trade = it->str();
        std::smatch opening;
        if (!std::regex_search(trade, opening, id_pattern) || (!id.empty() && opening.str(1) != id))
            continue;
        const auto tag = opening.str();
        return tag.substr(0, tag.rfind("id=\"")) + "id=\"" + renamed + "\"" +
               trade.substr(tag.size());
    }
    return {};
}

std::string exported(const sample_case& c, ores::trading::domain::trade_instrument instrument) {
    static boost::uuids::random_generator ids;
    const auto id = ids();
    ores::trading::domain::stamp_ids(instrument, id);
    ores::trading::domain::instrument_batch batch;
    ores::trading::domain::append_instrument(batch, instrument);
    ores::trading::messaging::trade_export_item item;
    item.anchor.id = id;
    item.anchor.trade_type = c.trade_type;
    item.ore_id = "built";
    return ores::ore::xml::exporter::export_portfolio(
        {item}, batch, ores::testing::seeded_calendar_names());
}

/// What one case came to: both values, or why the built trade has none.
struct case_outcome {
    valuation sample;
    valuation built;
    std::string refusal;
};

/// The ORE run over every sample and its twin, made on first use.
struct value_run {
    fs::path dir;
    int exit_code = -1;
    std::map<std::string, case_outcome> outcomes;
};

const value_run& the_value_run(const std::string& executable) {
    static const value_run run = [&] {
        value_run out;
        out.dir =
            fs::temp_directory_path() /
            ("ores_ore_sample_values_" + std::to_string(ores::platform::process::current_pid()));
        fs::remove_all(out.dir);

        conv::convention_lookup lookup(ores::synthetic::tests::ore_example_conventions());
        std::string portfolio = "<?xml version=\"1.0\"?>\n<Portfolio>\n";
        for (const auto& c : sample_cases()) {
            auto sample = trade_renamed(text_of(ores::testing::project_root::resolve(
                                            samples_dir + "/" + c.sample_file + ".xml")),
                                        c.trade_id,
                                        c.name() + "-sample");
            if (c.edit_sample)
                sample = c.edit_sample(std::move(sample));
            INFO("sample " << c.name());
            REQUIRE(!sample.empty());
            portfolio += sample + "\n";
            auto instrument = c.build(lookup);
            if (!instrument) {
                out.outcomes[c.name()].refusal = "the builder refuses: " + instrument.error();
                continue;
            }
            const auto twin = trade_renamed(exported(c, *instrument), "", c.name() + "-built");
            REQUIRE(!twin.empty());
            portfolio += twin + "\n";
        }
        portfolio += "</Portfolio>\n";

        ores::synthetic::tests::stage_products_input(out.dir / "Input", portfolio);
        out.exit_code = ores::synthetic::tests::run_engine(executable, out.dir);
        const auto npv = out.dir / "Output" / "npv.csv";
        if (fs::exists(npv)) {
            const auto values = ores::synthetic::tests::valuations_of(text_of(npv));
            for (const auto& c : sample_cases()) {
                auto& outcome = out.outcomes[c.name()];
                if (const auto it = values.find(c.name() + "-sample"); it != values.end())
                    outcome.sample = it->second;
                if (const auto it = values.find(c.name() + "-built"); it != values.end())
                    outcome.built = it->second;
            }
            if (out.exit_code == 0 &&
                ores::platform::environment::environment::get_value("ORES_KEEP_ORE_RUN") != "1")
                fs::remove_all(out.dir);
        }
        return out;
    }();
    return run;
}

/*
 * A built trade agrees with its sample when the two values, in the same
 * currency, differ by no more than a ten-thousandth of the sample's value, or a
 * millionth of the notional when that is larger, so a value near zero is not
 * judged on noise.
 */
constexpr double relative_tolerance = 1e-4;
constexpr double notional_tolerance = 1e-6;

std::string disagreement(const sample_case& c, const case_outcome& o) {
    if (!o.refusal.empty())
        return o.refusal;
    if (!o.sample.npv)
        return "ORE cannot value the sample";
    if (!o.built.npv)
        return "ORE cannot value the built trade";
    if (o.sample.currency != o.built.currency)
        return "the built trade values in " + o.built.currency + ", the sample in " +
               o.sample.currency;
    const auto bound =
        std::max(relative_tolerance * std::abs(*o.sample.npv), notional_tolerance * c.notional);
    if (std::abs(*o.sample.npv - *o.built.npv) <= bound)
        return {};
    return std::format(
        "sample {:.2f}, built {:.2f}, bound {:.2f}", *o.sample.npv, *o.built.npv, bound);
}

/// A tab separated file of keys and reasons, less its comment lines.
std::map<std::string, std::string> keyed_lines(const std::string& file) {
    std::map<std::string, std::string> out;
    std::istringstream text(text_of(ores::testing::project_root::resolve(file)));
    for (std::string line; std::getline(text, line);) {
        if (line.ends_with('\r'))
            line.pop_back();
        if (line.empty() || line.starts_with("#"))
            continue;
        const auto tab = line.find('\t');
        INFO("line: " << line);
        REQUIRE(tab != std::string::npos);
        out[line.substr(0, tab)] = line.substr(tab + 1);
    }
    return out;
}

std::set<std::string> keys_of(const std::map<std::string, std::string>& lines) {
    std::set<std::string> out;
    for (const auto& [key, reason] : lines)
        out.insert(key);
    return out;
}

/// The trade types of the recorded generated trades, which are the types the generator books.
std::set<std::string> generated_types() {
    const std::regex type_pattern(R"(<TradeType>(\w+)</TradeType>)");
    std::set<std::string> out;
    for (const auto& entry :
         fs::directory_iterator(ores::testing::project_root::resolve(recorded_dir))) {
        if (entry.path().extension() != ".xml")
            continue;
        const auto text = text_of(entry.path());
        std::smatch type;
        if (std::regex_search(text, type, type_pattern))
            out.insert(type.str(1));
    }
    return out;
}

std::string listed(const std::set<std::string>& keys) {
    std::string out;
    for (const auto& key : keys)
        out += "\n  " + key;
    return out;
}

}

namespace osv = ore_sample_values;

#endif

TEST_CASE("each built trade values as ORE values its own sample",
          "[synthetic][ore_engine][ore_sample]") {
#if !defined(__linux__)
    SKIP("The ORE engine is built only for Linux.");
#else
    const auto executable =
        ores::platform::environment::environment::get_value("ORES_ORE_EXECUTABLE");
    if (!executable || executable->empty())
        SKIP("ORES_ORE_EXECUTABLE names no ORE engine.");

    const auto& run = osv::the_value_run(*executable);
    INFO("run directory, kept when the run fails: " << run.dir.string());
    REQUIRE(run.exit_code == 0);

    std::set<std::string> differing;
    std::string detail;
    for (const auto& c : osv::sample_cases()) {
        const auto& outcome = run.outcomes.at(c.name());
        const auto why = osv::disagreement(c, outcome);
        detail += "\n  " + c.name() + ": " + (why.empty() ? std::string("agrees") : why);
        if (!why.empty())
            differing.insert(c.name());
    }
    INFO("outcomes:" << detail);
    const auto known = osv::keys_of(osv::keyed_lines(osv::differences_file));
    std::set<std::string> fresh;
    std::ranges::set_difference(differing, known, std::inserter(fresh, fresh.end()));
    std::set<std::string> fixed;
    std::ranges::set_difference(known, differing, std::inserter(fixed, fixed.end()));
    INFO("differ and are not known:" << osv::listed(fresh));
    INFO("known and now agree, so remove them:" << osv::listed(fixed));
    CHECK(differing == known);
#endif
}

TEST_CASE("each generated type has a sample case or a stated reason", "[synthetic][ore_sample]") {
#if !defined(__linux__)
    SKIP("The sample cases are built only for Linux.");
#else
    std::set<std::string> sampled;
    for (const auto& c : osv::sample_cases())
        sampled.insert(c.trade_type);
    std::set<std::string> unsampled;
    std::ranges::set_difference(
        osv::generated_types(), sampled, std::inserter(unsampled, unsampled.end()));
    const auto listed_types = osv::keys_of(osv::keyed_lines(osv::unsampled_file));
    std::set<std::string> fresh;
    std::ranges::set_difference(unsampled, listed_types, std::inserter(fresh, fresh.end()));
    std::set<std::string> stale;
    std::ranges::set_difference(listed_types, unsampled, std::inserter(stale, stale.end()));
    INFO("have no case and no reason:" << osv::listed(fresh));
    INFO("have a case now, so remove them:" << osv::listed(stale));
    CHECK(unsampled == listed_types);
#endif
}
