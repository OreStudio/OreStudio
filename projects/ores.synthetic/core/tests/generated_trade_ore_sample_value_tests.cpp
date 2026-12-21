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
#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/datum/market_reference.hpp"
#include "ores.marketdata.api/datum/ore_key_codec.hpp"
#include "ores.marketdata.api/projection/ore_projection.hpp"
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.platform/process/pid.hpp"
#include "ores.testing/calendar_names_seed.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.trading.api/builders/bond_builders.hpp"
#include "ores.trading.api/builders/commodity_builders.hpp"
#include "ores.trading.api/builders/composite_builders.hpp"
#include "ores.trading.api/builders/credit_builders.hpp"
#include "ores.trading.api/builders/equity_builders.hpp"
#include "ores.trading.api/builders/fx_builders.hpp"
#include "ores.trading.api/builders/multi_asset_builders.hpp"
#include "ores.trading.api/builders/rate_builders.hpp"
#include "ores.trading.api/builders/scripted_builders.hpp"
#include "ores.trading.api/builders/vanilla_swap_builder.hpp"
#include "ores.trading.api/domain/bond_instrument_rows.hpp"
#include "ores.trading.api/domain/bond_product_batch.hpp"
#include "ores.trading.api/domain/instrument_batch_mapper.hpp"
#include "ores.trading.api/domain/trade_instrument.hpp"
#include "ores.trading.core/service/instrument_batch_writer.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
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
#include <tuple>
#include <unordered_map>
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
constexpr auto euribor_1m = "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=1M";
constexpr auto usd_sofr = "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR";
constexpr auto usd_libor_3m = "oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR&tenor=3M";
constexpr auto clp_camara = "oresmd://ir/CLP?type=fixing&index=ibor&name=CAMARA";
constexpr auto uk_rpi = "oresmd://inflation/UKRPI?type=fixing&index=inflation";
constexpr auto gold = "oresmd://commodity/PM:XAUUSD?type=fixing&index=commodity";
constexpr auto wti = "oresmd://commodity/NYMEX:CL?type=fixing&index=commodity";
constexpr auto henry_hub = "oresmd://commodity/NYMEX:NG?type=fixing&index=commodity";
constexpr auto brent = "oresmd://commodity/ICE:B?type=fixing&index=commodity";
constexpr auto ndx = "oresmd://equity/RIC:.NDX?type=fixing&index=equity";
constexpr auto stoxx50 = "oresmd://equity/RIC:.STOXX50?type=fixing&index=equity";
constexpr auto stoxx50e = "oresmd://equity/RIC:.STOXX50E?type=fixing&index=equity";
constexpr auto usd_libor_1m = "oresmd://ir/USD?type=fixing&index=ibor&name=LIBOR&tenor=1M";
constexpr auto credit_lei = "529900T8BM49AURSDO55";
constexpr auto spx = "oresmd://equity/RIC:.SPX?type=fixing&index=equity";
constexpr auto eur_usd_tr20h = "oresmd://fx/EUR?type=fixing&index=fx&source=TR20H&ccy=USD";
constexpr auto jpy_usd_tr20h = "oresmd://fx/JPY?type=fixing&index=fx&source=TR20H&ccy=USD";
constexpr auto eur_jpy_tr20h = "oresmd://fx/EUR?type=fixing&index=fx&source=TR20H&ccy=JPY";

/// The rows of a built trade, keyed when the case exports them.
using built_trade = std::expected<ores::trading::domain::instrument_batch, std::string>;

using security_source =
    std::function<std::expected<ores::trading::domain::bond_security, std::string>()>;

/// A trade a container holds, built by its own builder.
struct sample_member {
    std::string trade_type;
    std::function<built_trade(const conv::convention_lookup&)> build;
    security_source security = nullptr;
};

/// One ORE sample and the builder that makes the same trade from its terms.
struct sample_case {
    std::string trade_type;
    std::string sample_file;
    std::string trade_id;
    double notional;
    std::function<built_trade(const conv::convention_lookup&)> build;
    /// The edit the case makes to the sample, for a term the generator never books.
    std::function<std::string(std::string)> edit_sample = nullptr;
    /// The security a bond trade holds, which the export joins to the trade's rows.
    security_source security = nullptr;
    /// The role a container takes in its structure, and the trades it holds.
    std::string structure_role = {};
    std::vector<sample_member> members = {};

    [[nodiscard]] std::string name() const {
        return sample_file + "/" + trade_id;
    }
};

template <typename Result>
built_trade built(Result result) {
    if (!result)
        return std::unexpected(result.error().term + ": " + result.error().message);
    ores::trading::domain::instrument_batch batch;
    if constexpr (std::is_same_v<typename Result::value_type, ores::trading::domain::bond_product>)
        ores::trading::domain::append(batch, *std::move(result));
    else
        ores::trading::domain::append_instrument(
            batch, ores::trading::domain::trade_instrument{*std::move(result)});
    return batch;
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

/**
 * @brief The example's conventions with the USD SOFR overnight index, and an
 * overnight swap on it that pays its fixed leg quarterly, as the knock out swap
 * sample does.
 */
conv::convention_set with_sofr_swap() {
    auto out = ores::synthetic::tests::ore_example_conventions();
    ores::refdata::domain::overnight_index_convention sofr;
    sofr.id = "USD-SOFR";
    sofr.fixing_calendar = "UnitedStates.Settlement";
    sofr.day_count_fraction = "A360";
    sofr.oresmd_uri = usd_sofr;
    out.overnight_indices.push_back(std::move(sofr));
    ores::refdata::domain::ois_convention ois;
    ois.id = "USD-SOFR-OIS-SAMPLE";
    ois.index = "USD-SOFR";
    ois.spot_lag = 2;
    ois.fixed_day_count_fraction = "ACT/ACT.ISDA";
    ois.fixed_frequency = "Quarterly";
    ois.payment_lag = 0;
    ois.oresmd_uri = usd_sofr;
    out.ois_swaps.push_back(std::move(ois));
    return out;
}

/// The example's conventions with the UK RPI inflation swap the CPI swap sample states.
conv::convention_set with_uk_rpi() {
    auto out = ores::synthetic::tests::ore_example_conventions();
    auto rpi = out.inflation_swaps.front();
    rpi.id = "UKRPI_INFLATIONSWAP";
    rpi.index = "UKRPI";
    rpi.oresmd_uri = uk_rpi;
    out.inflation_swaps.push_back(std::move(rpi));
    return out;
}

/// The spread series of a credit curve, as ORE keys its quotes.
ores::marketdata::datum::market_reference credit_curve(const std::string& entity) {
    namespace md = ores::marketdata::datum;
    const auto quote = md::ore_key_codec::read("CDS/CREDIT_SPREAD/" + entity + "/SNRFOR/USD/5Y");
    return *md::market_reference::of(md::series_of(*quote));
}

/// The single name and index curves of the credit samples, as their curve configurations name them.
const ores::marketdata::projection::ore_projection& sample_curve_names() {
    static const ores::marketdata::projection::ore_projection names(
        std::unordered_map<std::string, std::string>{
            {credit_curve(credit_lei).uri(), "RED:08CAD7|SNRFOR|USD|MR14"},
            {credit_curve("2I65BYEG6").uri(), "RED:2I65BYEG6"},
            {credit_curve("46A844").uri(), "RED:46A844|SNRFOR|USD|XR14"},
            {credit_curve("027A8A").uri(), "RED:027A8A|SNRFOR|USD|XR14"}});
    return names;
}

/// Protection bought in dollars, a running premium against the named curve.
credit_protection_terms bought_protection(const char* notional,
                                          std::chrono::year_month_day start,
                                          std::chrono::year_month_day maturity,
                                          const char* spread,
                                          const std::string& curve_entity) {
    return {.notional = number(notional),
            .currency = std::string("USD"),
            .start = start,
            .maturity = maturity,
            .running_spread = number(spread),
            .reference_entity = std::string(credit_lei),
            .credit_curve = credit_curve(curve_entity),
            .side = protection::buy,
            .convention = std::string("CDS-STANDARD-CONVENTIONS")};
}

/// The id every case's bond security is issued under, which its holding names.
const boost::uuids::uuid& sample_issue_id() {
    static const auto id = boost::uuids::string_generator()("6f1c0d1e-5b8a-4c4e-9d61-2f0a7e3b9c11");
    return id;
}

/// A fixed coupon security, as the builder states one: annual coupons on ACT/ACT.
std::function<std::expected<ores::trading::domain::bond_security, std::string>()>
fixed_security(std::string security_id,
               std::string issuer,
               std::string currency,
               const char* coupon,
               std::chrono::year_month_day issue,
               std::chrono::year_month_day maturity,
               std::string calendar,
               std::string reference_curve) {
    return [=]() -> std::expected<ores::trading::domain::bond_security, std::string> {
        auto security = bond_issue_builder({.issue_id = sample_issue_id(),
                                            .security_id = security_id,
                                            .issuer = issuer,
                                            .currency = currency,
                                            .face_value = number("1"),
                                            .coupon_rate = number(coupon),
                                            .issue_date = issue,
                                            .maturity = maturity,
                                            .calendar = calendar,
                                            .reference_curve = reference_curve})
                            .build();
        if (!security)
            return std::unexpected(security.error().term + ": " + security.error().message);
        return *std::move(security);
    };
}

/// A holding of the case's security.
bond_holding sample_holding(const char* notional, std::string currency) {
    return {.issue_id = sample_issue_id(), .notional = number(notional), .currency = currency};
}

/// Joins the security to each bond of the batch, as the export reader does.
void join_security(ores::trading::domain::instrument_batch& batch,
                   const ores::trading::domain::bond_security& security) {
    const auto first = [](const auto& rows) {
        using row = std::decay_t<decltype(rows.front())>;
        return rows.empty() ? std::optional<row>{} : std::optional<row>{rows.front()};
    };
    for (auto& bond : batch.bond_instruments) {
        bond.issue = security.issue;
        ores::trading::domain::bond_trade_rows trade;
        trade.legs = batch.bond_legs;
        trade.amounts = batch.bond_leg_amounts;
        trade.rates = batch.bond_leg_rates;
        trade.schedules = batch.instrument_schedules;
        trade.schedule_dates = batch.instrument_schedule_dates;
        trade.option = first(batch.instrument_options);
        trade.strike = first(batch.instrument_strikes);
        trade.forward = first(batch.bond_forwards);
        trade.bond_option = first(batch.bond_options);
        trade.trs = first(batch.bond_trs);
        trade.repo = first(batch.bond_repos);
        trade.future = first(batch.bond_futures);
        trade.ascot = first(batch.ascots);
        trade.underlyings = batch.instrument_underlyings;
        ores::trading::domain::assemble_bond(bond,
                                             trade,
                                             {.legs = security.legs,
                                              .amounts = security.amounts,
                                              .rates = security.rates,
                                              .schedules = security.schedules});
    }
}

/// The two tranches of the balance guaranteed swap sample, each amortising yearly.
std::vector<balance_guaranteed_tranche> sample_bgs_tranches() {
    const auto schedule = [](std::vector<std::pair<std::chrono::year_month_day, const char*>> steps,
                             const char* initial) {
        std::vector<tranche_balance> out{{.start = std::nullopt, .notional = number(initial)}};
        for (const auto& [start, notional] : steps)
            out.push_back({.start = start, .notional = number(notional)});
        return out;
    };
    return {{.security_id = "ISIN:XS0983610930",
             .description = std::string("Class A"),
             .balances = schedule({{2022y / 12 / 27, "1000000"},
                                   {2023y / 12 / 28, "900000"},
                                   {2024y / 12 / 27, "800000"},
                                   {2025y / 12 / 27, "700000"},
                                   {2026y / 12 / 27, "600000"},
                                   {2027y / 12 / 28, "500000"},
                                   {2028y / 12 / 27, "400000"},
                                   {2029y / 12 / 27, "300000"},
                                   {2030y / 12 / 27, "200000"},
                                   {2031y / 12 / 28, "100000"},
                                   {2032y / 12 / 27, "0"}},
                                  "1500000")},
            {.security_id = "NA",
             .description = std::string("Class B"),
             .balances = schedule({{2022y / 12 / 27, "300000"},
                                   {2023y / 12 / 28, "300000"},
                                   {2024y / 12 / 27, "300000"},
                                   {2025y / 12 / 27, "300000"},
                                   {2026y / 12 / 27, "300000"},
                                   {2027y / 12 / 28, "300000"},
                                   {2028y / 12 / 27, "300000"},
                                   {2029y / 12 / 27, "300000"},
                                   {2030y / 12 / 27, "300000"},
                                   {2031y / 12 / 28, "300000"},
                                   {2032y / 12 / 27, "200000"},
                                   {2033y / 12 / 27, "100000"},
                                   {2034y / 12 / 27, "0"}},
                                  "350000")}};
}

/// An option on the S&P 500 in dollars, bought, as the equity samples state it.
equity_option_terms spx_option(const char* quantity,
                               option_kind kind,
                               const char* strike,
                               std::chrono::year_month_day expiry,
                               option_position position = option_position::long_option) {
    return {.underlying = reference(spx),
            .currency = std::string("USD"),
            .quantity = number(quantity),
            .kind = kind,
            .strike = number(strike),
            .expiry = expiry,
            .position = position};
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
        {.trade_type = "BalanceGuaranteedSwap",
         .sample_file = "IR_BalanceGuaranteedSwap",
         .trade_id = "BGS1",
         .notional = 1'500'000,
         .build =
             [](const conv::convention_lookup&) {
                 // The sample's fixed leg pays semiannually on A360.
                 const conv::convention_lookup lookup(with_swap("EUR-EURIBOR-6M-SAMPLE",
                                                                "EUR-EURIBOR-6M",
                                                                euribor_6m,
                                                                "Semiannual",
                                                                "F",
                                                                "A360"));
                 const balance_guaranteed_swap_terms terms{
                     .swap = {.notional = number("1500000"),
                              .currency = std::string("EUR"),
                              .start = 2021y / 12 / 27,
                              .maturity = 2035y / 12 / 28,
                              .fixed_rate = number("0.004"),
                              .index = reference(euribor_6m),
                              .fixed_side = side::receive,
                              .convention = "EUR-EURIBOR-6M-SAMPLE"},
                     .reference_security = std::string("ISIN:XS0983610930"),
                     .tranches = sample_bgs_tranches()};
                 return built(balance_guaranteed_swap_builder(lookup, terms).build());
             },
         // The generator books no spread or floor on the floating leg.
         .edit_sample =
             [](std::string text) {
                 return without_element(without_element(std::move(text), "Spreads"), "Floors");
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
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
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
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
        {.trade_type = "CallableSwap",
         .sample_file = "IR_Callable_Swap_Bermudan",
         .trade_id = "CALLABLE_SWAP_withExerciseDate",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const conv::convention_lookup lookup(with_swap("EUR-EURIBOR-3M-SAMPLE",
                                                                "EUR-EURIBOR-3M",
                                                                euribor_3m,
                                                                "Annual",
                                                                "MF",
                                                                "ACT/ACT.ISDA"));
                 const callable_swap_terms terms{
                     .swap = {.notional = number("10000000"),
                              .currency = std::string("EUR"),
                              .start = 2035y / 9 / 30,
                              .maturity = 2045y / 9 / 29,
                              .fixed_rate = number("0.05"),
                              .index = reference(euribor_3m),
                              .fixed_side = side::receive,
                              .convention = "EUR-EURIBOR-3M-SAMPLE"},
                     // The builder calls after the start, so from the sample's second date.
                     .first_call = 2036y / 9 / 29,
                     .position = option_position::short_option};
                 return built(callable_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "FlexiSwap",
         .sample_file = "IR_Flexi_Swap",
         .trade_id = "BGS",
         .notional = 460'656'223.29,
         .build =
             [](const conv::convention_lookup&) {
                 const conv::convention_lookup lookup(with_swap("EUR-EURIBOR-1M-SAMPLE",
                                                                "EUR-EURIBOR-1M",
                                                                euribor_1m,
                                                                "Monthly",
                                                                "MF",
                                                                "A360"));
                 const flexi_swap_terms terms{.swap = {.notional = number("460656223.29"),
                                                       .currency = std::string("EUR"),
                                                       .start = 2024y / 12 / 20,
                                                       .maturity = 2027y / 12 / 21,
                                                       .fixed_rate = number("0.002"),
                                                       .index = reference(euribor_1m),
                                                       .fixed_side = side::receive,
                                                       .convention = "EUR-EURIBOR-1M-SAMPLE"},
                                              .position = option_position::short_option,
                                              .lower_notional_bound = number("451389557.145667")};
                 return built(flexi_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "KnockOutSwap",
         .sample_file = "Exotic_KnockOutSwap",
         .trade_id = "KnockOutSwap_example",
         .notional = 100'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const conv::convention_lookup lookup(with_sofr_swap());
                 const knock_out_swap_terms terms{.swap = {.notional = number("100000000"),
                                                           .currency = std::string("USD"),
                                                           .start = 2024y / 5 / 2,
                                                           .maturity = 2029y / 5 / 2,
                                                           .fixed_rate = number("0.05"),
                                                           .index = reference(usd_sofr),
                                                           .fixed_side = side::pay,
                                                           .convention = "USD-SOFR-OIS-SAMPLE"},
                                                  .barrier_type = std::string("UpAndOut"),
                                                  .barrier_level = number("0.05"),
                                                  .barrier_start = 2027y / 5 / 3};
                 return built(knock_out_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "CrossCurrencySwap",
         .sample_file = "IRFX_Cross_Currency_Swap_NDIRS",
         .trade_id = "NonDeliverable_CCS_CLP_USD_using_CrossCurrencySwap",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 const cross_currency_swap_terms terms{
                     .domestic = {.notional = number("1000000"),
                                  .currency = std::string("USD"),
                                  .start = 2027y / 4 / 4,
                                  .maturity = 2037y / 4 / 3,
                                  .fixed_rate = number("0.015"),
                                  .index = reference(usd_libor_3m),
                                  .fixed_side = side::pay},
                     .foreign_notional = number("851000000"),
                     .foreign_currency = std::string("CLP"),
                     .foreign_index = reference(clp_camara)};
                 return built(cross_currency_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "InflationSwap",
         .sample_file = "Inflation_CPI_Swap",
         .trade_id = "CPI_Swap_using_InflationSwap",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const conv::convention_lookup lookup(with_uk_rpi());
                 const inflation_swap_terms terms{.notional = number("10000000"),
                                                  .currency = std::string("GBP"),
                                                  .start = 2023y / 7 / 10,
                                                  .maturity = 2028y / 7 / 9,
                                                  .fixed_rate = number("0.02"),
                                                  .index = reference(uk_rpi),
                                                  .base_cpi = 210.0,
                                                  .fixed_side = side::pay};
                 return built(inflation_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "EquityOption",
         .sample_file = "Equity_Option_European",
         .trade_id = "EquityOption",
         .notional = 775 * 2800,
         .build =
             [](const conv::convention_lookup&) {
                 return built(equity_option_builder(
                                  spx_option("775", option_kind::call, "2800", 2025y / 2 / 20))
                                  .build());
             }},
        {.trade_type = "EquityBarrierOption",
         .sample_file = "Equity_Barrier_Option",
         .trade_id = "EQBarrierOption",
         .notional = 1000 * 3200,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_barrier_option_builder<equity_barrier_product::barrier>(
                         {.option = spx_option("1000", option_kind::call, "3200", 2026y / 8 / 15),
                          .barrier_type = std::string("UpAndOut"),
                          .levels = std::vector{number("3500")}})
                         .build());
             }},
        {.trade_type = "EquityEuropeanBarrierOption",
         .sample_file = "Equity_European_Barrier_Option",
         .trade_id = "EQEuropeanBarrierOption",
         .notional = 1000 * 3200,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_barrier_option_builder<equity_barrier_product::european_barrier>(
                         {.option = spx_option("1000", option_kind::call, "3200", 2026y / 8 / 15),
                          .barrier_type = std::string("UpAndOut"),
                          .levels = std::vector{number("3500")}})
                         .build());
             }},
        {.trade_type = "EquityDoubleBarrierOption",
         .sample_file = "Equity_Double_Barrier_Option",
         .trade_id = "EQDoubleBarrierOption",
         .notional = 1000 * 3200,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_barrier_option_builder<equity_barrier_product::double_barrier>(
                         {.option = spx_option("1000", option_kind::call, "3200", 2026y / 8 / 15),
                          .barrier_type = std::string("KnockOut"),
                          .levels = std::vector{number("3000"), number("3500")}})
                         .build());
             }},
        {.trade_type = "EquityDigitalOption",
         .sample_file = "Equity_Digital_Option",
         .trade_id = "EQDigitalOption",
         .notional = 1000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_digital_option_builder(
                         {.option = spx_option("1000", option_kind::call, "3300", 2026y / 7 / 17),
                          .payout = number("1000")})
                         .build());
             },
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
        {.trade_type = "EquityTouchOption",
         .sample_file = "Equity_OneTouch_Option",
         .trade_id = "EQOneTouchOption",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_touch_option_builder({.underlying = reference(spx),
                                                  .currency = std::string("USD"),
                                                  .payout = number("1000000"),
                                                  .barrier_type = std::string("UpAndIn"),
                                                  .level = number("3300"),
                                                  .expiry = 2026y / 7 / 17,
                                                  .position = option_position::long_option})
                         .build());
             }},
        {.trade_type = "EquityAsianOption",
         .sample_file = "Equity_Asian_Option",
         .trade_id = "EQAsianOption",
         .notional = 3100,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_asian_option_builder(
                         {.option = spx_option("1", option_kind::call, "3100", 2026y / 1 / 28),
                          .averaging_start = 2025y / 7 / 12})
                         .build());
             }},
        {.trade_type = "EquityForward",
         .sample_file = "Equity_Forward",
         .trade_id = "EqForward",
         .notional = 775 * 2800,
         .build =
             [](const conv::convention_lookup&) {
                 return built(equity_forward_builder({.underlying = reference(spx),
                                                      .currency = std::string("USD"),
                                                      .quantity = 775.0,
                                                      .forward_price = number("2800"),
                                                      .maturity = 2025y / 2 / 20,
                                                      .position = option_position::long_option})
                                  .build());
             }},
        {.trade_type = "EquityVarianceSwap",
         .sample_file = "Equity_Variance_Swap",
         .trade_id = "Var_Swap",
         .notional = 50'000,
         .build =
             [](const conv::convention_lookup&) {
                 // The sample states its strike as a volatility of 0.20, which is a variance of
                 // 0.04.
                 return built(
                     equity_variance_swap_builder({.underlying = reference(spx),
                                                   .currency = std::string("USD"),
                                                   .notional = number("50000"),
                                                   .variance_strike = 0.04,
                                                   .start = 2025y / 2 / 20,
                                                   .maturity = 2025y / 5 / 20,
                                                   .position = option_position::long_option})
                         .build());
             }},
        {.trade_type = "EquityCliquetOption",
         .sample_file = "Exotic_Equity_Cliquet_Option",
         .trade_id = "EQ_CLIQUET_SPX",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(equity_cliquet_option_builder(
                                  {.option = spx_option("1000000",
                                                        option_kind::call,
                                                        "1",
                                                        2028y / 7 / 16,
                                                        option_position::short_option),
                                   .start = 2023y / 7 / 17,
                                   .reset_tenor = std::string("1Y")})
                                  .build());
             }},
        {.trade_type = "CommodityForward",
         .sample_file = "Commodity_Forward",
         .trade_id = "CommodityForward",
         .notional = 1000 * 1355,
         .build =
             [](const conv::convention_lookup&) {
                 return built(commodity_forward_builder({.underlying = reference(gold),
                                                         .currency = std::string("USD"),
                                                         .quantity = number("1000"),
                                                         .price = number("1355"),
                                                         .maturity = 2025y / 6 / 21,
                                                         .position = option_position::short_option})
                                  .build());
             }},
        {.trade_type = "CommodityOption",
         .sample_file = "Commodity_Option",
         .trade_id = "CommodityOption",
         .notional = 500'000 * 70,
         .build =
             [](const conv::convention_lookup&) {
                 return built(commodity_option_builder({.underlying = reference(wti),
                                                        .currency = std::string("USD"),
                                                        .quantity = number("500000"),
                                                        .kind = option_kind::put,
                                                        .strike = number("70"),
                                                        .expiry = 2026y / 4 / 19,
                                                        .position = option_position::short_option})
                                  .build());
             }},
        {.trade_type = "CommodityVarianceSwap",
         .sample_file = "Commodity_Variance_Swap",
         .trade_id = "Commodity_VarianceSwap_NYMEX_NG",
         .notional = 1,
         .build =
             [](const conv::convention_lookup&) {
                 // The sample's strike of 0.05 is a volatility, which is a variance of 0.0025.
                 return built(commodity_variance_swap_builder({.underlying = reference(henry_hub),
                                                               .currency = std::string("USD"),
                                                               .notional = number("1"),
                                                               .variance_strike = 0.0025,
                                                               .start = 2025y / 5 / 16,
                                                               .maturity = 2025y / 9 / 20})
                                  .build());
             }},
        {.trade_type = "CommodityAveragePriceOption",
         .sample_file = "Commodity_APO_NYMEX_CL",
         .trade_id = "Commodity_APO_NYMEX_CSX",
         .notional = 6144 * 64.55,
         .build =
             [](const conv::convention_lookup&) {
                 return built(commodity_average_price_option_builder(
                                  {.option = {.underlying = reference(wti),
                                              .currency = std::string("USD"),
                                              .quantity = number("6144"),
                                              .kind = option_kind::call,
                                              .strike = number("64.55"),
                                              .expiry = 2025y / 6 / 17,
                                              .position = option_position::short_option},
                                   .averaging_start = 2025y / 5 / 18})
                                  .build());
             },
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
        {.trade_type = "CommodityOptionStrip",
         .sample_file = "Commodity_APO_Strip_NYMEX_CSX",
         .trade_id = "Commodity_APO_Strip_NYMEX_CL",
         .notional = 6144 * 64.55,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     commodity_option_strip_builder({.underlying = reference(wti),
                                                     .currency = std::string("USD"),
                                                     .quantity = number("6144"),
                                                     .kind = option_kind::call,
                                                     .strike = number("64.55"),
                                                     .start = 2025y / 5 / 18,
                                                     .maturity = 2026y / 5 / 18,
                                                     .roll_tenor = std::string("1M"),
                                                     .position = option_position::short_option})
                         .build());
             },
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
        {.trade_type = "CommoditySwap",
         .sample_file = "Commodity_Basis_Swap_NYMEX_CL",
         .trade_id = "Commodity_Basis_Swap_NYMEX_CL",
         .notional = 77'500,
         .build =
             [](const conv::convention_lookup&) {
                 return built(commodity_swap_builder({.underlying = reference(wti),
                                                      .currency = std::string("USD"),
                                                      .quantity = number("77500"),
                                                      .price = number("0.285"),
                                                      .start = 2025y / 4 / 7,
                                                      .maturity = 2025y / 10 / 4,
                                                      .fixed_side = side::receive})
                                  .build());
             }},
        {.trade_type = "CommoditySwaption",
         .sample_file = "Commodity_Swaption_NYMEX_NG",
         .trade_id = "Commodity_Swaption_NYMEX_NG",
         .notional = 10'000 * 3.01 * 365,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     commodity_swaption_builder({.swap = {.underlying = reference(henry_hub),
                                                          .currency = std::string("USD"),
                                                          .quantity = number("10000"),
                                                          .price = number("3.01"),
                                                          .start = 2026y / 5 / 19,
                                                          .maturity = 2027y / 5 / 18,
                                                          .fixed_side = side::pay},
                                                 .expiry = 2025y / 5 / 9,
                                                 .position = option_position::long_option})
                         .build());
             },
         .edit_sample =
             [](std::string text) {
                 return without_element(text, "Premiums");
             }},
        {.trade_type = "EquitySwap",
         .sample_file = "Equity_Swap",
         .trade_id = "EqSwap",
         .notional = 2'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const conv::convention_lookup lookup(with_swap(
                     "USD-LIBOR-1M-SAMPLE", "USD-LIBOR-1M", usd_libor_1m, "Monthly", "MF", "A360"));
                 return built(
                     equity_swap_builder(lookup,
                                         {.underlying = reference(spx),
                                          .quantity = 1000.0,
                                          .position = option_position::short_option,
                                          .funding = {.notional = number("2000000"),
                                                      .currency = std::string("USD"),
                                                      .start = 2025y / 10 / 16,
                                                      .maturity = 2025y / 12 / 31,
                                                      .fixed_rate = number("0"),
                                                      .index = reference(usd_libor_1m),
                                                      .fixed_side = side::pay,
                                                      .convention = "USD-LIBOR-1M-SAMPLE"}})
                         .build());
             }},
        {.trade_type = "EquityOutperformanceOption",
         .sample_file = "Equity_OutperformanceOption",
         .trade_id = "OutperformanceOption1#KnockIn",
         .notional = 500'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     equity_outperformance_option_builder({.underlying_1 = reference(spx),
                                                           .underlying_2 = reference(ndx),
                                                           .currency = std::string("USD"),
                                                           .notional = number("500000"),
                                                           .kind = option_kind::call,
                                                           .expiry = 2025y / 3 / 3,
                                                           .position = option_position::long_option,
                                                           .initial_price_1 = number("11500"),
                                                           .initial_price_2 = number("14000"),
                                                           .strike_return = number("0.01"),
                                                           .knock_in_price = number("12000")})
                         .build());
             }},
        {.trade_type = "EquityAccumulator",
         .sample_file = "Exotic_EquityAccumulator_single_name",
         .trade_id = "EQ_DECUMULATOR",
         .notional = 30 * 4000 * 12,
         .build =
             [](const conv::convention_lookup&) {
                 return built(equity_accumulator_builder({.underlying = reference(stoxx50),
                                                          .currency = std::string("EUR"),
                                                          .fixing_amount = number("30"),
                                                          .strike = number("4000"),
                                                          .knock_out = number("3500"),
                                                          .start = 2025y / 2 / 5,
                                                          .expiry = 2026y / 2 / 5,
                                                          .position = option_position::long_option})
                                  .build());
             }},
        {.trade_type = "EquityTaRF",
         .sample_file = "Exotic_EquityTaRF",
         .trade_id = "EquityTaRF",
         .notional = 775 * 2900 * 5,
         .build =
             [](const conv::convention_lookup&) {
                 return built(equity_tarf_builder({.underlying = reference(spx),
                                                   .currency = std::string("USD"),
                                                   .fixing_amount = number("775"),
                                                   .strike = number("2900"),
                                                   .target_amount = number("100"),
                                                   .start = 2024y / 8 / 12,
                                                   .expiry = 2033y / 8 / 11,
                                                   .position = option_position::long_option})
                                  .build());
             }},
        {.trade_type = "EquityWorstOfBasketSwap",
         .sample_file = "Exotic_EquityWorstOfBasketSwap",
         .trade_id = "EQ_WorstOfBasketSwap",
         .notional = 1'955'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     equity_worst_of_basket_swap_builder(
                         lookup,
                         {.basket =
                              std::vector<equity_basket_member>{
                                  {reference(stoxx50e), number("3481.44")},
                                  {reference(spx), number("3714.24")}},
                          .observation_dates =
                              std::vector<std::chrono::year_month_day>{
                                  2025y / 1 / 22, 2025y / 7 / 25, 2026y / 1 / 22, 2026y / 7 / 27},
                          .funding_index = reference(euribor_3m),
                          .currency = std::string("EUR"),
                          .notional = number("1955000"),
                          .start = 2024y / 7 / 25,
                          .maturity = 2026y / 7 / 27,
                          .position = option_position::long_option})
                         .build());
             }},
        {.trade_type = "DoubleDigitalOption",
         .sample_file = "Exotic_Double_Digital_Option",
         .trade_id = "DOUBLEDIGITALOPTION",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     double_digital_option_builder({.expiry = 2027y / 7 / 24,
                                                    .settlement = 2027y / 7 / 26,
                                                    .binary_payout = number("1000000"),
                                                    .binary_level_1 = number("1.2"),
                                                    .binary_level_2 = number("0.009"),
                                                    .kind_1 = digital_kind::call,
                                                    .kind_2 = digital_kind::put,
                                                    .position = option_position::long_option,
                                                    .pay_currency = std::string("USD"),
                                                    .underlying_1 = reference(eur_usd_tr20h),
                                                    .underlying_2 = reference(jpy_usd_tr20h)})
                         .build());
             }},
        {.trade_type = "PerformanceOption_01",
         .sample_file = "Exotic_PerformanceOption_01_COM",
         .trade_id = "Commodity_Spread_PERFORMANCEOPTION_01",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(performance_option_builder(
                                  {.notional = number("1000000"),
                                   .participation_rate = number("1.0"),
                                   .valuation_date = 2025y / 5 / 16,
                                   .settlement_date = 2025y / 5 / 18,
                                   .strike_prices = std::vector{number("1"), number("1")},
                                   .strike = number("-10"),
                                   .position = option_position::long_option,
                                   .pay_currency = std::string("USD"),
                                   .underlyings = std::vector{reference(wti), reference(brent)}})
                                  .build());
             }},
        {.trade_type = "CreditDefaultSwap",
         .sample_file = "Credit_Default_Swap",
         .trade_id = "CDS",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     credit_default_swap_builder(
                         lookup,
                         bought_protection(
                             "10000000", 2023y / 1 / 27, 2033y / 1 / 27, "0.01", credit_lei))
                         .build());
             }},
        {.trade_type = "IndexCreditDefaultSwap",
         .sample_file = "Credit_Index_Credit_Default_Swap",
         .trade_id = "INDEX_CDS",
         .notional = 300'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     index_credit_default_swap_builder(
                         lookup,
                         bought_protection(
                             "300000", 2024y / 9 / 20, 2034y / 12 / 20, "0.01", "2I65BYEG6"))
                         .build());
             }},
        {.trade_type = "IndexCreditDefaultSwapOption",
         .sample_file = "Credit_Index_CDS_Option",
         .trade_id = "INDEX_CDS_OPTION",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     index_credit_default_swap_option_builder(
                         lookup,
                         {.swap = bought_protection(
                              "10000000", 2025y / 7 / 27, 2030y / 7 / 25, "0.005", "2I65BYEG6"),
                          .expiry = 2025y / 7 / 26,
                          .strike = number("1.0"),
                          .index_term = std::string("5Y"),
                          .position = option_position::long_option})
                         .build());
             }},
        {.trade_type = "CreditLinkedSwap",
         .sample_file = "Credit_CreditLinkedSwap",
         .trade_id = "CreditLinkedSwap",
         .notional = 152'350'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 auto terms = bought_protection(
                     "152350000", 2021y / 7 / 17, 2034y / 6 / 17, "0.066", "46A844");
                 terms.side = protection::sell;
                 return built(credit_linked_swap_builder(lookup, terms).build());
             }},
        {.trade_type = "RiskParticipationAgreement",
         .sample_file = "Credit_RiskParticipationAgreement_on_CallableSwap",
         .trade_id = "RPA_CALLABLE",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 // The sample's fixed leg pays annually, ACT/ACT, rolling following.
                 const conv::convention_lookup lookup(with_swap("EUR-EURIBOR-3M-SAMPLE",
                                                                "EUR-EURIBOR-3M",
                                                                euribor_3m,
                                                                "Annual",
                                                                "F",
                                                                "ACT/ACT.ISDA"));
                 return built(risk_participation_agreement_builder(
                                  lookup,
                                  {.underlying = {.notional = number("10000000"),
                                                  .currency = std::string("EUR"),
                                                  .start = 2032y / 4 / 22,
                                                  .maturity = 2042y / 4 / 22,
                                                  .fixed_rate = number("0.05"),
                                                  .index = reference(euribor_3m),
                                                  .fixed_side = side::receive,
                                                  .convention = "EUR-EURIBOR-3M-SAMPLE"},
                                   .participation_rate = 0.9,
                                   .reference_entity = std::string(credit_lei),
                                   .credit_curve = credit_curve("027A8A"),
                                   .side = protection::buy,
                                   .fee = number("121171.72"),
                                   .convention = std::string("CDS-STANDARD-CONVENTIONS")})
                                  .build());
             }},
        {.trade_type = "SyntheticCDO",
         .sample_file = "Credit_Synthetic_CDO_refdata",
         .trade_id = "CDO_06_10",
         .notional = 300'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     synthetic_cdo_builder(
                         lookup,
                         {.protection = bought_protection(
                              "300000", 2025y / 2 / 20, 2034y / 12 / 20, "0.01", "2I65BYEG6"),
                          .attachment_point = number("0.06"),
                          .detachment_point = number("0.09")})
                         .build());
             }},
        {.trade_type = "Bond",
         .sample_file = "Cash_Bonds",
         .trade_id = "Bond_Fixed",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(bond_builder(sample_holding("10000000", "EUR")).build());
             },
         .security = fixed_security("SECURITY_1",
                                    "CPTY_C",
                                    "EUR",
                                    "0.05",
                                    2025y / 2 / 3,
                                    2035y / 2 / 3,
                                    "TARGET",
                                    "EUR-EURIBOR-6M")},
        {.trade_type = "ForwardBond",
         .sample_file = "Cash_Bonds",
         .trade_id = "FwdBond_Fixed",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(forward_bond_builder({.holding = sample_holding("10000000", "EUR"),
                                                    .long_in_forward = true,
                                                    .forward_maturity = 2016y / 8 / 8,
                                                    .settlement = 2016y / 7 / 20,
                                                    .lock_rate = number("0.05")})
                                  .build());
             },
         .security = fixed_security("SECURITY_1",
                                    "CPTY_C",
                                    "EUR",
                                    "0.05",
                                    2025y / 2 / 1,
                                    2035y / 2 / 3,
                                    "TARGET",
                                    "EUR-EURIBOR-6M")},
        {.trade_type = "BondRepo",
         .sample_file = "Cash_BondRepo_and_Bond",
         .trade_id = "Repo",
         .notional = 28'371'509.99,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     bond_repo_builder({.holding = sample_holding("27807597.777444", "USD"),
                                        .repo_rate = number("0.0178"),
                                        .start = 2024y / 2 / 12,
                                        .end = 2026y / 5 / 14})
                         .build());
             },
         .security = fixed_security("ISIN:US912828X703",
                                    "UNITED STATES TREASURY",
                                    "USD",
                                    "0.02",
                                    2017y / 5 / 1,
                                    2025y / 4 / 30,
                                    "UnitedStates.FederalReserve",
                                    "USD-LIBOR-3M")},
        {.trade_type = "BondOption",
         .sample_file = "BondOption_StrikePrice_StrikeYield",
         .trade_id = "Bond_Call_Option_StrikePrice",
         .notional = 10'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(bond_option_builder({.holding = sample_holding("10000000", "EUR"),
                                                   .kind = option_kind::call,
                                                   .strike = number("100"),
                                                   .expiry = 2028y / 2 / 2,
                                                   .position = option_position::long_option})
                                  .build());
             },
         .security = fixed_security("ISIN:IE00BH3SQ895",
                                    "IRELAND (GOVERNMENT)",
                                    "EUR",
                                    "0.011",
                                    2019y / 1 / 16,
                                    2029y / 5 / 15,
                                    "TARGET",
                                    "EUR-EURIBOR-6M")},
        {.trade_type = "BondTRS",
         .sample_file = "Credit_Bond_TRS",
         .trade_id = "BondTRS",
         .notional = 800'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(bond_trs_builder({.holding = sample_holding("800000", "EUR"),
                                                .side = return_side::pay,
                                                .funding_rate = number("-0.0055"),
                                                .start = 2025y / 2 / 13,
                                                .end = 2025y / 5 / 17})
                                  .build());
             },
         .security = fixed_security("ISIN:IE00BH3SQ895",
                                    "IRELAND (GOVERNMENT)",
                                    "EUR",
                                    "0.011",
                                    2019y / 1 / 16,
                                    2029y / 5 / 15,
                                    "TARGET",
                                    "EUR-EURIBOR-6M")},
        {.trade_type = "CompositeTrade",
         .sample_file = "Hybrid_CompositeTrade",
         .trade_id = "EQ_SYNTHETIC_FORWARD_RIC:.SPX",
         .notional = 775 * 2147.56,
         .build =
             [](const conv::convention_lookup&) {
                 return built(composite_trade_builder({.currency = std::string("USD"),
                                                       .notional_calculation = std::string("Mean")})
                                  .build());
             },
         .structure_role = "composite",
         .members = {{.trade_type = "EquityOption",
                      .build =
                          [](const conv::convention_lookup&) {
                              return built(equity_option_builder(spx_option("775",
                                                                            option_kind::call,
                                                                            "2147.56",
                                                                            2025y / 10 / 10))
                                               .build());
                          }},
                     {.trade_type = "EquityOption",
                      .build =
                          [](const conv::convention_lookup&) {
                              return built(
                                  equity_option_builder(spx_option("775",
                                                                   option_kind::put,
                                                                   "2147.56",
                                                                   2025y / 10 / 10,
                                                                   option_position::short_option))
                                      .build());
                          }}}},
        {.trade_type = "ContractForDifference",
         .sample_file = "Hybrid_CFD",
         .trade_id = "EquityCFD",
         .notional = 1000 * 3399.20,
         .build =
             [](const conv::convention_lookup&) {
                 return built(contract_for_difference_builder({.return_side = side::receive,
                                                               .currency = std::string("EUR"),
                                                               .start = 2021y / 5 / 29,
                                                               .end = 2025y / 2 / 11,
                                                               .initial_price = number("3399.20")})
                                  .build());
             },
         .structure_role = "total_return_swap",
         .members = {{.trade_type = "EquityPosition",
                      .build =
                          [](const conv::convention_lookup&) {
                              return built(
                                  equity_position_builder({.underlying = reference(stoxx50e),
                                                           .currency = std::string("EUR"),
                                                           .quantity = 1000.0,
                                                           .price = number("3399.20")})
                                      .build());
                          }}}},
        {.trade_type = "TotalReturnSwap",
         .sample_file = "Hybrid_GenericTRS_with_Bond",
         .trade_id = "TRS_with_Bond",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup& lookup) {
                 return built(
                     total_return_swap_builder(lookup,
                                               {.return_leg = {.return_side = side::receive,
                                                               .currency = std::string("EUR"),
                                                               .start = 2022y / 9 / 4,
                                                               .end = 2025y / 9 / 4,
                                                               .initial_price = number("1.05")},
                                                .funding_notional = number("1000000"),
                                                .funding_index = reference(euribor_6m)})
                         .build());
             },
         .structure_role = "total_return_swap",
         .members = {{.trade_type = "Bond",
                      .build =
                          [](const conv::convention_lookup&) {
                              return built(bond_builder(sample_holding("1000000", "EUR")).build());
                          },
                      .security = fixed_security("ISIN:IE00BH3SQ895",
                                                 "IRELAND (GOVERNMENT)",
                                                 "EUR",
                                                 "0.011",
                                                 2019y / 1 / 16,
                                                 2029y / 5 / 15,
                                                 "TARGET",
                                                 "EUR-EURIBOR-6M")}}},
        {.trade_type = "CallableBond",
         .sample_file = "Credit_CallableBond",
         .trade_id = "CallableBondTrade_Call",
         .notional = 100'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 const auto call = [](std::chrono::year_month_day date) {
                     return bond_call{.date = date, .style = "American"};
                 };
                 return built(callable_bond_builder({.holding = sample_holding("100000000", "EUR"),
                                                     .calls = std::vector{call(2026y / 10 / 25),
                                                                          call(2027y / 10 / 25),
                                                                          call(2028y / 10 / 25)}})
                                  .build());
             },
         .security = fixed_security("CallableBond_CALL",
                                    "CPTY_C",
                                    "EUR",
                                    "0.025",
                                    2024y / 2 / 26,
                                    2030y / 2 / 25,
                                    "TARGET",
                                    "EUR-EURIBOR-3M")},
        {.trade_type = "ConvertibleBond",
         .sample_file = "Cash_Ascot",
         .trade_id = "ConvertibleBond",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(convertible_bond_builder({.holding = sample_holding("1000000", "USD"),
                                                        .share = std::string("RIC:LYV.N"),
                                                        .conversion_ratio = 0.009532})
                                  .build());
             },
         .security = fixed_security("ISIN:US531229AR32",
                                    "SIRIUS XM HOLDINGS INC",
                                    "USD",
                                    "0.02375",
                                    2023y / 9 / 14,
                                    2053y / 9 / 30,
                                    "UnitedStates.NYSE",
                                    "USD-SOFR")},
        {.trade_type = "Ascot",
         .sample_file = "Cash_Ascot",
         .trade_id = "Ascot",
         .notional = 1'000'000,
         .build =
             [](const conv::convention_lookup&) {
                 return built(
                     ascot_builder({.convertible = {.holding = sample_holding("1000000", "EUR"),
                                                    .share = std::string("RIC:DHER.DE"),
                                                    .conversion_ratio = 0.0001},
                                    .kind = option_kind::call,
                                    .position = option_position::long_option,
                                    .funding_index = reference(euribor_3m),
                                    .recall_spread = number("0.02"),
                                    .start = 2021y / 10 / 8,
                                    .end = 2030y / 10 / 8})
                         .build());
             },
         .security = fixed_security("ISIN:DE000A3H2WP2",
                                    "DELIVERY HERO SE",
                                    "EUR",
                                    "0.00875",
                                    2020y / 7 / 15,
                                    2025y / 7 / 15,
                                    "TARGET",
                                    "EUR-EURIBOR-3M")},
        {.trade_type = "ScriptedTrade",
         .sample_file = "Exotic_RainbowOption",
         .trade_id = "BestOfAssetOrCashRainbowOption#1",
         .notional = 2000,
         .build =
             [](const conv::convention_lookup&) {
                 // The inputs the library's script reads, in the order it states them.
                 std::vector<ores::trading::domain::script_input> inputs;
                 for (const auto& [name, type, array] :
                      std::vector<std::tuple<std::string, std::string, bool>>{
                          {"Expiry", "Event", false},
                          {"Settlement", "Event", false},
                          {"LongShort", "Number", false},
                          {"Notional", "Number", false},
                          {"Strike", "Number", false},
                          {"Underlyings", "Index", true},
                          {"Weights", "Number", true},
                          {"PayCcy", "Currency", false}}) {
                     ores::trading::domain::script_input input;
                     input.script_name = "BestOfAssetOrCashRainbowOption";
                     input.sequence_number = static_cast<int>(inputs.size()) + 1;
                     input.input_name = name;
                     input.data_type = type;
                     input.is_array = array;
                     inputs.push_back(std::move(input));
                 }
                 return built(
                     scripted_trade_builder(
                         {.script_name = std::string("BestOfAssetOrCashRainbowOption"),
                          .inputs = std::move(inputs),
                          .variables =
                              {{"Expiry", "Event", std::string("2025-08-31")},
                               {"Settlement", "Event", std::string("2025-09-05")},
                               {"LongShort", "Number", std::string("1")},
                               {"Notional", "Number", std::string("1")},
                               {"Strike", "Number", std::string("2000")},
                               {"Underlyings", "Index", std::vector<std::string>{spx, stoxx50e}},
                               {"Weights", "Number", std::vector<std::string>{"1.0", "1.0"}},
                               {"PayCcy", "Currency", std::string("USD")}}})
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
trade_renamed(const std::string& commented, const std::string& id, const std::string& renamed) {
    // A sample may comment out a Trade tag, which would otherwise open the match.
    const auto text = std::regex_replace(commented, std::regex(R"(<!--[\s\S]*?-->)"), "");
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

/// States the trade's keys on every row of the batch.
void key_rows(ores::trading::domain::instrument_batch& batch,
              const boost::uuids::uuid& id,
              const std::string& trade_type) {
    const ores::trading::service::instrument_keys keys{id, trade_type, boost::uuids::nil_uuid()};
    ores::utility::codec::apply_fields(
        [&](const auto&... fields) {
            (
                [&] {
                    for (auto& row : batch.*(fields.member))
                        ores::trading::service::state_keys(row, keys);
                }(),
                ...);
        },
        wire_fields(std::type_identity<ores::trading::domain::instrument_batch>{}));
}

/// Appends every row of one batch to another.
void append_rows(ores::trading::domain::instrument_batch& into,
                 const ores::trading::domain::instrument_batch& from) {
    ores::utility::codec::apply_fields(
        [&](const auto&... fields) {
            ((into.*(fields.member))
                 .insert((into.*(fields.member)).end(),
                         (from.*(fields.member)).begin(),
                         (from.*(fields.member)).end()),
             ...);
        },
        wire_fields(std::type_identity<ores::trading::domain::instrument_batch>{}));
}

/**
 * @brief The ORE XML of the built trade. A container's members are keyed by
 * trades of their own and joined to it through its structure, as booking
 * states them.
 */
std::string exported(const sample_case& c,
                     ores::trading::domain::instrument_batch batch,
                     const conv::convention_lookup& lookup) {
    static boost::uuids::random_generator ids;
    const auto id = ids();
    key_rows(batch, id, c.trade_type);
    if (c.security) {
        const auto security = c.security();
        REQUIRE(security);
        join_security(batch, *security);
    }
    std::vector<ores::trading::messaging::trade_export_item> items(1);
    items[0].anchor.id = id;
    items[0].anchor.trade_type = c.trade_type;
    items[0].ore_id = "built";
    if (!c.members.empty()) {
        const auto structure_id = ids();
        ores::trading::domain::trade_envelope_data envelope;
        envelope.counter_party = "CPTY_A";
        items[0].envelope = std::move(envelope);
        const auto join = [&](const boost::uuids::uuid& trade, std::string role, int sequence) {
            ores::trading::domain::structure_member member;
            member.trade_id = trade;
            member.structure_id = structure_id;
            member.role = std::move(role);
            member.sequence_number = sequence;
            batch.structure_members.push_back(std::move(member));
        };
        join(id, c.structure_role, 1);
        int sequence = 0;
        for (const auto& m : c.members) {
            auto rows = m.build(lookup);
            INFO("member " << m.trade_type << " of " << c.name());
            REQUIRE(rows);
            const auto member_id = ids();
            key_rows(*rows, member_id, m.trade_type);
            if (m.security) {
                const auto security = m.security();
                REQUIRE(security);
                join_security(*rows, *security);
            }
            append_rows(batch, *rows);
            ores::trading::messaging::trade_export_item item;
            item.anchor.id = member_id;
            item.anchor.trade_type = m.trade_type;
            item.ore_id = "member" + std::to_string(++sequence);
            items.push_back(std::move(item));
            join(member_id, "sub_trade", sequence);
        }
    }
    return ores::ore::xml::exporter::export_portfolio(
        items, batch, ores::testing::seeded_calendar_names(), sample_curve_names());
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
            const auto twin =
                trade_renamed(exported(c, *instrument, lookup), "", c.name() + "-built");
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
