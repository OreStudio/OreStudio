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
#include "calendar_names_fixture.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include "ores.ore.core/domain/conventions_package.hpp"
#include "ores.ore.core/xml/record.hpp"
#include "ores.ore.core/xml/roundtrip_harness.hpp"
#include "ores.refdata.api/domain/convention_family_registry.hpp"
#include "ores.refdata.api/domain/deposit_convention_codec.hpp"
#include "ores.testing/calendar_names_seed.hpp"
#include "ores.testing/project_root.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "test_helpers.hpp"
#include <boost/log/core.hpp>
#include <boost/log/sinks/sync_frontend.hpp>
#include <boost/log/sinks/text_ostream_backend.hpp>
#include <boost/smart_ptr/make_shared_object.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <filesystem>
#include <fstream>
#include <set>
#include <sstream>
#include <stdexcept>
#include <string>

/**
 * @file conventions_package_tests.cpp
 * @brief The ORE document split at the family boundary, and put back together.
 *
 * The package is the mapper's intermediate shape. The corpus is the comparison:
 * every file carries as many rows as it has elements, and the export bytes the
 * round trip tests pin come out of the package.
 */

namespace {

using namespace ores::ore::domain;

std::filesystem::path corpus_root() {
    return ores::testing::project_root::resolve("external/ore/examples");
}

ores::ore::xml::record_reader root_of(const conventions& document) {
    return ores::ore::xml::record_reader(
        *ores::ore::xml::generated::conventions::conventions_document().root, &document);
}

std::size_t count(const conventions& document, std::string_view element) {
    return root_of(document).children(element).size();
}

// The records the logging core writes while one of these is alive.
class captured_log {
public:
    captured_log()
        : stream_(boost::make_shared<std::ostringstream>()) {
        auto backend = boost::make_shared<boost::log::sinks::text_ostream_backend>();
        backend->add_stream(stream_);
        backend->auto_flush(true);
        sink_ = boost::make_shared<sink_type>(backend);
        const auto core = boost::log::core::get();
        was_enabled_ = core->get_logging_enabled();
        core->set_logging_enabled(true);
        core->add_sink(sink_);
    }

    ~captured_log() {
        const auto core = boost::log::core::get();
        core->remove_sink(sink_);
        core->set_logging_enabled(was_enabled_);
    }

    captured_log(const captured_log&) = delete;
    captured_log& operator=(const captured_log&) = delete;

    std::string text() const {
        return stream_->str();
    }

private:
    using sink_type = boost::log::sinks::synchronous_sink<boost::log::sinks::text_ostream_backend>;
    boost::shared_ptr<std::ostringstream> stream_;
    boost::shared_ptr<sink_type> sink_;
    bool was_enabled_{};
};

}

TEST_CASE("the_package_carries_one_row_for_every_document_element", "[ore][conventions][package]") {
    int checked = 0;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        // A convention naming a calendar the platform lacks is left out, so
        // the rows match the conventions that cross rather than every element.
        const auto original = load(path);
        const auto document = crossing_conventions(original);
        const auto package = split_conventions(original, ores::testing::seeded_calendar_names());

        const auto rows_of = [&package](std::string_view family) {
            std::size_t count = 0;
            for (const auto& row : package.bundle.rows)
                if (row.family == family)
                    ++count;
            return count;
        };

        INFO(path.string());
        CHECK(rows_of("deposit") == count(document, "Deposit"));
        CHECK(rows_of("ois") == count(document, "OIS"));
        CHECK(rows_of("ibor_index") == count(document, "IborIndex"));
        CHECK(rows_of("zero_inflation_index") == count(document, "ZeroInflationIndex"));
        CHECK(rows_of("tenor_basis_two_swap") == count(document, "TenorBasisTwoSwap"));

        // The four document elements that are a central row and its parts. The
        // central convention family holds the central row of each.
        CHECK(rows_of("convention") ==
              count(document, "TenorBasisSwap") + count(document, "CrossCurrencyFixFloat") +
                  count(document, "CrossCurrencyBasis") + count(document, "CommodityFuture"));
        CHECK(rows_of("commodity_future_contract_terms") == count(document, "CommodityFuture"));
        CHECK(rows_of("commodity_future_expiry_anchor") <= count(document, "CommodityFuture"));
        CHECK(rows_of("commodity_future_option_expiry") <= count(document, "CommodityFuture"));
        CHECK(rows_of("commodity_future_off_peak_index") <= count(document, "CommodityFuture"));
        CHECK(rows_of("commodity_future_averaging_terms") <= count(document, "CommodityFuture"));
        CHECK(rows_of("cross_currency_basis_swap_terms") == count(document, "CrossCurrencyBasis"));
        CHECK(rows_of("cross_currency_basis_flat_leg") == count(document, "CrossCurrencyBasis"));
        CHECK(rows_of("cross_currency_basis_spread_leg") == count(document, "CrossCurrencyBasis"));
        CHECK(rows_of("cross_currency_fix_float_swap_terms") ==
              count(document, "CrossCurrencyFixFloat"));
        CHECK(rows_of("cross_currency_fix_float_fixed_leg") ==
              count(document, "CrossCurrencyFixFloat"));
        CHECK(rows_of("cross_currency_fix_float_float_leg") ==
              count(document, "CrossCurrencyFixFloat"));

        // Every other family packs one row per element, so the rows outside
        // the central, part and calendar member families equal all the other
        // elements. A member family holds one row per calendar of a joint one.
        const std::size_t elements =
            count(document, "AverageOIS") + count(document, "BMABasisSwap") +
            count(document, "BondYield") + count(document, "CDS") +
            count(document, "CmsSpreadOption") + count(document, "CommodityForward") +
            count(document, "Deposit") + count(document, "FRA") + count(document, "Future") +
            count(document, "FxOption") + count(document, "IborIndex") +
            count(document, "InflationSwap") + count(document, "IntradayPowerLoad") +
            count(document, "OIS") + count(document, "OvernightIndex") + count(document, "Swap") +
            count(document, "SwapIndex") + count(document, "TenorBasisTwoSwap") +
            count(document, "Zero") + count(document, "ZeroInflationIndex");
        const std::size_t outside_central_and_parts =
            package.bundle.rows.size() - rows_of("convention") -
            rows_of("tenor_basis_swap_pay_receive") - rows_of("tenor_basis_swap_long_short") -
            rows_of("cross_currency_fix_float_swap_terms") -
            rows_of("cross_currency_fix_float_fixed_leg") -
            rows_of("cross_currency_fix_float_float_leg") -
            rows_of("cross_currency_basis_swap_terms") - rows_of("cross_currency_basis_flat_leg") -
            rows_of("cross_currency_basis_spread_leg") -
            rows_of("commodity_future_contract_terms") - rows_of("commodity_future_expiry_anchor") -
            rows_of("commodity_future_option_expiry") - rows_of("commodity_future_off_peak_index") -
            rows_of("commodity_future_averaging_terms") - rows_of("swap_fixed_calendar") -
            rows_of("ibor_index_fixing_calendar") - rows_of("cross_currency_basis_calendar") -
            rows_of("cross_currency_fix_float_calendar");
        CHECK(outside_central_and_parts == elements);
        ++checked;
    }

    CHECK(checked == 72);
}

TEST_CASE("the_package_keeps_the_fx_convention_out_of_the_bundle", "[ore][conventions][package]") {
    int files_with_fx = 0;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        const auto original = load(path);
        const auto document = crossing_conventions(original);
        if (count(document, "FX") == 0)
            continue;

        ++files_with_fx;
        const auto package = split_conventions(original, ores::testing::seeded_calendar_names());

        INFO(path.string());
        CHECK(package.fx.size() == count(document, "FX"));
        for (const auto& row : package.bundle.rows)
            CHECK(row.family != "fx");

        // An FX convention is a projection of the pair, its convention and its
        // calendars, so it comes back unchanged and was never stored.
        const auto joined = join_conventions(package, ores::testing::seeded_calendar_names());
        REQUIRE(count(joined, "FX") == count(document, "FX"));
        const auto before = root_of(document).children("FX");
        const auto after = root_of(joined).children("FX");
        for (std::size_t i = 0; i < before.size(); ++i) {
            CHECK(after[i].spelling("SourceCurrency") == before[i].spelling("SourceCurrency"));
            CHECK(after[i].spelling("TargetCurrency") == before[i].spelling("TargetCurrency"));
        }
    }

    CHECK(files_with_fx > 0);
}

TEST_CASE("a_payload_no_family_can_decode_is_refused", "[ore][conventions][package]") {
    conventions_package package;
    package.bundle.rows.push_back({"zero", 0, "not a payload"});

    CHECK_THROWS_AS(join_conventions(package, ores::testing::seeded_calendar_names()),
                    std::runtime_error);
}

TEST_CASE("a_payload_from_a_family_no_element_carries_is_refused", "[ore][conventions][package]") {
    conventions_package package;
    package.bundle.rows.push_back({"no_such_family", 0, "{}"});

    CHECK_THROWS_AS(join_conventions(package, ores::testing::seeded_calendar_names()),
                    std::runtime_error);
}

// The one table a bundle reads for the shared family holds every kind, so a
// read hands the join rows that have no document element. Writing one as a
// tenor basis swap would put a leg-less element in the export.
TEST_CASE("a_central_row_of_another_kind_is_not_written_as_a_tenor_basis_swap",
          "[ore][conventions][package]") {
    ores::refdata::domain::convention c;
    c.identity.kind_code = "SWAP";
    c.payload.name = "not a tenor basis swap";

    conventions_package package;
    package.bundle.rows.push_back({"convention", 0, ores::utility::codec::json::write(c)});

    CHECK(count(join_conventions(package, ores::testing::seeded_calendar_names()),
                "TenorBasisSwap") == 0);
}

TEST_CASE("the_import_leaves_out_exactly_the_conventions_naming_an_unknown_calendar",
          "[long_running][ore][conventions][package]") {
    const auto& names = ores::testing::seeded_calendar_names();
    int walked = 0;
    int with_refusals = 0;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        const auto original = load(path);
        if (!conventions_mapper::unmodelled(original).empty())
            continue;

        ++walked;
        const auto crossing = crossing_conventions(original);
        if (conventions_mapper::write(crossing) != conventions_mapper::write(original))
            ++with_refusals;

        const auto exported = conventions_mapper::read(
            conventions_mapper::write(join_conventions(split_conventions(original, names), names)),
            path.string());
        INFO(path.string());
        CHECK(conventions_difference(crossing, exported, path.string(), names) == "");
    }

    CHECK(walked > 0);
    // The corpus names calendars ORE itself builds no calendar for, such as
    // AMD, so some files must exercise the refusal.
    CHECK(with_refusals > 0);
}

TEST_CASE("every_family_the_package_names_is_one_the_registry_names",
          "[ore][conventions][package]") {
    std::set<std::string> seen;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        const auto package = split_conventions(load(path), ores::testing::seeded_calendar_names());
        for (const auto& row : package.bundle.rows) {
            INFO(path.string() << " " << row.family);
            CHECK(std::ranges::any_of(
                ores::refdata::domain::convention_families,
                [&row](const auto& family) { return family.key == row.family; }));
            seen.insert(row.family);
        }
    }

    std::set<std::string> registry;
    for (const auto& family : ores::refdata::domain::convention_families)
        registry.insert(std::string(family.key));

    // The corpus is what the equivalence test compares, so a family it never
    // exercises is a family the package has never been shown to carry.
    CHECK(seen == registry);
}

// The central convention family holds only the tenor basis swap rows, because
// every other kind packs into a family of its own. The difference therefore
// still sees a changed deposit, which is what these two cases pin.
TEST_CASE("the_difference_of_a_document_with_itself_is_empty",
          "[long_running][ore][conventions][package]") {
    int walked = 0;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        const auto document = load(path);
        if (!conventions_mapper::unmodelled(document).empty())
            continue;

        ++walked;
        INFO(path.string());
        CHECK(conventions_difference(
                  document, document, path.string(), ores::testing::seeded_calendar_names())
                  .empty());
    }

    CHECK(walked > 0);
}

TEST_CASE("the_difference_reports_a_changed_non_tenor_convention", "[ore][conventions][package]") {
    int changed = 0;

    for (const auto& path : ores::ore::xml::files_of_kind("conventions", corpus_root())) {
        auto document = load(path);
        if (count(document, "Deposit") == 0 || !conventions_mapper::unmodelled(document).empty())
            continue;

        auto edited = document;
        edited.deposit.front().id += "-CHANGED";

        ++changed;
        INFO(path.string());
        CHECK_FALSE(conventions_difference(
                        document, edited, path.string(), ores::testing::seeded_calendar_names())
                        .empty());
    }

    CHECK(changed > 0);
}

TEST_CASE("an_export_refusal_of_a_family_with_no_parts_names_the_convention",
          "[ore][conventions][package]") {
    ores::refdata::domain::deposit_convention refused;
    refused.id = "EUR-DEPOSIT-REFUSED";
    refused.calendar = std::string("France");

    conventions_package package;
    package.bundle.rows.push_back({"deposit", 0, ores::utility::codec::json::write(refused)});

    const captured_log log;
    const auto document = join_conventions(package, fixture_calendar_names());

    CHECK(count(document, "Deposit") == 0);
    CHECK(log.text().find("Left the deposit convention EUR-DEPOSIT-REFUSED out of the "
                          "conventions export: ") != std::string::npos);
}
