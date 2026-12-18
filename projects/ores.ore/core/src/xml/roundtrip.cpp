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
#include "ores.ore.core/xml/roundtrip.hpp"
#include "ores.logging/logger.hpp"
#include "ores.ore.core/domain/credit_simulation_projection.hpp"
#include "ores.ore.core/domain/portfolio_projection.hpp"
#include "ores.ore.core/domain/pricing_engine_projection.hpp"
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.ore.core/xml/importer.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.trading.api/domain/instrument_batch_mapper.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include <boost/uuid/random_generator.hpp>
#include <chrono>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <variant>

namespace ores::ore::xml {

using namespace ores::logging;

namespace {

constexpr std::string_view logger_name = "ores.ore.xml.roundtrip";

auto& lg() {
    using namespace ores::logging;
    static auto instance = make_logger(logger_name);
    return instance;
}

using clock_type = std::chrono::steady_clock;
using millis = std::chrono::milliseconds;

/**
 * @brief Imports one document and exports it back.
 *
 * The only place in the component that calls both the importer and the
 * exporter. It throws when either half fails, so the caller decides what a
 * failure means rather than reading it out of a shared counter.
 */
std::string convert(const std::filesystem::path& file,
                    document_kind kind,
                    const domain::calendar_names& calendars,
                    roundtrip_summary& summary) {
    switch (kind) {
        case document_kind::portfolio: {
            const auto t0 = clock_type::now();
            auto written = roundtrip_portfolio(ores::platform::filesystem::file::read_content(file),
                                               calendars,
                                               file.generic_string());
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();
            summary.trades_mapped += written.trades_mapped;
            summary.trades_passthrough += static_cast<int>(written.passthrough_types.size());
            return std::move(written.xml);
        }
        case document_kind::currency_config: {
            const auto t0 = clock_type::now();
            auto currencies = importer::import_currency_config(file);
            summary.import_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();

            const auto t1 = clock_type::now();
            auto xml = exporter::export_currency_config(currencies);
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t1).count();
            ++summary.currency_files;
            return xml;
        }
        case document_kind::calendar_adjustments: {
            const auto t0 = clock_type::now();
            auto adjustments = importer::import_calendar_adjustments(file);
            summary.import_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();

            const auto t1 = clock_type::now();
            auto xml = exporter::export_calendar_adjustments(adjustments);
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t1).count();
            ++summary.calendar_files;
            return xml;
        }
        case document_kind::pricing_engines: {
            const auto t0 = clock_type::now();
            const auto original = ores::ore::domain::pricing_engine_projection::read(
                ores::platform::filesystem::file::read_content(file));
            const auto mapped = ores::ore::domain::pricing_engine_projection::map(original);
            summary.import_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();

            const auto t1 = clock_type::now();
            auto xml = ores::ore::domain::pricing_engine_projection::write(
                ores::ore::domain::pricing_engine_projection::reverse(mapped));
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t1).count();
            ++summary.pricing_engine_files;
            return xml;
        }
        case document_kind::credit_simulation: {
            const auto t0 = clock_type::now();
            const auto original = ores::ore::domain::credit_simulation_projection::read(
                ores::platform::filesystem::file::read_content(file));
            const auto mapped = ores::ore::domain::credit_simulation_projection::map(original);
            summary.import_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();

            const auto t1 = clock_type::now();
            auto xml = ores::ore::domain::credit_simulation_projection::write(
                ores::ore::domain::credit_simulation_projection::reverse(mapped));
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t1).count();
            ++summary.credit_simulation_files;
            return xml;
        }
        case document_kind::conventions: {
            const auto t0 = clock_type::now();
            auto mc = importer::import_conventions(file, calendars);
            summary.import_ms += std::chrono::duration_cast<millis>(clock_type::now() - t0).count();

            const auto t1 = clock_type::now();
            auto xml = exporter::export_conventions(mc, calendars);
            summary.export_ms += std::chrono::duration_cast<millis>(clock_type::now() - t1).count();
            ++summary.convention_files;
            return xml;
        }
        // The table says which families the round trip converts, so a case here
        // is one it converts and this switch does not: a disagreement, not an
        // unsupported family.
        case document_kind::curve_configuration:
        case document_kind::todays_market:
        case document_kind::counterparty_information:
        case document_kind::ibor_fallback_config:
        case document_kind::netting_set_definitions:
        case document_kind::stress_testing:
        case document_kind::sensitivity_analysis:
        case document_kind::run_document:
            break;
    }
    // The coverage table decides this before the call, so reaching here means
    // the table and the conversion disagree.
    throw std::logic_error("the table states a conversion this switch does not make");
}

} // namespace

portfolio_roundtrip roundtrip_portfolio(std::string_view text,
                                        const domain::calendar_names& calendars,
                                        std::string_view origin) {
    auto items = domain::portfolio_projection::map(
        domain::portfolio_projection::read(text, origin), calendars, origin);

    portfolio_roundtrip result;
    std::vector<trading::messaging::trade_export_item> export_items;
    trading::domain::instrument_batch instruments;
    export_items.reserve(items.size());
    boost::uuids::random_generator uuid_gen;
    for (const auto& item : items) {
        // The import leaves the trade id unset; the planner mints it on the
        // import path. This round trip has no planner, so it mints one here:
        // the export joins an item to its instrument by that id, and with every
        // id nil each trade would join to the batch's first instrument.
        const auto trade_id = uuid_gen();
        auto instrument = item.instrument;
        if (!std::holds_alternative<std::monostate>(instrument))
            trading::domain::stamp_ids(instrument, trade_id);

        trading::messaging::trade_export_item export_item;
        export_item.anchor = item.anchor;
        export_item.anchor.id = trade_id;
        export_item.ore_id = item.ore_id;
        export_item.envelope = item.envelope;
        trading::domain::append_instrument(instruments, instrument);
        // A component is written inside its composite, so only the trades the
        // document states at its top level are counted.
        if (!item.membership) {
            if (std::holds_alternative<std::monostate>(instrument))
                result.passthrough_types.push_back(item.anchor.trade_type);
            else
                ++result.trades_mapped;
        }
        export_items.push_back(std::move(export_item));
    }

    // A composite's components are trades of their own, joined to the
    // composite by a structure. The import builds it from each component's
    // membership; this round trip has no import, so it builds it here.
    std::unordered_map<std::string, std::size_t> position_of;
    for (std::size_t i = 0; i < items.size(); ++i)
        if (!items[i].membership)
            position_of.emplace(items[i].ore_id, i);
    std::unordered_map<std::string, boost::uuids::uuid> structure_of;
    const auto join = [&](std::size_t i,
                          const std::string& role,
                          int sequence_number,
                          const boost::uuids::uuid& structure_id,
                          const std::optional<std::string>& label) {
        trading::domain::structure_member member;
        member.trade_id = export_items[i].anchor.id;
        member.structure_id = structure_id;
        member.role = role;
        member.sequence_number = sequence_number;
        member.member_label = label;
        instruments.structure_members.push_back(std::move(member));
    };
    for (std::size_t i = 0; i < items.size(); ++i) {
        const auto& membership = items[i].membership;
        if (!membership)
            continue;
        const auto parent = position_of.find(membership->parent_ore_id);
        if (parent == position_of.end())
            continue;
        const auto joined =
            domain::portfolio_projection::structure_of(items[parent->second].anchor.trade_type);
        if (!joined)
            continue;
        auto [structure, created] = structure_of.try_emplace(membership->parent_ore_id);
        if (created) {
            structure->second = uuid_gen();
            join(parent->second,
                 std::string(joined->parent_role),
                 1,
                 structure->second,
                 std::nullopt);
        }
        join(
            i, membership->role, membership->sequence_number, structure->second, membership->label);
    }

    result.xml = exporter::export_portfolio(export_items, instruments, calendars);
    return result;
}

roundtrip_summary roundtrip(const std::filesystem::path& input_dir,
                            const std::filesystem::path& output_dir,
                            const domain::calendar_names& calendars) {
    ORES_LOG_SEV(lg(), debug) << "Starting roundtrip. Input: " << input_dir
                              << " Output: " << output_dir;

    roundtrip_summary summary;
    const auto wall_start = clock_type::now();

    for (const auto& entry : std::filesystem::recursive_directory_iterator(input_dir)) {
        if (!entry.is_regular_file())
            continue;
        if (entry.path().extension() != ".xml")
            continue;

        ++summary.total_xml_files;
        const auto& file = entry.path();
        std::string relative;
        try {
            relative = std::filesystem::relative(file, input_dir).string();
            const auto kind = detect_document_kind(file);
            if (!kind) {
                ORES_LOG_SEV(lg(), debug) << "Unsupported document, not written: " << relative;
                ++summary.unsupported;
                continue;
            }

            if (!family_of(*kind).roundtrip) {
                ORES_LOG_SEV(lg(), debug)
                    << "Classified document, nothing converts it: " << relative;
                ++summary.unsupported;
                continue;
            }

            const auto xml = convert(file, *kind, calendars, summary);

            const auto out_path = output_dir / relative;
            std::filesystem::create_directories(out_path.parent_path());
            platform::filesystem::file::write_content(out_path, xml);
            ++summary.output_files_written;
            ORES_LOG_SEV(lg(), trace) << "Written: " << out_path;
        } catch (const std::exception& e) {
            ++summary.failed;
            const auto where = relative.empty() ? file.string() : relative;
            summary.failures.push_back(where + ": " + e.what());
            ORES_LOG_SEV(lg(), warn) << "Failed: " << where << ": " << e.what();
        }
    }

    summary.total_ms = std::chrono::duration_cast<millis>(clock_type::now() - wall_start).count();

    ORES_LOG_SEV(lg(), debug) << "Roundtrip complete." << " Total: " << summary.total_xml_files
                              << " Unsupported: " << summary.unsupported
                              << " Failed: " << summary.failed
                              << " Written: " << summary.output_files_written
                              << " Mapped: " << summary.trades_mapped
                              << " Passthrough: " << summary.trades_passthrough
                              << " Currencies: " << summary.currency_files
                              << " Calendars: " << summary.calendar_files
                              << " Conventions: " << summary.convention_files
                              << " Import ms: " << summary.import_ms
                              << " Export ms: " << summary.export_ms
                              << " Total ms: " << summary.total_ms;

    return summary;
}

}
