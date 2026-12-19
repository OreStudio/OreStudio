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
#include "ores.ore.service/messaging/report_package_handler.hpp"
#include "ores.iam.client/client/run_token_minter.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.ore.api/net/ore_storage.hpp"
#include "ores.ore.core/domain/pinned_script_library.hpp"
#include "ores.ore.core/domain/run_document_projection.hpp"
#include "ores.ore.core/log/engine_log.hpp"
#include "ores.ore.core/market/market_data_parser.hpp"
#include "ores.ore.core/xml/compute_device.hpp"
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.ore.core/xml/forwarding_curves.hpp"
#include "ores.ore.core/xml/ibor_fallbacks.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include "ores.ore.core/xml/sensitivity_documents.hpp"
#include "ores.ore.service/messaging/nats_call.hpp"
#include "ores.ore.service/messaging/run_configuration_operations.hpp"
#include "ores.reporting.api/domain/run_device.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.storage.api/net/object_keys.hpp"
#include "ores.storage.api/net/storage_paths.hpp"
#include "ores.storage.core/net/storage_transfer.hpp"
#include "ores.trading.api/messaging/script_library_operation_protocol.hpp"
#include "ores.trading.api/messaging/trade_operations_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <array>
#include <filesystem>
#include <format>
#include <fstream>
#include <span>
#include <string_view>

namespace ores::ore::service::messaging {

using namespace ores::logging;
using namespace ores::service::messaging;
using namespace ores::reporting::messaging;

namespace {

constexpr std::string_view platform_bucket = ores::storage::api::object_keys::ores_bucket;

/// The file the run's script library is written to when its document names none.
constexpr std::string_view script_library_file = "scriptlibrary.xml";

/// The trades a package left out, as the canonical log CSV the run reads.
std::string refusal_log(const std::vector<ores::ore::domain::refused_trade>& refused) {
    std::vector<ores::ore::log::engine_log_event> events;
    for (const auto& trade : refused) {
        ores::ore::log::engine_log_event event;
        event.ordinal = events.size() + 1;
        event.severity = "error";
        event.scope = "Trade";
        event.message = std::format(
            "The trade was left out of the run, because its {} XML cannot be written: {}",
            trade.trade_type.empty() ? std::string("ORE") : trade.trade_type,
            trade.message);
        event.message_stated = true;
        event.subject = "trade";
        event.subject_id = trade.trade_id;
        event.filename = std::string(ores::ore::net::ore_storage::package_name);
        events.push_back(std::move(event));
    }
    return ores::ore::log::canonical_log_csv(events);
}

std::string tarball_storage_key(const std::string& instance_id) {
    return ores::ore::net::ore_storage::package_key(instance_id);
}

} // namespace

report_package_handler::report_package_handler(ores::nats::service::client& nats,
                                               const ores::database::context& ctx,
                                               std::string http_base_url,
                                               ores::nats::service::nats_client service_nats)
    : nats_(nats)
    , ctx_(ctx)
    , http_base_url_(http_base_url)
    , service_nats_(service_nats)
    , run_tokens_(ores::iam::client::make_run_token_minter(service_nats_)) {}

void report_package_handler::prepare_package(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();

    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        std::move(delivery).reject();
        return;
    }

    const std::string_view sv(reinterpret_cast<const char*>(msg.data.data()), msg.data.size());
    auto parsed = ores::utility::codec::json::try_read<prepare_ore_package_request>(sv);
    if (!parsed) {
        wf->fail("Failed to decode prepare_ore_package_request");
        std::move(delivery).commit();
        return;
    }
    const auto& req = *parsed;

    ORES_LOG_SEV(lg(), info) << "prepare_ore_package starting | instance="
                             << req.report_instance_id;

    try {
        if (req.definition_id.empty()) {
            wf->fail("prepare_ore_package: definition_id is missing");
            std::move(delivery).commit();
            return;
        }
        if (req.trades_storage_key.empty()) {
            wf->fail("prepare_ore_package: trades_storage_key is missing");
            std::move(delivery).commit();
            return;
        }
        if (req.market_data_storage_key.empty()) {
            wf->fail("prepare_ore_package: market_data_storage_key is missing");
            std::move(delivery).commit();
            return;
        }

        ores::service::service::cache::run_token_step_scope step_tokens(run_tokens_,
                                                                        req.report_instance_id);
        const ores::service::service::cache::run_token_key key{.grant_id = req.run_grant_id,
                                                               .run_id = req.report_instance_id};
        const auto run_token = run_tokens_.token_for(key, req.tenant_id);
        if (run_token.empty()) {
            wf->fail("prepare_ore_package: the run has no run token; its grant is missing or "
                     "IAM refused the exchange");
            std::move(delivery).commit();
            return;
        }

        ores::storage::net::storage_transfer transfer(http_base_url_, run_token);

        // ── Create a staging directory ────────────────────────────────
        const auto stage_dir = std::filesystem::temp_directory_path() /
                               boost::uuids::to_string(boost::uuids::random_generator()());
        std::filesystem::create_directories(stage_dir);

        // ── The run's own data ────────────────────────────────────────
        // The engine reaches the run's market data through a file its run
        // document names, so the gathered body goes where that name points and
        // not under a name of the packaging step's own. The run document comes
        // from its owner through the owner's operation, carrying the run token.
        auto owners = service_nats_.with_delegation(run_token);
        auto exported = ores::ore::service::messaging::export_run(owners, req.definition_id);
        auto run_input = std::move(exported.files);
        const auto places = ores::ore::xml::declared_data_files(run_input);

        ORES_LOG_SEV(lg(), debug) << "Downloading market data: " << req.market_data_storage_key;
        const auto market_data =
            transfer.download_blob(std::string(platform_bucket), req.market_data_storage_key);
        if (places.market_data.empty()) {
            ORES_LOG_SEV(lg(), warn)
                << "The run document names no market data file, so the gathered market data "
                   "cannot be placed for run "
                << req.report_instance_id;
        } else {
            const auto target = stage_dir / places.market_data;
            std::filesystem::create_directories(target.parent_path());
            std::ofstream f(target, std::ios::binary | std::ios::trunc);
            f.write(market_data.data(), static_cast<std::streamsize>(market_data.size()));
        }

        // A run document asks for a date, and the engine can only price a date
        // the gathered market data carries. When the data carries no line for
        // the requested date, the run prices at the last date it does carry,
        // and says so, rather than letting the engine refuse every analytic.
        const auto document = std::ranges::find_if(run_input, [](const auto& entry) {
            return entry.first.ends_with(std::string(ores::ore::xml::run_document_file));
        });
        const auto requested_date =
            document != run_input.end() ?
                ores::ore::domain::run_document_projection::as_of_date(document->second)
                    .value_or("") :
                std::string{};
        const auto market_date = ores::ore::market::latest_market_data_date(
            std::string_view{market_data.data(), market_data.size()});
        // The date the package prices at, which is the run's own when the data
        // carries it, and what the run records on itself below.
        auto priced_date = requested_date;
        if (market_date && !requested_date.empty() && *market_date < requested_date &&
            document != run_input.end()) {
            ORES_LOG_SEV(lg(), warn)
                << "The gathered market data ends on " << *market_date << " and the run asked for "
                << requested_date << ". The run prices at the data's date. Instance "
                << req.report_instance_id;
            document->second = ores::ore::domain::run_document_projection::with_as_of_date(
                document->second, *market_date);
            priced_date = *market_date;
        }

        ORES_LOG_SEV(lg(), debug) << "Downloading fixings: " << req.fixings_storage_key;
        const auto fixings =
            transfer.download_blob(std::string(platform_bucket), req.fixings_storage_key);
        if (places.fixings.empty()) {
            ORES_LOG_SEV(lg(), warn)
                << "The run document names no fixings file, so the gathered fixings cannot be "
                   "placed for run "
                << req.report_instance_id;
        } else {
            const auto target = stage_dir / places.fixings;
            std::filesystem::create_directories(target.parent_path());
            std::ofstream f(target, std::ios::binary | std::ios::trunc);
            f.write(fixings.data(), static_cast<std::streamsize>(fixings.size()));
        }

        // The gather step leaves the run's trades as the export response, which
        // the engine cannot read. The engine reads a portfolio, so the trades
        // and their instruments are rebuilt into one and written where the run
        // document names it, as the market data and the fixings above are. ORE
        // requires the name, so a run document without one has nowhere to put
        // the trades and is refused rather than packaged into a run that cannot
        // price.
        if (places.portfolio.empty()) {
            wf->fail("prepare_ore_package: the run document names no portfolio file, so the "
                     "gathered trades have nowhere to go for run " +
                     req.report_instance_id);
            std::move(delivery).commit();
            return;
        }

        ORES_LOG_SEV(lg(), debug) << "Downloading trades: " << req.trades_storage_key;
        const auto trades =
            transfer.download_blob(std::string(platform_bucket), req.trades_storage_key);

        ores::trading::messaging::export_portfolio_response rows;
        try {
            rows = ores::utility::codec::
                wire_traits<ores::trading::messaging::export_portfolio_response>::read_msgpack(
                    std::as_bytes(std::span(trades)));
        } catch (const std::exception& e) {
            wf->fail("prepare_ore_package: the gathered trades are not a readable trade "
                     "export: " +
                     std::string(e.what()));
            std::move(delivery).commit();
            return;
        }
        if (!rows.success) {
            wf->fail("prepare_ore_package: the gather step stored a failed trade export: " +
                     rows.message);
            std::move(delivery).commit();
            return;
        }

        if (!market_date) {
            std::string named;
            std::size_t shown = 0;
            for (const auto& item : rows.items) {
                if (shown == 5) {
                    named += ", and " + std::to_string(rows.items.size() - shown) + " more";
                    break;
                }
                if (!named.empty())
                    named += ", ";
                named += item.ore_id;
                ++shown;
            }
            wf->fail(
                "prepare_ore_package: the gathered market data carries no dated line, so no run "
                "can price from it. The run asked for " +
                (requested_date.empty() ? std::string("no particular date") : requested_date) +
                ", the package carries " + std::to_string(rows.items.size()) +
                " trade(s): " + named);
            std::move(delivery).commit();
            return;
        }

        // The engine reads the scripts of the run's scripted trades from the
        // library the run document names, so the library is written from the
        // versions the trades were booked on, read from trading, and never
        // taken from a copy the run's configuration carries. A trade whose
        // version the store does not hold cannot be priced as booked, so the
        // run is refused, naming it, rather than priced on another script.
        auto plan = ores::ore::domain::pin_script_library(rows.instruments);
        if (!plan.entries.empty() && document == run_input.end())
            plan.refusals.push_back("The run has no run document to name its script library in.");
        if (!plan.entries.empty() && plan.refusals.empty()) {
            ores::trading::messaging::export_script_library_request library_request;
            library_request.pins = ores::ore::domain::pins_of(plan);
            std::string library_error;
            const auto read = nats_call(owners, library_request, library_error);
            if (!read || !library_error.empty()) {
                wf->fail("prepare_ore_package: the run's scripts could not be read: " +
                         (library_error.empty() ? std::string("trading did not answer") :
                                                  library_error));
                std::move(delivery).commit();
                return;
            }
            for (const auto& pin : read->missing)
                plan.refusals.push_back(
                    std::format("The store holds no version {} of the script {} for tenant {}.",
                                pin.version,
                                pin.name,
                                boost::uuids::to_string(pin.tenant_id)));
            if (read->missing.empty()) {
                auto library_file = ores::ore::domain::run_document_projection::setup_file(
                    document->second, "scriptLibrary");
                if (!library_file) {
                    library_file = std::string(script_library_file);
                    document->second = ores::ore::domain::run_document_projection::with_setup_file(
                        document->second, "scriptLibrary", *library_file);
                }
                // The library replaces a copy of the library the configuration
                // carries, and never a file of another kind that the document
                // names by the same name.
                const auto held = run_input.find(*library_file);
                const auto taken_by_data = std::ranges::any_of(
                    std::array{places.market_data, places.fixings, places.portfolio},
                    [&](const std::string& place) {
                        return !place.empty() &&
                               std::filesystem::path(place).filename() ==
                                   std::filesystem::path(*library_file).filename();
                    });
                if (taken_by_data || (held != run_input.end() &&
                                      held->second.find("<ScriptLibrary") == std::string::npos))
                    plan.refusals.push_back(
                        std::format("The run document names {} as its script library, and "
                                    "another of the run's files has that name.",
                                    *library_file));
                else
                    run_input[*library_file] =
                        ores::ore::domain::write_pinned_script_library(plan, *read);
            }
        }
        if (!plan.refusals.empty()) {
            // The first reasons name the problem; a portfolio of many trades
            // states the rest as a count rather than a message of any length.
            constexpr std::size_t stated = 10;
            std::string reasons;
            for (std::size_t i = 0; i < plan.refusals.size() && i < stated; ++i)
                reasons += (reasons.empty() ? "" : " ") + plan.refusals[i];
            if (plan.refusals.size() > stated)
                reasons += std::format(" And {} more.", plan.refusals.size() - stated);
            wf->fail("prepare_ore_package: the run's scripted trades cannot be given the scripts "
                     "they were booked on. " +
                     reasons + " Run " + req.report_instance_id);
            std::move(delivery).commit();
            return;
        }

        // The platform publishes curves and fixings for every IBOR a trade names,
        // so the run prices them as live indices rather than on ORE's fallbacks.
        run_input = ores::ore::xml::with_ibor_fallbacks_disabled(run_input);

        // A run admitted before runs had a device keeps what its configuration states.
        if (const auto device = ores::reporting::domain::run_device_of(req.device))
            run_input = ores::ore::xml::with_compute_device(
                run_input,
                is_gpu(*device) ? ores::ore::xml::node_device : ores::ore::xml::cpu_device,
                *device == ores::reporting::domain::run_device::gpu_double);

        const auto projection =
            ores::ore::service::messaging::ore_projection_of(owners, req.definition_id);
        const auto calendars = ores::ore::service::messaging::calendar_names_of(owners);
        auto written = ores::ore::xml::exporter::export_portfolio_leaving_out(
            rows.items, rows.instruments, calendars, projection);
        const auto& portfolio = written.xml;
        {
            const auto target = stage_dir / places.portfolio;
            std::filesystem::create_directories(target.parent_path());
            std::ofstream f(target, std::ios::binary | std::ios::trunc);
            f << portfolio;
        }

        // ── Pack into a tar.gz and upload ─────────────────────────────
        // The run document and the configuration it names, laid out where the
        // engine reads them. The documents come from their owners through the
        // owners' operations, carrying the run token, so ore never reads their
        // tables.
        // A curve the party publishes is in the market data but not in the
        // configuration the run was authored with, so each one the today's market
        // names, and the overnight curve of each currency a trade holds, is added
        // to the configuration before it is laid out.
        const std::string_view published{market_data.data(), market_data.size()};
        auto configured = ores::ore::xml::name_discounting_curves(
            ores::ore::xml::name_forwarding_curves(run_input, published, portfolio),
            published,
            portfolio);
        // No configuration supplies the sensitivity documents: they are written
        // for this run, from the today's market it prices on, the trades it holds
        // and the factors its definition shifts.
        const auto& sensitivity = exported.sensitivity;
        if (!sensitivity.sensitivity_files.empty() || !sensitivity.simulation_files.empty()) {
            const auto refuse = [&](const std::string& why) {
                wf->fail("prepare_ore_package: the run's sensitivity documents cannot be "
                         "written: " +
                         why + " Run " + req.report_instance_id);
                std::move(delivery).commit();
            };
            const auto market = configured.find(sensitivity.todays_market_file);
            if (market == configured.end()) {
                refuse("the run document names no today's market.");
                return;
            }
            ores::ore::xml::sensitivity_documents documents;
            try {
                const auto targets = ores::ore::xml::parse_sensitivity_targets(sensitivity.targets);
                if (targets.families.empty()) {
                    refuse("the report definition states no market factor to shift: set its "
                           "sensitivity_targets, such as FxSpots or DiscountCurves,IndexCurves.");
                    return;
                }
                documents =
                    ores::ore::xml::write_sensitivity_documents(market->second,
                                                                portfolio,
                                                                sensitivity.market_configuration,
                                                                sensitivity.base_currency,
                                                                targets);
            } catch (const std::invalid_argument& e) {
                refuse(e.what());
                return;
            }
            for (const auto& name : sensitivity.sensitivity_files)
                configured[name] = run_input[name] = documents.sensitivity;
            for (const auto& name : sensitivity.simulation_files)
                configured[name] = run_input[name] = documents.simulation;
        }
        // ORE builds only what an analytic asks for, so a gap in the configuration
        // fails one run and passes another; it is reported here, whatever the
        // trades and the analytic.
        for (const auto& gap : ores::ore::xml::configuration_gaps(configured)) {
            ORES_LOG_SEV(lg(), warn)
                << "Market configuration gap | instance=" << req.report_instance_id
                << " object=" << gap.object << " missing=" << gap.missing;
        }
        const auto input = ores::ore::xml::archive_layout(configured);
        for (const auto& [path, content] : input) {
            const auto target = stage_dir / path;
            std::filesystem::create_directories(target.parent_path());
            std::ofstream f(target, std::ios::binary | std::ios::trunc);
            f << content;
        }

        // The engine stops at the first input it cannot open, before it reads a
        // trade, so a package that lacks a file its own run document names is a
        // package that cannot run. It is refused here, naming the files, rather
        // than shipped for the engine to stop on: a run that failed this way
        // states an exit code and nothing else.
        // What the staged directory holds, by the bare name the document uses: the
        // files the export carried, and the run's own data, which the gather step
        // supplies and this step places.
        auto held = run_input;
        for (const auto& place : {places.market_data, places.fixings, places.portfolio})
            if (!place.empty())
                held[std::filesystem::path(place).filename().string()] = std::string{};
        const auto missing = ores::ore::xml::missing_named_files(
            held, ores::ore::service::messaging::file_roles_of(owners));
        if (!missing.empty()) {
            wf->fail("prepare_ore_package: the package does not hold the files its run document "
                     "names: " +
                     ores::ore::xml::describe_missing(missing) + ", for run " +
                     req.report_instance_id);
            return;
        }

        const auto tarball_key = tarball_storage_key(req.report_instance_id);
        transfer.pack_and_upload(stage_dir, std::string(platform_bucket), tarball_key);

        // A trade the package left out is the run's error about that trade. The
        // run records its errors from the canonical log, so the reasons are
        // stored in that shape where the run reads them after the engine's.
        if (!written.refused.empty()) {
            const auto log = refusal_log(written.refused);
            transfer.upload_blob(
                std::string(platform_bucket),
                ores::ore::net::ore_storage::package_log_key(req.report_instance_id),
                std::span(log.data(), log.size()));
        }

        // ── Clean up staging directory ────────────────────────────────
        std::filesystem::remove_all(stage_dir);

        // The run records on itself the date it prices at, and why it moved
        // when it did. The packaging step is the only place that knows both
        // dates, so it states them here, once the package is written, and it
        // speaks through the run token the rest of the step already carries.
        // A run document that names no date leaves the record unset: there is
        // no date to state.
        if (!priced_date.empty()) {
            record_run_pricing_request pricing;
            pricing.report_instance_id = boost::uuids::string_generator()(req.report_instance_id);
            pricing.priced_at = priced_date;
            if (priced_date != requested_date) {
                pricing.price_note = "The run asked for " + requested_date +
                                     " and the gathered market data ends at " + priced_date +
                                     ", so the run priced at the data's date.";
            }
            std::string pricing_error;
            if (const auto priced = nats_call(owners, pricing, pricing_error);
                !priced || !pricing_error.empty()) {
                // The package is written and the run can price from it, so a
                // record that did not land is reported and does not undo the
                // step. The run page then says nothing about the date rather
                // than saying something false.
                ORES_LOG_SEV(lg(), warn)
                    << "The run did not record the date it priced at: "
                    << (pricing_error.empty() ? "the service did not answer" : pricing_error)
                    << " Instance " << req.report_instance_id;
            }
        }

        // The downstream compute step hands this URI to a worker, which fetches
        // it over the storage HTTP interface, so it has to be a path and not
        // the bucket-and-key the store speaks. The compute dispatcher builds the
        // package and output URIs the same way.
        const auto tarball_uri =
            ores::storage::net::storage_paths::make_object_path(platform_bucket, tarball_key);

        prepare_ore_package_result result;
        result.success = true;
        result.tarball_uris = {tarball_uri};
        result.message = std::format(
            "Packaged {} input files, {} trades as {} portfolio bytes + {} market data bytes "
            "into {}",
            input.size(),
            rows.items.size(),
            portfolio.size(),
            market_data.size(),
            tarball_key);

        ORES_LOG_SEV(lg(), info) << "prepare_ore_package complete | instance="
                                 << req.report_instance_id << " tarball=" << tarball_key;

        wf->complete(ores::utility::codec::json::write(result));
        std::move(delivery).commit();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "prepare_ore_package failed: " << e.what();
        wf->fail(e.what());
        std::move(delivery).commit();
    }
}

}
