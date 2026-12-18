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
#include "ores.ore.service/messaging/run_configuration_operations.hpp"
#include "ores.analytics.api/messaging/configuration_document_protocol.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/curve_series.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include "ores.ore.core/domain/conventions_package.hpp"
#include "ores.ore.core/domain/curve_configuration_projection.hpp"
#include "ores.ore.core/domain/pricing_engine_projection.hpp"
#include "ores.ore.core/domain/run_document_projection.hpp"
#include "ores.ore.core/domain/todays_market_projection.hpp"
#include "ores.ore.core/xml/exporter.hpp"
#include "ores.ore.core/xml/forwarding_curves.hpp"
#include "ores.ore.core/xml/run_document_files.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include "ores.ore.service/messaging/family_row_party.hpp"
#include "ores.ore.service/messaging/nats_call.hpp"
#include "ores.refdata.api/domain/convention_family_registry.hpp"
#include "ores.refdata.api/messaging/bundle_import_operations_protocol.hpp"
#include "ores.refdata.api/messaging/calendar_name_protocol.hpp"
#include "ores.refdata.api/messaging/calendar_protocol.hpp"
#include "ores.refdata.api/messaging/configuration_document_protocol.hpp"
#include "ores.refdata.api/messaging/currency_pair_convention_calendar_protocol.hpp"
#include "ores.refdata.api/messaging/currency_pair_convention_protocol.hpp"
#include "ores.refdata.api/messaging/currency_pair_protocol.hpp"
#include "ores.refdata.api/messaging/currency_protocol.hpp"
#include "ores.refdata.api/messaging/fx_option_convention_protocol.hpp"
#include "ores.reporting.api/messaging/file_type_protocol.hpp"
#include "ores.reporting.api/messaging/run_document_protocol.hpp"
#include "ores.utility/codec/json_document.hpp"
#include "ores.utility/codec/json_document_wire.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <format>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <type_traits>
#include <unordered_map>
#include <utility>
#include <vector>

namespace ores::ore::service::messaging {

namespace an = ores::analytics::messaging;
namespace rd = ores::refdata::messaging;
namespace rp = ores::reporting::messaging;
using ores::nats::service::nats_client;
using ores::ore::messaging::run_configuration_import_execute_result;
using ores::ore::messaging::saved_document;

namespace {

inline std::string_view run_configuration_operations_logger_name =
    "ores.ore.service.messaging.run_configuration_operations";

auto& run_configuration_operations_lg() {
    using namespace ores::logging;
    static auto instance = make_logger(run_configuration_operations_logger_name);
    return instance;
}

constexpr std::string_view run_document_file = "ore.xml";

/**
 * @brief A configuration document a run can name, as the codec declares it.
 *
 * The parameter is not written here. It comes from the codec's table of ORE
 * input files, because which Setup parameter names a file is a fact of ORE.
 */
using document_kind = ores::ore::xml::configuration_document;

std::optional<std::string> file_of(const rp::run_document& document, std::string_view parameter) {
    for (const auto& f : document.files)
        if (f.parameter == parameter)
            return f.name;
    return std::nullopt;
}

// The run settings and the engine settings are no input file: the run document is
// built from them.
constexpr std::string_view run_settings_type = "risk_report_config";
constexpr std::string_view engine_settings_type = "engine_settings";

const document_kind* find_kind(std::string_view code) {
    for (const auto& k : ores::ore::xml::configuration_documents)
        if (k.configuration_type == code)
            return &k;
    return nullptr;
}

// Sends a request and returns its response, or throws with the owner's reason.
template <typename Req>
typename Req::response_type run_configuration_operations_call(nats_client& owners, const Req& req) {
    std::string error;
    auto resp = nats_call(owners, req, error);
    if (!resp || !error.empty())
        throw std::runtime_error(error.empty() ? "no response" : error);
    return *resp;
}

// Sends a request the registry names at runtime and returns the decoded
// response. The families differ only in their subject and their value type, so
// the wire carries the request as a document the codec knows how to encode.
ores::utility::codec::json_document
call_subject(nats_client& owners,
             std::string_view subject,
             const ores::utility::codec::json_document& request) {
    const auto& codec = ores::nats::default_wire_codec();
    const auto msg = owners.authenticated_request(subject, codec.encode(request));
    const auto error = msg.headers.find("X-Error");
    if (error != msg.headers.end())
        throw std::runtime_error(std::format("Service error on {}: {}", subject, error->second));
    auto decoded = codec.decode<ores::utility::codec::json_document>(msg.data);
    if (!decoded)
        throw std::runtime_error(
            std::format("Failed to parse response from {}: {}", subject, decoded.error().what()));
    return std::move(*decoded);
}

// The list request every family's protocol reads: one page, no filter, the
// default order.
ores::utility::codec::json_document family_list_request(std::uint64_t offset, std::uint64_t limit) {
    auto request = ores::utility::codec::json_document::make_object();
    auto root = request.root();
    root.set("offset", static_cast<std::int64_t>(offset));
    root.set("limit", static_cast<std::int64_t>(limit));
    auto order = root.add_object("order");
    order.set("field", "");
    order.set("descending", false);
    // The services read a list request strictly, so a member they require is
    // stated even when it holds no value.
    root.set_null("filter");
    root.set_null("as_of");
    return request;
}

// One family's rows as JSON, paged, narrowed to the run's party when the
// family's table carries a party. World families are the tenant's, so every row
// stays. A row is written while its page lives: a json_value is a view into the
// page's document, so it must not be returned.
std::vector<std::string> read_family(nats_client& owners,
                                     const ores::refdata::domain::convention_family_entry& family,
                                     const std::string& party_id) {
    const auto subject = std::string(family.subject_stem) + ".list";
    constexpr std::uint64_t page_size = 1000;
    std::vector<std::string> rows;
    for (std::uint64_t offset = 0;; offset += page_size) {
        const auto response = call_subject(owners, subject, family_list_request(offset, page_size));
        const auto object = response.root();
        if (!object.is_object())
            throw std::runtime_error(
                std::format("The response from {} is not an object.", subject));
        // The protocol names the rows after its own type, so the first array
        // the response states is the page.
        auto array = ores::utility::codec::json_value{};
        for (const auto& [name, member] : object.members()) {
            if (member.is_array()) {
                array = member;
                break;
            }
        }
        if (!array.exists())
            break;
        for (const auto& row : array.elements())
            if (!family.party_scoped || party_of_family_row(row) == party_id)
                rows.push_back(row.write());
        if (array.size() < page_size)
            break;
    }
    return rows;
}

// Stages one message per row, because a stage carries one family value.
void stage_conventions(nats_client& owners,
                       const boost::uuids::uuid& import_id,
                       const domain::conventions_package& package) {
    for (const auto& row : package.bundle.rows) {
        const auto staged = run_configuration_operations_call(
            owners,
            rd::stage_bundle_family_request{.import_id = import_id,
                                            .family = row.family,
                                            .sequence = row.sequence,
                                            .payload = row.payload});
        if (!staged.success)
            throw std::runtime_error(staged.message);
    }
}

// Begins an import, stages every family, then commits them in one transaction.
rd::commit_bundle_import_response save_conventions(nats_client& owners,
                                                   const domain::conventions_package& package) {
    const auto import_id = boost::uuids::random_generator()();
    const auto begun =
        run_configuration_operations_call(owners, rd::begin_bundle_import_request{.id = import_id});
    if (!begun.success)
        throw std::runtime_error(begun.message);
    stage_conventions(owners, import_id, package);
    auto committed = run_configuration_operations_call(
        owners, rd::commit_bundle_import_request{.import_id = import_id});
    if (!committed.success)
        throw std::runtime_error(committed.message);
    return committed;
}

// Every row of one list, page by page. The services read a list request strictly,
// so the members they require are stated even when they hold no value.
template <typename Request, typename RowsOf>
auto read_all(nats_client& owners, const Request& first, RowsOf rows_of) {
    using Rows =
        std::decay_t<decltype(rows_of(std::declval<const typename Request::response_type&>()))>;
    constexpr std::uint32_t page_size = 1000;
    Rows out;
    for (std::uint32_t offset = 0;; offset += page_size) {
        auto request = first;
        request.offset = offset;
        request.limit = page_size;
        const auto response = run_configuration_operations_call(owners, request);
        auto page = rows_of(response);
        out.insert(
            out.end(), std::make_move_iterator(page.begin()), std::make_move_iterator(page.end()));
        if (page.size() < page_size)
            break;
    }
    return out;
}

/**
 * @brief The FX conventions the party sees, built from the rows refdata holds.
 *
 * An FX convention is a projection rather than a store: a currency pair, that
 * pair's convention and the calendars the pair advances on are the same three
 * facts the document states as one element, and refdata holds them for every
 * pair. The name of each convention is the one an FX option convention of the
 * document resolves it by, because ORE finds a convention by name.
 */
std::vector<rd::fx_convention> fx_conventions_of(nats_client& owners) {
    namespace rdomain = ores::refdata::domain;
    const auto pairs = read_all(owners,
                                rd::list_currency_pairs_request{},
                                [](const rd::list_currency_pairs_response& r) { return r.pairs; });
    const auto conventions = read_all(
        owners,
        rd::list_currency_pair_conventions_request{},
        [](const rd::list_currency_pair_conventions_response& r) { return r.conventions; });
    const auto calendars =
        read_all(owners,
                 rd::list_currency_pair_convention_calendars_request{},
                 [](const rd::list_currency_pair_convention_calendars_response& r) {
                     return r.currency_pair_convention_calendars;
                 });
    const auto currencies =
        read_all(owners, rd::list_currencies_request{}, [](const rd::list_currencies_response& r) {
            return r.currencies;
        });
    const auto options = read_all(
        owners,
        rd::list_fx_option_conventions_request{},
        [](const rd::list_fx_option_conventions_response& r) { return r.fx_option_conventions; });

    std::unordered_map<std::string, const rdomain::currency_pair_convention*> convention_of_pair;
    for (const auto& c : conventions)
        convention_of_pair[c.pair_code] = &c;
    std::unordered_map<std::string, int> spot_days_of_currency;
    for (const auto& c : currencies)
        spot_days_of_currency[c.iso_code] = c.spot_days;
    std::unordered_map<std::string, std::vector<std::string>> calendars_of_pair;
    for (const auto& c : calendars)
        calendars_of_pair[c.pair_code].push_back(c.calendar_code);

    std::vector<domain::fx_pair_source> sources;
    for (const auto& pair : pairs) {
        const auto found = convention_of_pair.find(pair.pair_code);
        if (found == convention_of_pair.end())
            continue;
        domain::fx_pair_source source;
        source.pair_code = pair.pair_code;
        source.base_currency = pair.base_currency;
        source.quote_currency = pair.quote_currency;
        source.convention = *found->second;
        source.spot_days = std::max(spot_days_of_currency[pair.base_currency],
                                    spot_days_of_currency[pair.quote_currency]);
        if (const auto held = calendars_of_pair.find(pair.pair_code);
            held != calendars_of_pair.end())
            source.advance_calendars = held->second;
        sources.push_back(std::move(source));
    }

    std::vector<std::string> references;
    for (const auto& option : options)
        if (option.fx_convention_id)
            references.push_back(*option.fx_convention_id);
    return domain::fx_conventions(sources, references);
}

// Reads one page group per family, and the payloads are the bundle. No family
// carries the whole document, and no read spans the others. The FX conventions
// have no family of their own: refdata holds them as currency pairs, so they are
// projected here rather than read as rows.
domain::conventions_package read_conventions(nats_client& owners, const std::string& party_id) {
    domain::conventions_package package;
    for (const auto& family : ores::refdata::domain::convention_families) {
        int sequence = 0;
        for (auto& row : read_family(owners, family, party_id))
            package.bundle.rows.push_back({std::string(family.key), sequence++, std::move(row)});
    }
    package.fx = fx_conventions_of(owners);
    return package;
}

}

std::vector<ores::reporting::domain::file_type> file_types_of(nats_client& owners) {
    auto types = read_all(owners,
                          rp::list_file_types_request{},
                          [](const rp::list_file_types_response& r) { return r.types; });
    if (types.empty())
        throw std::runtime_error(
            "The reporting service states no file types, so no parameter of a run document "
            "can be read as a file. Publish the file types first.");
    return types;
}

ores::ore::xml::file_roles file_roles_of(nats_client& owners) {
    return ores::ore::xml::file_roles_of(file_types_of(owners));
}

domain::calendar_names calendar_names_of(nats_client& owners) {
    const auto calendars =
        read_all(owners, rd::list_calendars_request{}, [](const rd::list_calendars_response& r) {
            return r.calendars;
        });
    const auto names =
        read_all(owners,
                 rd::list_calendar_names_request{},
                 [](const rd::list_calendar_names_response& r) { return r.calendar_names; });
    const auto named = std::ranges::count_if(
        calendars, [](const auto& c) { return c.ore_name.has_value() && !c.ore_name->empty(); });
    if (named == 0 || names.empty())
        throw std::runtime_error(std::format(
            "The reference data holds {} calendars with an ORE name and {} calendar names, so the "
            "calendars of an ORE document cannot be translated. Publish the {} first.",
            named,
            names.size(),
            named == 0 && names.empty() ? "calendars and the calendar names" :
            named == 0                  ? "calendars" :
                                          "calendar names"));
    ORES_LOG_SEV(run_configuration_operations_lg(), debug)
        << "Read the calendar name map: " << named << " of " << calendars.size()
        << " calendars carry an ORE name, and ORE accepts " << names.size() << " names.";
    return domain::calendar_names(calendars, names);
}

namespace {

/**
 * @brief The calendar name map, read the first time a document needs it.
 *
 * A run whose documents carry no calendar never reads the two lists, and never
 * refuses on a store that holds no map.
 */
class lazy_calendar_names {
public:
    explicit lazy_calendar_names(nats_client& owners)
        : owners_(owners) {}

    const domain::calendar_names& get() {
        if (!names_)
            names_.emplace(calendar_names_of(owners_));
        return *names_;
    }

private:
    nats_client& owners_;
    std::optional<domain::calendar_names> names_;
};

boost::uuids::uuid parse_id(const std::string& text) {
    return boost::uuids::string_generator()(text);
}

/**
 * @brief The configuration documents a run names, parsed and mapped.
 */
struct parsed_documents {
    std::optional<domain::conventions_package> conventions;
    std::optional<rd::curve_configuration_document> curves;
    std::optional<an::todays_market_document> market;
    std::optional<an::pricing_engines_document> engines;
};

void run_configuration_operations_parse_document(std::string_view code,
                                                 const std::string& file,
                                                 const std::string& content,
                                                 lazy_calendar_names& calendars,
                                                 parsed_documents& d) {
    using namespace ores::ore::domain;
    if (code == "conventions")
        d.conventions = split_conventions(conventions_mapper::read(content, file), calendars.get());
    else if (code == "curve_configuration")
        d.curves = curve_configuration_projection::map(
            curve_configuration_projection::read(content, file));
    else if (code == "todays_market")
        d.market = todays_market_projection::map(todays_market_projection::read(content, file));
    else if (code == "pricing_engines")
        d.engines = pricing_engine_projection::map(pricing_engine_projection::read(content, file));
}

// Hands one parsed document to the component that owns it. A document with a
// header carries the configuration's id and name, which is what the export
// finds it by.
void store_document(nats_client& owners,
                    std::string_view code,
                    parsed_documents& d,
                    const std::string& configuration_id,
                    const std::string& configuration_name,
                    run_configuration_import_execute_result& r) {
    const auto with_header = [&](auto& document) -> auto& {
        document.config.configuration_id = parse_id(configuration_id);
        document.config.name = configuration_name;
        return document;
    };
    if (code == "conventions") {
        auto committed = save_conventions(owners, *d.conventions);
        r.world_conventions_kept = std::move(committed.world_kept);
        r.fx_conventions_skipped = domain::skipped_fx_conventions(*d.conventions);
        return;
    }
    if (code == "curve_configuration")
        run_configuration_operations_call(
            owners,
            rd::save_curve_configuration_document_request{.document = with_header(*d.curves)});
    else if (code == "todays_market")
        run_configuration_operations_call(
            owners, an::save_todays_market_document_request{.document = with_header(*d.market)});
    else if (code == "pricing_engines")
        run_configuration_operations_call(
            owners, an::save_pricing_engines_document_request{.document = with_header(*d.engines)});
    r.saved_documents.push_back(saved_document{.configuration_type_code = std::string(code),
                                               .configuration_id = configuration_id});
}

}

run_configuration_import_execute_result import_run(nats_client& owners,
                                                   const std::string& report_definition_id,
                                                   const std::string& name,
                                                   const input_files& files) {
    const auto run_file = files.find(std::string(run_document_file));
    if (run_file == files.end())
        throw std::invalid_argument(
            std::format("An ORE input holds its run document as {}.", run_document_file));

    const auto run = ores::ore::domain::run_document_projection::read(
        run_file->second, std::string(run_document_file));
    auto document = ores::ore::domain::run_document_projection::map(run);

    // Everything an import can refuse, a missing file or one that does not
    // parse, is found before its first write.
    constexpr auto& kinds = ores::ore::xml::configuration_documents;
    lazy_calendar_names calendars(owners);
    parsed_documents parsed;
    for (const auto& kind : kinds) {
        const auto file = file_of(document, kind.setup_parameter);
        if (!file)
            continue;
        const auto content = files.find(*file);
        if (content == files.end())
            throw std::invalid_argument(std::format(
                "The run document names {} as its {} file, which the input does not hold.",
                *file,
                kind.configuration_type));
        run_configuration_operations_parse_document(
            kind.configuration_type, *file, content->second, calendars, parsed);
    }

    run_configuration_import_execute_result r;
    r.report_definition_id = report_definition_id;
    r.warnings = ores::ore::domain::run_document_projection::dropped_parameter_warnings(run);
    try {
        run_configuration_operations_call(
            owners,
            rp::save_run_document_request{.report_definition_id = report_definition_id,
                                          .document = document});
        r.run_document_saved = true;
        r.stored.push_back(std::string(run_document_file));
        for (const auto& kind : kinds) {
            const auto file = file_of(document, kind.setup_parameter);
            if (!file)
                continue;
            const auto configuration_name = name + "/" + *file;
            try {
                const auto bound = run_configuration_operations_call(
                    owners,
                    rp::bind_configuration_request{.report_definition_id = report_definition_id,
                                                   .configuration_type_code =
                                                       std::string(kind.configuration_type),
                                                   .name = configuration_name});
                store_document(owners,
                               kind.configuration_type,
                               parsed,
                               bound.configuration_id,
                               configuration_name,
                               r);
            } catch (const std::exception& e) {
                throw std::runtime_error(std::format("{}: {}", *file, e.what()));
            }
            r.stored.push_back(*file);
        }
    } catch (const std::exception& e) {
        try {
            undo_import(owners, report_definition_id, r.run_document_saved, r.saved_documents);
        } catch (const std::exception& u) {
            throw std::runtime_error(std::format(
                "{}; deleting what the import stored also failed: {}", e.what(), u.what()));
        }
        throw;
    }

    for (const auto& [file, unused] : files)
        if (std::ranges::find(r.stored, file) == r.stored.end())
            r.not_stored.push_back(file);
    r.success = true;
    r.message = std::format("Stored {} files.", r.stored.size());
    if (!r.warnings.empty())
        r.message += std::format(" Dropped {} Setup parameter(s) the model does not hold.",
                                 r.warnings.size());
    return r;
}

void undo_import(nats_client& owners,
                 const std::string& report_definition_id,
                 bool run_document_saved,
                 const std::vector<saved_document>& saved) {
    for (auto it = saved.rbegin(); it != saved.rend(); ++it) {
        const auto& code = it->configuration_type_code;
        const auto& id = it->configuration_id;
        if (code == "curve_configuration")
            run_configuration_operations_call(
                owners, rd::delete_curve_configuration_document_request{.configuration_id = id});
        else if (code == "todays_market")
            run_configuration_operations_call(
                owners, an::delete_todays_market_document_request{.configuration_id = id});
        else if (code == "pricing_engines")
            run_configuration_operations_call(
                owners, an::delete_pricing_engines_document_request{.configuration_id = id});
    }
    // Deleting the run document also deletes every binding and the
    // configuration row it names, including a binding whose document never
    // stored, so a failed store leaves no orphan.
    if (run_document_saved)
        run_configuration_operations_call(
            owners, rp::delete_run_document_request{.report_definition_id = report_definition_id});
}

exported_run export_run(nats_client& owners, const std::string& report_definition_id) {
    using namespace ores::ore::domain;
    const auto run = run_configuration_operations_call(
        owners, rp::get_run_document_request{.report_definition_id = report_definition_id});

    const auto document = run_document_projection::reverse(run.document);

    lazy_calendar_names calendars(owners);
    const auto types = file_types_of(owners);
    input_files files;
    files[std::string(run_document_file)] = run_document_projection::write(document);
    for (const auto& b : run.bindings) {
        if (b.configuration_type_code == run_settings_type ||
            b.configuration_type_code == engine_settings_type)
            continue;
        const auto& code = b.configuration_type_code;
        if (find_kind(code) == nullptr)
            throw std::invalid_argument(std::format(
                "The report definition binds a {} configuration, which the export cannot write.",
                code));
        // A Setup parameter or an analytic parameter may name the document, and
        // more than one may name it, so it is written under every name given.
        const auto names = ores::ore::xml::files_a_configuration_fills(run.document, types, code);
        if (names.empty())
            throw std::invalid_argument(std::format(
                "The report definition binds a {} configuration, but its run document names no "
                "file for it.",
                code));
        // The run's party owns its documents; a session that acts for no party,
        // as a workflow step's does, reads them as that party.
        const auto configuration = boost::uuids::to_string(b.configuration_id);
        std::string content;
        if (code == "conventions")
            content = conventions_mapper::write(
                join_conventions(read_conventions(owners, run.party_id), calendars.get()));
        else if (code == "curve_configuration")
            content = curve_configuration_projection::write(curve_configuration_projection::reverse(
                run_configuration_operations_call(
                    owners,
                    rd::get_curve_configuration_document_request{.configuration_id = configuration,
                                                                 .party_id = run.party_id})
                    .document));
        else if (code == "todays_market")
            content = todays_market_projection::write(todays_market_projection::reverse(
                run_configuration_operations_call(
                    owners,
                    an::get_todays_market_document_request{.configuration_id = configuration,
                                                           .party_id = run.party_id})
                    .document));
        else if (code == "pricing_engines")
            content = pricing_engine_projection::write(pricing_engine_projection::reverse(
                run_configuration_operations_call(
                    owners,
                    an::get_pricing_engines_document_request{.configuration_id = configuration,
                                                             .party_id = run.party_id})
                    .document));
        else
            throw std::logic_error(std::format(
                "The export knows the {} configuration but has no writer for its document.", code));
        for (const auto& name : names)
            files[name] = content;
    }

    sensitivity_request sensitivity{
        .sensitivity_files =
            ores::ore::xml::files_a_configuration_fills(run.document, types, "sensitivity"),
        .simulation_files =
            ores::ore::xml::files_a_configuration_fills(run.document, types, "simulation"),
        .targets = run.sensitivity_targets,
        .base_currency = run.document.settings.base_currency.value_or(""),
        .market_configuration = "default"};
    if (const auto names =
            ores::ore::xml::files_a_configuration_fills(run.document, types, "todays_market");
        !names.empty())
        sensitivity.todays_market_file = names.front();
    // The sensitivity analytic prices on the market its own role names, and on
    // the pricing market where the run binds none.
    for (const auto role : {"pricing", "sensitivity"})
        for (const auto& b : run.document.market_bindings)
            if (b.role == role)
                sensitivity.market_configuration = b.market_configuration_name;
    return {.files = std::move(files), .sensitivity = std::move(sensitivity)};
}

ores::marketdata::projection::ore_projection
ore_projection_of(nats_client& owners, const std::string& report_definition_id) {
    const auto run = run_configuration_operations_call(
        owners, rp::get_run_document_request{.report_definition_id = report_definition_id});

    /*
     * The run's own two documents. The curve configuration says which curves the
     * party defines and what a curve's series URI is; the today's market says
     * which index the party forwards to each of them. Neither alone names the
     * curve the way ORE resolves a bond's ReferenceCurveId, so both are read.
     */
    std::unordered_map<std::string, std::string> curve_uri_of_curve_name;
    std::optional<ores::analytics::messaging::todays_market_document> market;

    for (const auto& b : run.bindings) {
        if (b.configuration_type_code == run_settings_type ||
            b.configuration_type_code == engine_settings_type)
            continue;
        const auto configuration = boost::uuids::to_string(b.configuration_id);
        const auto& code = b.configuration_type_code;
        if (code == "curve_configuration") {
            const auto document =
                run_configuration_operations_call(
                    owners,
                    rd::get_curve_configuration_document_request{.configuration_id = configuration,
                                                                 .party_id = run.party_id})
                    .document;

            std::unordered_map<std::string, std::string> currency_of_definition;
            for (const auto& d : document.definitions)
                currency_of_definition[boost::uuids::to_string(d.id)] = d.curve_id;

            for (const auto& y : document.yield_curves) {
                const auto it =
                    currency_of_definition.find(boost::uuids::to_string(y.curve_definition_id));
                if (it == currency_of_definition.end() || !y.day_counter || y.day_counter->empty())
                    continue;
                /*
                 * The name the curve configuration gives the curve, which is
                 * what a today's market forwards to. ORE writes a yield curve's
                 * own name as its section, currency and curve id.
                 */
                const auto uri = ores::marketdata::datum::curve_series_uri(
                    y.currency,
                    ores::marketdata::datum::instrument_type::zero,
                    it->second,
                    *y.day_counter);
                if (!uri) {
                    ORES_LOG_SEV(run_configuration_operations_lg(), ores::logging::warn)
                        << "The curve configuration's curve " << y.currency << "/" << it->second
                        << " has no curve series address, so no series feeds it: " << uri.error();
                    continue;
                }
                curve_uri_of_curve_name["Yield/" + y.currency + "/" + it->second] = *uri;
            }
        } else if (code == "todays_market") {
            market = run_configuration_operations_call(
                         owners,
                         an::get_todays_market_document_request{.configuration_id = configuration,
                                                                .party_id = run.party_id})
                         .document;
        }
    }

    auto index_of_curve_uri = market ?
                                  ores::ore::xml::curve_names_of(*market, curve_uri_of_curve_name) :
                                  std::unordered_map<std::string, std::string>{};

    ORES_LOG_SEV(run_configuration_operations_lg(), ores::logging::debug)
        << "ore_projection_of: " << index_of_curve_uri.size() << " curve name(s) for definition "
        << report_definition_id;

    return ores::marketdata::projection::ore_projection(std::move(index_of_curve_uri));
}

}
