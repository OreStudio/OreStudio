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
#include "ores.reporting.core/service/run_document_service.hpp"
#include "ores.database/repository/document_operations.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.core/repository/configuration_analytic_parameter_repository.hpp"
#include "ores.reporting.core/repository/configuration_analytic_repository.hpp"
#include "ores.reporting.core/repository/configuration_market_binding_repository.hpp"
#include "ores.reporting.core/repository/configuration_repository.hpp"
#include "ores.reporting.core/repository/configuration_type_repository.hpp"
#include "ores.reporting.core/repository/engine_settings_building_repository.hpp"
#include "ores.reporting.core/repository/engine_settings_execution_repository.hpp"
#include "ores.reporting.core/repository/engine_settings_fixings_repository.hpp"
#include "ores.reporting.core/repository/engine_settings_repository.hpp"
#include "ores.reporting.core/repository/file_type_repository.hpp"
#include "ores.reporting.core/repository/report_configuration_repository.hpp"
#include "ores.reporting.core/repository/report_definition_repository.hpp"
#include "ores.reporting.core/repository/risk_report_config_repository.hpp"
#include "ores.reporting.core/service/run_document_generator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <format>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <utility>

namespace ores::reporting::service {

using namespace ores::reporting::repository;
using ores::database::repository::ids_of;
using ores::database::repository::read_where;

namespace {

// The reporting lookups are seeded once, for the system tenant.
ores::database::context system_scope(const ores::database::context& ctx) {
    return ctx.with_tenant(utility::uuid::tenant_id::system(), "ores.reporting.run_document");
}

// The slot a risk report configuration fills in a definition.
constexpr const char* run_settings_type = "risk_report_config";

// The slot a named set of engine settings fills in a definition.
constexpr const char* engine_settings_type = "engine_settings";

// The analytic parameter with an id, or none.
const ores::ore::domain::ore_parameter*
parameter_by_id(const std::vector<ores::ore::domain::ore_parameter>& parameters,
                const boost::uuids::uuid& id) {
    const auto found = std::ranges::find(parameters, id, &ores::ore::domain::ore_parameter::id);
    return found == parameters.end() ? nullptr : &*found;
}

// The id of the parameter an analytic of a type names, or none.
std::optional<boost::uuids::uuid>
parameter_id(const std::vector<ores::ore::domain::ore_parameter>& parameters,
             const std::string& analytic_type,
             const std::string& name) {
    const auto found = std::ranges::find_if(
        parameters, [&](const auto& p) { return p.subtype == analytic_type && p.name == name; });
    if (found == parameters.end())
        return std::nullopt;
    return found->id;
}

// The analytics of a configuration with their parameters, in the order the run
// document writes them.
std::vector<messaging::run_analytic>
analytics_of(const ores::database::context& ctx,
             const std::vector<ores::ore::domain::ore_parameter>& analytic_parameters,
             const boost::uuids::uuid& configuration_id) {
    auto analytics = read_where(ctx, configuration_analytic_repository(), [&](const auto& a) {
        return a.configuration_id == configuration_id;
    });
    std::ranges::sort(
        analytics, [](const auto& l, const auto& r) { return l.display_order < r.display_order; });
    std::set<boost::uuids::uuid> analytic_ids;
    for (const auto& a : analytics)
        analytic_ids.insert(a.id);

    auto parameters =
        read_where(ctx, configuration_analytic_parameter_repository(), [&](const auto& p) {
            return analytic_ids.contains(p.configuration_analytic_id);
        });
    std::ranges::sort(parameters,
                      [](const auto& l, const auto& r) { return l.position < r.position; });

    std::vector<messaging::run_analytic> out;
    for (const auto& a : analytics) {
        messaging::run_analytic ra{a, {}};
        for (const auto& p : parameters) {
            if (p.configuration_analytic_id != a.id)
                continue;
            const auto* definition = parameter_by_id(analytic_parameters, p.ore_parameter_id);
            if (definition == nullptr)
                throw std::runtime_error(std::format(
                    "The {} analytic holds a parameter whose definition {} is not an analytic "
                    "ore parameter.",
                    a.analytic_type_code,
                    boost::uuids::to_string(p.ore_parameter_id)));
            ra.parameters.push_back({definition->name, p.value, p.position});
        }
        out.push_back(std::move(ra));
    }
    return out;
}

// The market bindings of a configuration, in the order the run document writes them.
std::vector<domain::configuration_market_binding>
market_bindings_of(const ores::database::context& ctx, const boost::uuids::uuid& configuration_id) {
    auto bindings = read_where(ctx, configuration_market_binding_repository(), [&](const auto& b) {
        return b.configuration_id == configuration_id;
    });
    std::ranges::sort(bindings,
                      [](const auto& l, const auto& r) { return l.position < r.position; });
    return bindings;
}

domain::configuration write_configuration(const ores::database::context& ctx,
                                          const std::string& configuration_type_code,
                                          const std::string& name) {
    const auto types = read_where(system_scope(ctx),
                                  configuration_type_repository(),
                                  [&](const auto& t) { return t.code == configuration_type_code; });
    if (types.empty())
        throw std::invalid_argument(
            std::format("No configuration type has the code {}.", configuration_type_code));

    domain::configuration c;
    c.id = boost::uuids::random_generator()();
    c.name = name;
    c.configuration_type_code = configuration_type_code;
    c.owning_component = types.front().owning_component;
    ores::service::messaging::stamp_document(c, ctx);
    configuration_repository().write(ctx, c);
    return c;
}

// The engine settings a configuration holds: the central row and the parts it sets.
std::optional<messaging::run_engine_settings>
engine_settings_of(const ores::database::context& ctx, const boost::uuids::uuid& configuration_id) {
    const auto central = read_where(ctx, engine_settings_repository(), [&](const auto& e) {
        return e.configuration_id == configuration_id;
    });
    if (central.empty())
        return std::nullopt;

    const auto id = central.front().id;
    messaging::run_engine_settings out;
    out.settings = central.front();
    const auto first = [&](auto repository) {
        auto rows =
            read_where(ctx, repository, [&](const auto& p) { return p.engine_settings_id == id; });
        using row = typename decltype(rows)::value_type;
        return rows.empty() ? std::optional<row>{} : std::optional<row>{rows.front()};
    };
    out.fixings = first(engine_settings_fixings_repository());
    out.building = first(engine_settings_building_repository());
    out.execution = first(engine_settings_execution_repository());
    return out;
}

// Writes the engine settings of a run document as a configuration of their own.
// The central row goes first: a part names it, and a write to a part makes the
// next version of it.
boost::uuids::uuid write_engine_settings(const ores::database::context& ctx,
                                         const std::string& definition_name,
                                         messaging::run_engine_settings e) {
    auto next_id = boost::uuids::random_generator();
    const auto name = definition_name + " engine settings";
    const auto configuration = write_configuration(ctx, engine_settings_type, name);

    e.settings.id = next_id();
    e.settings.name = name;
    e.settings.description =
        "The engine settings imported with the run document of " + definition_name;
    e.settings.configuration_id = configuration.id;
    ores::service::messaging::stamp_document(e.settings, ctx);
    engine_settings_repository().write(ctx, e.settings);

    const auto write_part = [&](auto& part, auto repository) {
        if (!part)
            return;
        part->id = next_id();
        part->engine_settings_id = e.settings.id;
        ores::service::messaging::stamp_document(*part, ctx);
        repository.write(ctx, *part);
    };
    write_part(e.fixings, engine_settings_fixings_repository());
    write_part(e.building, engine_settings_building_repository());
    write_part(e.execution, engine_settings_execution_repository());
    return configuration.id;
}

// Removes the engine settings a configuration holds, the parts first.
void remove_engine_settings(const ores::database::context& ctx,
                            const boost::uuids::uuid& configuration_id) {
    const auto central = read_where(ctx, engine_settings_repository(), [&](const auto& e) {
        return e.configuration_id == configuration_id;
    });
    for (const auto& c : central) {
        const auto remove_parts = [&](auto repository) {
            const auto rows = read_where(
                ctx, repository, [&](const auto& p) { return p.engine_settings_id == c.id; });
            if (!rows.empty())
                repository.remove(ctx, ids_of(rows));
        };
        remove_parts(engine_settings_fixings_repository());
        remove_parts(engine_settings_building_repository());
        remove_parts(engine_settings_execution_repository());
    }
    if (!central.empty())
        engine_settings_repository().remove(ctx, ids_of(central));
}

void write_binding(const ores::database::context& ctx,
                   const boost::uuids::uuid& report_definition_id,
                   const std::string& configuration_type_code,
                   const boost::uuids::uuid& configuration_id) {
    domain::report_configuration binding;
    binding.id = boost::uuids::random_generator()();
    binding.report_definition_id = report_definition_id;
    binding.configuration_type_code = configuration_type_code;
    binding.configuration_id = configuration_id;
    ores::service::messaging::stamp_document(binding, ctx);
    report_configuration_repository().write(ctx, binding);
}

}

run_document_service::run_document_service(
    const context& ctx, std::vector<ores::ore::domain::ore_parameter> analytic_parameters)
    : ctx_(ctx)
    , analytic_parameters_(std::move(analytic_parameters)) {}

void run_document_service::save(const boost::uuids::uuid& report_definition_id,
                                messaging::run_document v) {
    if (!bindings_of_type(report_definition_id, run_settings_type).empty())
        throw std::invalid_argument(
            "The report definition already binds a risk report configuration; import into a new "
            "definition.");
    if (v.engine_settings && !bindings_of_type(report_definition_id, engine_settings_type).empty())
        throw std::invalid_argument(
            "The report definition already binds engine settings; import into a new definition.");
    if (std::ranges::none_of(v.analytics, [](const auto& a) { return a.analytic.active == "Y"; }))
        throw std::invalid_argument("The run document switches no analytic on.");

    const auto definition_id_of = [&](const std::string& analytic_type, const std::string& name) {
        return parameter_id(analytic_parameters_, analytic_type, name);
    };
    for (const auto& a : v.analytics)
        for (const auto& p : a.parameters)
            if (!definition_id_of(a.analytic.analytic_type_code, p.name))
                throw std::invalid_argument(
                    std::format("The {} analytic sets {}, which no ore parameter describes.",
                                a.analytic.analytic_type_code,
                                p.name));

    const auto definition = ores::database::repository::read_one(
        ctx_, report_definition_repository(), "report definition", report_definition_id);
    auto next_id = boost::uuids::random_generator();

    // The choices, the analytics and the market bindings the document describes
    // become one configuration that the definition binds. None of them belongs to
    // the definition itself.
    const auto configuration = write_configuration(ctx_, run_settings_type, definition.name);

    auto risk = std::move(v.settings);
    risk.id = next_id();
    risk.name = definition.name;
    risk.description = "The run settings imported with the run document of " + definition.name;
    risk.configuration_id = configuration.id;
    ores::service::messaging::stamp_document(risk, ctx_);
    risk_report_config_repository().write(ctx_, risk);

    for (auto& b : v.market_bindings) {
        b.id = next_id();
        b.configuration_id = configuration.id;
    }
    ores::service::messaging::stamp_document(v.market_bindings, ctx_);

    std::vector<domain::configuration_analytic> analytics;
    std::vector<domain::configuration_analytic_parameter> parameters;
    for (auto& a : v.analytics) {
        a.analytic.id = next_id();
        a.analytic.configuration_id = configuration.id;
        analytics.push_back(a.analytic);
        for (const auto& p : a.parameters) {
            domain::configuration_analytic_parameter row;
            row.id = next_id();
            row.configuration_analytic_id = a.analytic.id;
            row.ore_parameter_id = *definition_id_of(a.analytic.analytic_type_code, p.name);
            row.value = p.value;
            row.position = p.position;
            parameters.push_back(std::move(row));
        }
    }
    ores::service::messaging::stamp_document(analytics, ctx_);
    ores::service::messaging::stamp_document(parameters, ctx_);

    configuration_analytic_repository().write(ctx_, analytics);
    configuration_analytic_parameter_repository().write(ctx_, parameters);
    configuration_market_binding_repository().write(ctx_, v.market_bindings);

    // The binding comes last: it refuses a configuration whose analytics make no run.
    write_binding(ctx_, report_definition_id, run_settings_type, configuration.id);

    if (v.engine_settings)
        write_binding(ctx_,
                      report_definition_id,
                      engine_settings_type,
                      write_engine_settings(ctx_, definition.name, std::move(*v.engine_settings)));
}

std::optional<messaging::run_document>
run_document_service::get(const boost::uuids::uuid& report_definition_id) {
    const auto settings = bindings_of_type(report_definition_id, run_settings_type);
    if (settings.empty())
        return std::nullopt;

    const auto configuration_id = settings.front().configuration_id;
    const auto risk = read_where(ctx_, risk_report_config_repository(), [&](const auto& r) {
        return r.configuration_id == configuration_id;
    });
    if (risk.empty())
        return std::nullopt;

    run_document_inputs in;
    in.risk = risk.front();
    in.run_date = ores::platform::time::datetime::to_iso8601_date(std::chrono::year_month_day{
        std::chrono::floor<std::chrono::days>(std::chrono::system_clock::now())});
    in.analytics = analytics_of(ctx_, analytic_parameters_, configuration_id);
    if (const auto engine = bindings_of_type(report_definition_id, engine_settings_type);
        !engine.empty())
        in.engine = engine_settings_of(ctx_, engine.front().configuration_id);
    in.market_bindings = market_bindings_of(ctx_, configuration_id);
    for (const auto& b : bindings(report_definition_id))
        in.bound_types.push_back(b.configuration_type_code);
    in.file_types =
        read_where(system_scope(ctx_), file_type_repository(), [](const auto&) { return true; });
    return generate_run_document(in);
}

domain::configuration run_document_service::bind(const boost::uuids::uuid& report_definition_id,
                                                 const std::string& configuration_type_code,
                                                 const std::string& name) {
    const auto c = write_configuration(ctx_, configuration_type_code, name);
    write_binding(ctx_, report_definition_id, configuration_type_code, c.id);
    return c;
}

void run_document_service::remove(const boost::uuids::uuid& report_definition_id) {
    const auto slots = bindings(report_definition_id);

    for (const auto& b : slots) {
        report_configuration_repository().remove(ctx_, boost::uuids::to_string(b.id));

        // A configuration other definitions bind is theirs as well, and stays.
        const auto shared =
            !read_where(ctx_, report_configuration_repository(), [&](const auto& o) {
                 return o.configuration_id == b.configuration_id;
             }).empty();
        if (shared)
            continue;

        if (b.configuration_type_code == run_settings_type) {
            const auto analytics =
                read_where(ctx_, configuration_analytic_repository(), [&](const auto& a) {
                    return a.configuration_id == b.configuration_id;
                });
            std::set<boost::uuids::uuid> analytic_ids;
            for (const auto& a : analytics)
                analytic_ids.insert(a.id);
            const auto parameters =
                read_where(ctx_, configuration_analytic_parameter_repository(), [&](const auto& p) {
                    return analytic_ids.contains(p.configuration_analytic_id);
                });
            const auto markets = market_bindings_of(ctx_, b.configuration_id);
            const auto risk = read_where(ctx_, risk_report_config_repository(), [&](const auto& r) {
                return r.configuration_id == b.configuration_id;
            });
            if (!markets.empty())
                configuration_market_binding_repository().remove(ctx_, ids_of(markets));
            if (!parameters.empty())
                configuration_analytic_parameter_repository().remove(ctx_, ids_of(parameters));
            if (!analytics.empty())
                configuration_analytic_repository().remove(ctx_, ids_of(analytics));
            if (!risk.empty())
                risk_report_config_repository().remove(ctx_, ids_of(risk));
        }
        if (b.configuration_type_code == engine_settings_type)
            remove_engine_settings(ctx_, b.configuration_id);
        configuration_repository().remove(ctx_, boost::uuids::to_string(b.configuration_id));
    }
}

std::vector<domain::report_configuration>
run_document_service::bindings(const boost::uuids::uuid& report_definition_id) {
    return read_where(ctx_, report_configuration_repository(), [&](const auto& row) {
        return row.report_definition_id == report_definition_id;
    });
}

std::vector<domain::report_configuration>
run_document_service::bindings_of_type(const boost::uuids::uuid& report_definition_id,
                                       const std::string& configuration_type_code) {
    return read_where(ctx_, report_configuration_repository(), [&](const auto& row) {
        return row.report_definition_id == report_definition_id &&
               row.configuration_type_code == configuration_type_code;
    });
}

}
