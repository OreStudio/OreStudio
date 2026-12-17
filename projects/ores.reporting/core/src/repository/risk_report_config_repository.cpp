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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_repository.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.reporting.core/repository/risk_report_config_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.reporting.api/domain/risk_report_config.hpp"
#include "ores.reporting.api/domain/risk_report_config_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.core/repository/risk_report_config_entity.hpp"
#include "ores.reporting.core/repository/risk_report_config_mapper.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <iterator>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::reporting::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string risk_report_config_repository::sql() {
    return query_builder::insert_statement_sql<risk_report_config_entity>(lg());
}

bool risk_report_config_repository::is_sortable(std::string_view field) {
    const std::initializer_list<std::string_view> sortable = {};
    return std::ranges::find(sortable, field) != sortable.end();
}

namespace {

/*
 * The order a page is read in. An empty field is the default order, which
 * the stated direction reverses; any other field must be sortable, because
 * the service refuses the rest before it reaches the store.
 */
query_builder::order
risk_report_config_list_order(const ores::utility::domain::order& order,
                              std::initializer_list<std::string> default_columns,
                              bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(
            default_columns, default_descending != order.descending, {"id"});
    if (!risk_report_config_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of risk report configs cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order({order.field}, order.descending, {"id"});
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool risk_report_config_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // The store checks a stated version itself. A claim of nothing still has
    // to state the version it replaces, so only that claim needs the row.
    return claim.kind == precondition_kind::any;
}

using risk_report_config_rows_by_key =
    std::map<std::tuple<std::string>, std::vector<domain::risk_report_config>>;

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
risk_report_config_rows_by_key
risk_report_config_current_rows(risk_report_config_repository& repo,
                                const ores::database::context& ctx,
                                const std::vector<domain::risk_report_config>& of) {
    std::vector<std::string> ids;
    ids.reserve(of.size());
    for (const auto& row : of) {
        ids.push_back(boost::uuids::to_string(row.id));
    }
    risk_report_config_rows_by_key current;
    for (auto& item : repo.read_latest(ctx, ids))
        current[std::make_tuple(boost::uuids::to_string(item.id))].push_back(std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::risk_report_config>&
risk_report_config_rows_of(const risk_report_config_rows_by_key& current,
                           const domain::risk_report_config& item) {
    static const std::vector<domain::risk_report_config> none;
    const auto found = current.find(std::make_tuple(boost::uuids::to_string(item.id)));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
risk_report_config_replace_claim(const std::vector<domain::risk_report_config>& current) {
    if (current.empty())
        return {ores::utility::domain::precondition_kind::must_not_exist, std::nullopt};
    return {ores::utility::domain::precondition_kind::must_match_version,
            static_cast<std::uint32_t>(current.front().version)};
}

/**
 * @brief The object with the claim's version stamped onto it.
 *
 * The caller passes the row the key names now whenever the claim reads it. A
 * claim the store cannot check is refused here rather than ignored.
 */
domain::risk_report_config
risk_report_config_apply_claim(const domain::risk_report_config& v,
                               const ores::utility::domain::precondition& claim,
                               const std::vector<domain::risk_report_config>& current) {
    using ores::utility::domain::precondition_kind;
    auto t = v;
    switch (claim.kind) {
        case precondition_kind::must_not_exist:
            // Zero states that no current row exists, which is the one meaning the
            // store gives a zero version.
            t.version = 0;
            break;
        case precondition_kind::must_match_version:
            t.version = claim.version ? static_cast<int>(*claim.version) : 0;
            break;
        case precondition_kind::any:
            // A caller that claims nothing still has to say what it replaces, so
            // the row's current version is stated. A row that moved on between
            // the read and the write is a conflict the trigger raises, never a
            // silent overwrite.
            t.version = current.empty() ? 0 : current.front().version;
            break;
    }
    return t;
}

}

void risk_report_config_repository::write(const context& ctx, const domain::risk_report_config& v) {
    write(
        ctx, v, risk_report_config_replace_claim(read_latest(ctx, boost::uuids::to_string(v.id))));
}

void risk_report_config_repository::write(const context& ctx,
                                          const std::vector<domain::risk_report_config>& v) {
    const auto current = risk_report_config_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(
            risk_report_config_replace_claim(risk_report_config_rows_of(current, item)));
    write(ctx, v, claims);
}

void risk_report_config_repository::write(const context& ctx,
                                          const domain::risk_report_config& v,
                                          const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing risk report config. " << "id: " << v.id;
    const auto t =
        risk_report_config_apply_claim(v,
                                       claim,
                                       risk_report_config_claim_reads_current(claim) ?
                                           read_latest(ctx, boost::uuids::to_string(v.id)) :
                                           std::vector<domain::risk_report_config>{});
    query_builder::execute_write_query(
        ctx, risk_report_config_mapper::map(t), lg(), "Writing risk report config to database.");
}

void risk_report_config_repository::write(
    const context& ctx,
    const std::vector<domain::risk_report_config>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing risk report configs. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "risk_report_config_repository::write: one claim is needed for each row");
    std::vector<domain::risk_report_config> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (risk_report_config_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = risk_report_config_current_rows(*this, ctx, to_read);
    std::vector<domain::risk_report_config> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(risk_report_config_apply_claim(
            v[i], claims[i], risk_report_config_rows_of(current, v[i])));
    query_builder::execute_write_query(ctx,
                                       risk_report_config_mapper::map(batch),
                                       lg(),
                                       "Writing risk report configs to database.");
}

std::vector<domain::risk_report_config>
risk_report_config_repository::read_latest(const context& ctx) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<risk_report_config_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
                       query_builder::order_by("id"_c);

    return query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
        ctx,
        query,
        [](const auto& entities) { return risk_report_config_mapper::map(entities); },
        lg(),
        "Reading latest risk report configs");
}

std::vector<domain::risk_report_config>
risk_report_config_repository::read_latest(const context& ctx, const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest risk report config. " << "id: " << id;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c == id && "valid_to"_c == max);

    return query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
        ctx,
        query,
        [](const auto& entities) { return risk_report_config_mapper::map(entities); },
        lg(),
        "Reading latest risk report config by id.");
}


std::vector<domain::risk_report_config>
risk_report_config_repository::read_all(const context& ctx, const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading all risk report config versions. " << "id: " << id;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<risk_report_config_entity>> |
                       query_builder::where("tenant_id"_c == tid && "id"_c == id) |
                       query_builder::order_by("version"_c.desc(), "valid_from"_c.desc());

    return query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
        ctx,
        query,
        [](const auto& entities) { return risk_report_config_mapper::map(entities); },
        lg(),
        "Reading all risk report config versions by id.");
}

std::optional<domain::risk_report_config> risk_report_config_repository::read_at_version(
    const context& ctx, const std::string& id, std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Reading risk report config at version. " << "id: " << id
                              << " version: " << version;
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c == id && "version"_c == version) |
        query_builder::limit(1);

    const auto entities =
        query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
            ctx,
            query,
            [](const auto& entities) { return risk_report_config_mapper::map(entities); },
            lg(),
            "Reading risk report config at version.");

    if (entities.empty())
        return std::nullopt;
    return entities.front();
}

std::vector<domain::risk_report_config>
risk_report_config_repository::read_latest_by_configuration_id(
    const context& ctx,
    const std::string& configuration_id,
    std::uint32_t offset,
    std::uint32_t limit,
    const ores::utility::domain::order& order) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest risk report configs. configuration_id: "
                              << configuration_id << " offset: " << offset << " limit: " << limit;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid && "configuration_id"_c == configuration_id &&
                             "valid_to"_c == max) |
        query_builder::offset(offset) | query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<risk_report_config_entity,
                                                     domain::risk_report_config>(
        ctx,
        query,
        risk_report_config_list_order(order, {"id"}, false),
        std::nullopt,
        [](const auto& entities) { return risk_report_config_mapper::map(entities); },
        lg(),
        "Reading latest risk report configs by configuration_id.");
}

std::uint32_t risk_report_config_repository::get_total_config_count_by_configuration_id(
    const context& ctx, const std::string& configuration_id) {
    ORES_LOG_SEV(lg(), debug)
        << "Retrieving total active risk report configs count. configuration_id: "
        << configuration_id;
    static constexpr auto max = db_timestamp::max();

    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid && "configuration_id"_c == configuration_id &&
                             "valid_to"_c == max);

    return query_builder::execute_count_query<risk_report_config_entity>(
        ctx, query, std::nullopt, lg(), "Counting risk report configs by configuration_id");
}


risk_report_config_repository::remove_status risk_report_config_repository::remove(
    const context& ctx, const std::string& id, std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing risk report config. " << "id: " << id;
    const auto current = read_latest(ctx, id);
    if (current.empty())
        return remove_status::missing;
    // The protocol states the version as a uint32 and the row carries it as an
    // int, so the comparison states the conversion rather than relying on one.
    if (version && static_cast<std::uint32_t>(current.front().version) != *version)
        return remove_status::conflicting;
    static constexpr auto max = db_timestamp::max();
    // The row is named by its version as well as by its key, so the removal
    // cannot close a row that replaced the one the caller read between the
    // read above and this statement.
    const auto expected = version ? static_cast<int>(*version) : current.front().version;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::delete_from<risk_report_config_entity> |
                       query_builder::where("tenant_id"_c == tid && "id"_c == id &&
                                            "valid_to"_c == max && "version"_c == expected);

    query_builder::execute_delete_query(
        ctx, query, lg(), "Removing risk report config from database.");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(ctx, id).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void risk_report_config_repository::remove(const context& ctx, const std::string& id) {
    static_cast<void>(remove(ctx, id, std::nullopt));
}

std::vector<domain::risk_report_config>
risk_report_config_repository::read_latest(const context& ctx,
                                           std::uint32_t offset,
                                           std::uint32_t limit,
                                           const ores::utility::domain::order& order,
                                           const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest risk report configs with offset: " << offset
                              << " and limit: " << limit;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<risk_report_config_entity>> |
                       query_builder::where("tenant_id"_c == tid) | query_builder::offset(offset) |
                       query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<risk_report_config_entity,
                                                     domain::risk_report_config>(
        ctx,
        query,
        risk_report_config_list_order(order, {"id"}, false),
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        [](const auto& entities) { return risk_report_config_mapper::map(entities); },
        lg(),
        "Reading latest risk report configs with pagination.");
}

std::uint32_t
risk_report_config_repository::get_total_config_count(const context& ctx,
                                                      const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active risk report config count";

    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<risk_report_config_entity>> |
                       query_builder::where("tenant_id"_c == tid);

    return query_builder::execute_count_query<risk_report_config_entity>(
        ctx,
        query,
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        lg(),
        "Counting risk report configs");
}

std::vector<domain::risk_report_config>
risk_report_config_repository::read_latest(const context& ctx,
                                           const std::vector<std::string>& ids) {
    if (ids.empty())
        return {};
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (ids.size() > chunk_size) {
        std::vector<domain::risk_report_config> all;
        for (std::size_t begin = 0; begin < ids.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, ids.size());
            auto part =
                read_latest(ctx, std::vector<std::string>(ids.begin() + begin, ids.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c.in(ids) && "valid_to"_c == max);
    auto result =
        query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
            ctx,
            query,
            [](const auto& entities) { return risk_report_config_mapper::map(entities); },
            lg(),
            "Reading latest risk report configs by ids.");
    return result;
}

void risk_report_config_repository::remove(const context& ctx,
                                           const std::vector<std::string>& ids) {
    // A batch of nothing addresses no row, so there is nothing to delete. The
    // query builder renders an empty key list as an empty IN (), which the
    // server refuses as a syntax error; the read overloads answer the empty
    // case the same way. The compound branch above is left alone: it loops, so
    // it already removes nothing, and its length check still refuses an
    // asymmetric pair.
    if (ids.empty())
        return;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::delete_from<risk_report_config_entity> |
        query_builder::where("tenant_id"_c == tid && "id"_c.in(ids) && "valid_to"_c == max);
    query_builder::execute_delete_query(ctx, query, lg(), "Batch removing risk report configs.");
}


namespace {

struct book_scope_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_reporting_risk_report_config_books_tbl";

    std::string tenant_id;
    std::string risk_report_config_id;
    std::string book_id;
    std::optional<db_timestamp> valid_from = db_timestamp::max();
    std::optional<db_timestamp> valid_to = db_timestamp::max();
    static constexpr auto columns() {
        using e = book_scope_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::bind_text("tenant_id", &e::tenant_id) |
               query_builder::bind_text("risk_report_config_id", &e::risk_report_config_id) |
               query_builder::bind_text("book_id", &e::book_id) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

struct binding_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_reporting_report_configurations_tbl";

    std::string tenant_id;
    std::string report_definition_id;
    std::string configuration_type_code;
    std::string configuration_id;
    std::optional<db_timestamp> valid_from = db_timestamp::max();
    std::optional<db_timestamp> valid_to = db_timestamp::max();
    static constexpr auto columns() {
        using e = binding_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::bind_text("tenant_id", &e::tenant_id) |
               query_builder::bind_text("report_definition_id", &e::report_definition_id) |
               query_builder::bind("configuration_type_code", &e::configuration_type_code) |
               query_builder::bind_text("configuration_id", &e::configuration_id) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

struct portfolio_scope_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_reporting_risk_report_config_portfolios_tbl";

    std::string tenant_id;
    std::string risk_report_config_id;
    std::string portfolio_id;
    std::optional<db_timestamp> valid_from = db_timestamp::max();
    std::optional<db_timestamp> valid_to = db_timestamp::max();
    static constexpr auto columns() {
        using e = portfolio_scope_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::bind_text("tenant_id", &e::tenant_id) |
               query_builder::bind_text("risk_report_config_id", &e::risk_report_config_id) |
               query_builder::bind_text("portfolio_id", &e::portfolio_id) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

}

std::optional<domain::risk_report_config>
risk_report_config_repository::find_by_definition_id(const context& ctx,
                                                     const std::string& definition_id) {

    ORES_LOG_SEV(lg(), debug) << "Finding risk_report_config by definition_id: " << definition_id;

    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto bound =
        query_builder::read<std::vector<binding_entity>> |
        query_builder::where("tenant_id"_c == tid && "report_definition_id"_c == definition_id &&
                             "configuration_type_code"_c == std::string("risk_report_config") &&
                             "valid_to"_c == max);

    const auto bindings = query_builder::execute_read_query<binding_entity, binding_entity>(
        ctx,
        bound,
        [](const auto& entities) { return entities; },
        lg(),
        "Finding the risk report config binding");
    if (bindings.empty())
        return std::nullopt;

    const auto query =
        query_builder::read<std::vector<risk_report_config_entity>> |
        query_builder::where("tenant_id"_c == tid &&
                             "configuration_id"_c == bindings.front().configuration_id &&
                             "valid_to"_c == max);

    auto results =
        query_builder::execute_read_query<risk_report_config_entity, domain::risk_report_config>(
            ctx,
            query,
            [](const auto& entities) { return risk_report_config_mapper::map(entities); },
            lg(),
            "Finding risk_report_config by definition_id");

    if (results.empty())
        return std::nullopt;
    return results.front();
}

std::vector<std::string> risk_report_config_repository::resolve_book_ids(
    const context& ctx, const std::string& config_id, const std::string& definition_id) {

    ORES_LOG_SEV(lg(), debug) << "Resolving book IDs for config: " << config_id
                              << " definition: " << definition_id;

    const auto tid = ctx.tenant_id().to_string();
    const std::string sql =
        "SELECT id::text FROM "
        "ores_reporting_resolve_book_ids_for_config_fn($1::uuid, $2::uuid, $3::uuid) AS t(id)";

    return query_builder::execute_parameterized_string_query(
        ctx,
        sql,
        {tid, config_id, definition_id},
        lg(),
        "Resolving book IDs for risk_report_config");
}

std::optional<std::string>
risk_report_config_repository::regulatory_book_type_of(const context& ctx,
                                                       const std::string& definition_id) {
    const auto rows = query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT ores_reporting_definition_regulatory_type_fn($1::uuid, $2::uuid)",
        {ctx.tenant_id().to_string(), definition_id},
        lg(),
        "Reading the regulatory book type of a report definition");
    if (rows.empty() || rows.front().empty() || !rows.front().front())
        return std::nullopt;
    return *rows.front().front();
}

std::vector<std::pair<std::string, std::string>>
risk_report_config_repository::valuation_routes_of(const context& ctx,
                                                   const std::vector<std::string>& book_ids) {
    std::vector<std::pair<std::string, std::string>> out;
    out.reserve(book_ids.size());
    const auto tid = ctx.tenant_id().to_string();
    for (const auto& book_id : book_ids) {
        const auto rows = query_builder::execute_parameterized_multi_column_query(
            ctx,
            "SELECT ores_reporting_book_valuation_route_fn($1::uuid, $2::uuid)",
            {tid, book_id},
            lg(),
            "Reading the valuation route of a book");
        std::string route;
        if (!rows.empty() && !rows.front().empty() && rows.front().front())
            route = *rows.front().front();
        out.emplace_back(book_id, std::move(route));
    }
    return out;
}

std::vector<std::string>
risk_report_config_repository::get_book_scope(const context& ctx, const std::string& config_id) {

    ORES_LOG_SEV(lg(), debug) << "Reading book scope for config: " << config_id;

    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<book_scope_entity>> |
        query_builder::where("tenant_id"_c == tid && "risk_report_config_id"_c == config_id &&
                             "valid_to"_c == max);

    auto rows = query_builder::execute_read_query<book_scope_entity, book_scope_entity>(
        ctx, query, [](const auto& entities) { return entities; }, lg(), "Reading book scope");

    std::vector<std::string> book_ids;
    book_ids.reserve(rows.size());
    for (const auto& row : rows)
        book_ids.push_back(row.book_id);

    ORES_LOG_SEV(lg(), debug) << "Found " << book_ids.size() << " book(s) in scope";
    return book_ids;
}

std::vector<std::string>
risk_report_config_repository::get_portfolio_scope(const context& ctx,
                                                   const std::string& config_id) {

    ORES_LOG_SEV(lg(), debug) << "Reading portfolio scope for config: " << config_id;

    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<portfolio_scope_entity>> |
        query_builder::where("tenant_id"_c == tid && "risk_report_config_id"_c == config_id &&
                             "valid_to"_c == max);

    auto rows = query_builder::execute_read_query<portfolio_scope_entity, portfolio_scope_entity>(
        ctx, query, [](const auto& entities) { return entities; }, lg(), "Reading portfolio scope");

    std::vector<std::string> portfolio_ids;
    portfolio_ids.reserve(rows.size());
    for (const auto& row : rows)
        portfolio_ids.push_back(row.portfolio_id);

    ORES_LOG_SEV(lg(), debug) << "Found " << portfolio_ids.size() << " portfolio(s) in scope";
    return portfolio_ids;
}

}
