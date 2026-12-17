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
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.api/domain/report_instance_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.api/messaging/report_instance_protocol.hpp"
#include "ores.reporting.core/repository/report_instance_entity.hpp"
#include "ores.reporting.core/repository/report_instance_mapper.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/lexical_cast.hpp>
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
#include <utility>
#include <vector>

namespace ores::reporting::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string report_instance_repository::sql() {
    return query_builder::insert_statement_sql<report_instance_entity>(lg());
}

bool report_instance_repository::is_sortable(std::string_view field) {
    const std::initializer_list<std::string_view> sortable = {
        "cut_timepoint",
    };
    return std::ranges::find(sortable, field) != sortable.end();
}

namespace {

/*
 * The order a page is read in. An empty field is the default order, which
 * the stated direction reverses; any other field must be sortable, because
 * the service refuses the rest before it reaches the store.
 */
query_builder::order report_instance_list_order(const ores::utility::domain::order& order,
                                                std::initializer_list<std::string> default_columns,
                                                bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(
            default_columns, default_descending != order.descending, {"id"});
    if (!report_instance_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of report instances cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order({order.field}, order.descending, {"id"});
}

/*
 * The conditions the filter record sets. Every member is optional, and the
 * members a request sets must all hold.
 */
std::optional<query_builder::condition>
report_instance_filter_condition(const std::optional<messaging::report_instances_filter>& filter) {
    if (!filter)
        return std::nullopt;
    std::vector<query_builder::condition> r;
    if (filter->definition_id)
        r.push_back(query_builder::equals("definition_id",
                                          query_builder::filter_value(*filter->definition_id)));
    if (filter->kind)
        r.push_back(query_builder::equals("kind", query_builder::filter_value(*filter->kind)));
    if (filter->cut_id)
        r.push_back(*filter->cut_id ? query_builder::equals(
                                          "cut_id", query_builder::filter_value(**filter->cut_id)) :
                                      query_builder::is_null("cut_id"));
    if (filter->app_version_id)
        r.push_back(*filter->app_version_id ? query_builder::equals("app_version_id",
                                                                    query_builder::filter_value(
                                                                        **filter->app_version_id)) :
                                              query_builder::is_null("app_version_id"));
    if (filter->parent_instance_id)
        r.push_back(
            *filter->parent_instance_id ?
                query_builder::equals("parent_instance_id",
                                      query_builder::filter_value(**filter->parent_instance_id)) :
                query_builder::is_null("parent_instance_id"));
    if (filter->id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("id", std::move(values)));
    }
    if (filter->definition_id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->definition_id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("definition_id", std::move(values)));
    }
    if (filter->kind_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->kind_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("kind", std::move(values)));
    }
    if (filter->cut_id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->cut_id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("cut_id", std::move(values)));
    }
    if (filter->app_version_id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->app_version_id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("app_version_id", std::move(values)));
    }
    if (filter->parent_instance_id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->parent_instance_id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("parent_instance_id", std::move(values)));
    }
    return query_builder::all_of(std::move(r));
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool report_instance_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // The store checks a stated version itself. A claim of nothing still has
    // to state the version it replaces, so only that claim needs the row.
    return claim.kind == precondition_kind::any;
}

using report_instance_rows_by_key =
    std::map<std::tuple<std::string>, std::vector<domain::report_instance>>;

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
report_instance_rows_by_key
report_instance_current_rows(report_instance_repository& repo,
                             const ores::database::context& ctx,
                             const std::vector<domain::report_instance>& of) {
    std::vector<std::string> ids;
    ids.reserve(of.size());
    for (const auto& row : of) {
        ids.push_back(boost::uuids::to_string(row.id));
    }
    report_instance_rows_by_key current;
    for (auto& item : repo.read_latest(ctx, ids))
        current[std::make_tuple(boost::uuids::to_string(item.id))].push_back(std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::report_instance>&
report_instance_rows_of(const report_instance_rows_by_key& current,
                        const domain::report_instance& item) {
    static const std::vector<domain::report_instance> none;
    const auto found = current.find(std::make_tuple(boost::uuids::to_string(item.id)));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
report_instance_replace_claim(const std::vector<domain::report_instance>& current) {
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
domain::report_instance
report_instance_apply_claim(const domain::report_instance& v,
                            const ores::utility::domain::precondition& claim,
                            const std::vector<domain::report_instance>& current) {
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

void report_instance_repository::write(const context& ctx, const domain::report_instance& v) {
    write(ctx, v, report_instance_replace_claim(read_latest(ctx, boost::uuids::to_string(v.id))));
}

void report_instance_repository::write(const context& ctx,
                                       const std::vector<domain::report_instance>& v) {
    const auto current = report_instance_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(report_instance_replace_claim(report_instance_rows_of(current, item)));
    write(ctx, v, claims);
}

void report_instance_repository::write(const context& ctx,
                                       const domain::report_instance& v,
                                       const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing report instance. " << "id: " << v.id;
    const auto t = report_instance_apply_claim(v,
                                               claim,
                                               report_instance_claim_reads_current(claim) ?
                                                   read_latest(ctx, boost::uuids::to_string(v.id)) :
                                                   std::vector<domain::report_instance>{});
    query_builder::execute_write_query(
        ctx, report_instance_mapper::map(t), lg(), "Writing report instance to database.");
}

void report_instance_repository::write(
    const context& ctx,
    const std::vector<domain::report_instance>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing report instances. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "report_instance_repository::write: one claim is needed for each row");
    std::vector<domain::report_instance> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (report_instance_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = report_instance_current_rows(*this, ctx, to_read);
    std::vector<domain::report_instance> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(
            report_instance_apply_claim(v[i], claims[i], report_instance_rows_of(current, v[i])));
    query_builder::execute_write_query(
        ctx, report_instance_mapper::map(batch), lg(), "Writing report instances to database.");
}

std::vector<domain::report_instance> report_instance_repository::read_latest(const context& ctx) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_instance_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
                       query_builder::order_by("id"_c);

    return query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading latest report instances");
}

std::vector<domain::report_instance>
report_instance_repository::read_latest(const context& ctx, const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report instance. " << "id: " << id;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_instance_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c == id && "valid_to"_c == max);

    return query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading latest report instance by id.");
}

std::vector<domain::report_instance>
report_instance_repository::read_latest_by_name(const context& ctx, const std::string& name) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report instance by name: " << name;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_instance_entity>> |
        query_builder::where("tenant_id"_c == tid && "name"_c == name && "valid_to"_c == max);

    // A key names a row of one party: another party can hold the same key, so
    // the lookup keeps the rows of the session's party when it has one. A
    // finder with a parent column is pinned to its parent's party already.
    auto found = query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading latest report instance by name.");
    if (const auto party = ctx.party_id(); party.has_value())
        std::erase_if(found, [&](const auto& row) { return row.party_id != *party; });
    return found;
}

std::vector<domain::report_instance>
report_instance_repository::read_latest_by_name(const context& ctx,
                                                const std::vector<std::string>& names) {
    if (names.empty())
        return {};
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (names.size() > chunk_size) {
        std::vector<domain::report_instance> all;
        for (std::size_t begin = 0; begin < names.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, names.size());
            auto part = read_latest_by_name(
                ctx, std::vector<std::string>(names.begin() + begin, names.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    ORES_LOG_SEV(lg(), debug) << "Reading latest report instances by name. Count: " << names.size();
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_instance_entity>> |
        query_builder::where("tenant_id"_c == tid && "name"_c.in(names) && "valid_to"_c == max);
    auto found = query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading latest report instances by name.");
    // The same party rule as the read of one key.
    if (const auto party = ctx.party_id(); party.has_value())
        std::erase_if(found, [&](const auto& row) { return row.party_id != *party; });
    return found;
}

std::vector<domain::report_instance>
report_instance_repository::read_any_by_name(const context& ctx, const std::string& name) {
    ORES_LOG_SEV(lg(), debug) << "Reading any report instance by name: " << name;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_instance_entity>> |
                       query_builder::where("tenant_id"_c == tid && "name"_c == name) |
                       query_builder::order_by("valid_from"_c.desc());

    auto found = query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading any report instance by name.");
    // A key names a row of one party, and another party of the tenant may hold
    // the same key, so the read keeps the session's party's rows. The filter
    // runs before the newest row is taken because the party column may be
    // null, and a null party means the row belongs to the whole tenant and
    // stays readable by every party, as the latest-by finder also has it.
    if (const auto party = ctx.party_id(); party.has_value())
        std::erase_if(found, [&](const auto& row) { return row.party_id != *party; });
    if (found.size() > 1)
        found.resize(1);
    return found;
}


std::vector<domain::report_instance> report_instance_repository::read_all(const context& ctx,
                                                                          const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading all report instance versions. " << "id: " << id;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_instance_entity>> |
                       query_builder::where("tenant_id"_c == tid && "id"_c == id) |
                       query_builder::order_by("version"_c.desc(), "valid_from"_c.desc());

    return query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
        ctx,
        query,
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading all report instance versions by id.");
}

std::optional<domain::report_instance> report_instance_repository::read_at_version(
    const context& ctx, const std::string& id, std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Reading report instance at version. " << "id: " << id
                              << " version: " << version;
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_instance_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c == id && "version"_c == version) |
        query_builder::limit(1);

    const auto entities =
        query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
            ctx,
            query,
            [](const auto& entities) { return report_instance_mapper::map(entities); },
            lg(),
            "Reading report instance at version.");

    if (entities.empty())
        return std::nullopt;
    return entities.front();
}


report_instance_repository::remove_status report_instance_repository::remove(
    const context& ctx, const std::string& id, std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing report instance. " << "id: " << id;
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
    const auto query = query_builder::delete_from<report_instance_entity> |
                       query_builder::where("tenant_id"_c == tid && "id"_c == id &&
                                            "valid_to"_c == max && "version"_c == expected);

    query_builder::execute_delete_query(
        ctx, query, lg(), "Removing report instance from database.");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(ctx, id).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void report_instance_repository::remove(const context& ctx, const std::string& id) {
    static_cast<void>(remove(ctx, id, std::nullopt));
}

std::vector<domain::report_instance> report_instance_repository::read_latest(
    const context& ctx,
    std::uint32_t offset,
    std::uint32_t limit,
    const ores::utility::domain::order& order,
    const std::optional<messaging::report_instances_filter>& filter,
    const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report instances with offset: " << offset
                              << " and limit: " << limit;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_instance_entity>> |
                       query_builder::where("tenant_id"_c == tid) | query_builder::offset(offset) |
                       query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<report_instance_entity,
                                                     domain::report_instance>(
        ctx,
        query,
        report_instance_list_order(order, {"id"}, false),
        query_builder::narrowed(query_builder::valid_at(as_of),
                                report_instance_filter_condition(filter)),
        [](const auto& entities) { return report_instance_mapper::map(entities); },
        lg(),
        "Reading latest report instances with pagination.");
}

std::uint32_t report_instance_repository::get_total_instance_count(
    const context& ctx,
    const std::optional<messaging::report_instances_filter>& filter,
    const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active report instance count";

    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_instance_entity>> |
                       query_builder::where("tenant_id"_c == tid);

    return query_builder::execute_count_query<report_instance_entity>(
        ctx,
        query,
        query_builder::narrowed(query_builder::valid_at(as_of),
                                report_instance_filter_condition(filter)),
        lg(),
        "Counting report instances");
}

std::vector<domain::report_instance>
report_instance_repository::read_latest(const context& ctx, const std::vector<std::string>& ids) {
    if (ids.empty())
        return {};
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (ids.size() > chunk_size) {
        std::vector<domain::report_instance> all;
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
        query_builder::read<std::vector<report_instance_entity>> |
        query_builder::where("tenant_id"_c == tid && "id"_c.in(ids) && "valid_to"_c == max);
    auto result =
        query_builder::execute_read_query<report_instance_entity, domain::report_instance>(
            ctx,
            query,
            [](const auto& entities) { return report_instance_mapper::map(entities); },
            lg(),
            "Reading latest report instances by ids.");
    return result;
}

void report_instance_repository::remove(const context& ctx, const std::vector<std::string>& ids) {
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
        query_builder::delete_from<report_instance_entity> |
        query_builder::where("tenant_id"_c == tid && "id"_c.in(ids) && "valid_to"_c == max);
    query_builder::execute_delete_query(ctx, query, lg(), "Batch removing report instances.");
}


std::vector<domain::report_instance> report_instance_repository::read_latest_by_definition_ids(
    const context& ctx, const std::vector<boost::uuids::uuid>& definition_ids) {
    if (definition_ids.empty())
        return {};

    ORES_LOG_SEV(lg(), debug) << "Reading the latest instance of " << definition_ids.size()
                              << " definition(s).";

    // One bound array rather than one parameter per id, so a party with a
    // hundred definitions is still one statement.
    std::string id_array("{");
    for (std::size_t i = 0; i < definition_ids.size(); ++i) {
        if (i > 0)
            id_array += ',';
        id_array += boost::uuids::to_string(definition_ids[i]);
    }
    id_array += '}';

    // The run that started last is the greatest started_at. A run cancelled or
    // skipped before it started has no started_at, so valid_from decides
    // between those, and NULLS LAST keeps a started run ahead of one that
    // never started. The tenant and the policy on the table narrow the scan
    // exactly as they do for the generated reads; no party is stated here.
    const auto rows = query_builder::execute_parameterized_string_query(
        ctx,
        "SELECT DISTINCT ON (definition_id) id::text"
        " FROM ores_reporting_report_instances_tbl"
        " WHERE tenant_id = $1::uuid"
        "   AND valid_to = ores_utility_infinity_timestamp_fn()"
        "   AND definition_id = ANY($2::uuid[])"
        " ORDER BY definition_id, started_at DESC NULLS LAST, valid_from DESC",
        {ctx.tenant_id().to_string(), id_array},
        lg(),
        "Reading the latest instance of each definition");

    if (rows.empty())
        return {};
    return read_latest(ctx, rows);
}

std::vector<report_instance_health_facts>
report_instance_repository::read_health_facts_by_instance_ids(
    const context& ctx, const std::vector<boost::uuids::uuid>& instance_ids) {
    if (instance_ids.empty())
        return {};

    ORES_LOG_SEV(lg(), debug) << "Reading the health facts of " << instance_ids.size()
                              << " run(s).";

    std::string id_array("{");
    for (std::size_t i = 0; i < instance_ids.size(); ++i) {
        if (i > 0)
            id_array += ',';
        id_array += boost::uuids::to_string(instance_ids[i]);
    }
    id_array += '}';

    // The runs and their errors are the caller's, so they are read under the
    // caller's tenant and the policy on each table decides what the session
    // may see. No party is stated here.
    const auto rows = query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT ri.id::text, coalesce(ri.fsm_state_id::text, ''), count(e.id)::text"
        " FROM ores_reporting_report_instances_tbl ri"
        " LEFT JOIN ores_reporting_report_error_events_tbl e"
        "   ON e.tenant_id = ri.tenant_id"
        "  AND e.report_instance_id = ri.id"
        "  AND e.severity = 'error'"
        " WHERE ri.tenant_id = $1::uuid"
        "   AND ri.valid_to = ores_utility_infinity_timestamp_fn()"
        "   AND ri.id = ANY($2::uuid[])"
        " GROUP BY ri.id, ri.fsm_state_id",
        {ctx.tenant_id().to_string(), id_array},
        lg(),
        "Reading the health facts of each run");

    std::vector<report_instance_health_facts> facts;
    std::vector<std::string> state_id_of;
    state_id_of.reserve(rows.size());
    std::string state_id_array("{");
    for (const auto& row : rows) {
        if (row.size() < 3 || !row[0] || !row[1] || !row[2])
            continue;
        report_instance_health_facts entry;
        entry.report_instance_id = boost::lexical_cast<boost::uuids::uuid>(*row[0]);
        entry.error_count = std::stoll(*row[2]);
        facts.push_back(std::move(entry));
        state_id_of.push_back(*row[1]);
        if (row[1]->empty())
            continue;
        if (state_id_array.size() > 1)
            state_id_array += ',';
        state_id_array += *row[1];
    }
    state_id_array += '}';

    if (facts.empty() || state_id_array == "{}")
        return facts;

    // The states are the system tenant's reference data, so they are read under
    // that tenant. The caller's tenant cannot see them at all, which is why
    // this read exists rather than the screen resolving a state id itself.
    const auto state_names = query_builder::execute_parameterized_multi_column_query(
        ctx.with_tenant(ores::utility::uuid::tenant_id::system(), ctx.actor()),
        "SELECT id::text, name"
        " FROM ores_dq_fsm_states_tbl"
        " WHERE id = ANY($1::uuid[])"
        "   AND valid_to = ores_utility_infinity_timestamp_fn()",
        {state_id_array},
        lg(),
        "Reading the lifecycle states of each run");

    std::map<std::string, std::string> name_of;
    for (const auto& row : state_names) {
        if (row.size() >= 2 && row[0] && row[1])
            name_of.emplace(*row[0], *row[1]);
    }

    for (std::size_t i = 0; i < facts.size(); ++i) {
        if (state_id_of[i].empty())
            continue;
        if (const auto it = name_of.find(state_id_of[i]); it != name_of.end())
            facts[i].state_name = it->second;
    }
    return facts;
}

}
