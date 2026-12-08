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
#include "ores.iam.core/repository/assistant_conversation_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.iam.api/domain/assistant_conversation.hpp"
#include "ores.iam.api/domain/assistant_conversation_json_io.hpp" // IWYU pragma: keep.
#include "ores.iam.core/repository/assistant_conversation_entity.hpp"
#include "ores.iam.core/repository/assistant_conversation_mapper.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

namespace ores::iam::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string assistant_conversation_repository::sql() {
    return query_builder::insert_statement_sql<assistant_conversation_entity>(lg());
}

bool assistant_conversation_repository::is_sortable(std::string_view field) {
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
assistant_conversation_list_order(const ores::utility::domain::order& order,
                                  std::initializer_list<std::string> default_columns,
                                  bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(
            default_columns, default_descending != order.descending, {"tenant_id", "id"});
    if (!assistant_conversation_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of assistant conversations cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order({order.field}, order.descending, {"tenant_id", "id"});
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool assistant_conversation_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // No version to state, so only a create needs to know whether a row exists.
    return claim.kind == precondition_kind::must_not_exist;
}

using assistant_conversation_rows_by_key =
    std::map<std::tuple<std::string, std::string>, std::vector<domain::assistant_conversation>>;

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
assistant_conversation_rows_by_key
assistant_conversation_current_rows(assistant_conversation_repository& repo,
                                    const ores::database::context& ctx,
                                    const std::vector<domain::assistant_conversation>& of) {
    std::vector<std::string> tenant_ids;
    tenant_ids.reserve(of.size());
    std::vector<std::string> ids;
    ids.reserve(of.size());
    for (const auto& row : of) {
        tenant_ids.push_back(row.tenant_id);
        ids.push_back(row.id);
    }
    assistant_conversation_rows_by_key current;
    for (auto& item : repo.read_latest(ctx, tenant_ids, ids))
        current[std::make_tuple(item.tenant_id, item.id)].push_back(std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::assistant_conversation>&
assistant_conversation_rows_of(const assistant_conversation_rows_by_key& current,
                               const domain::assistant_conversation& item) {
    static const std::vector<domain::assistant_conversation> none;
    const auto found = current.find(std::make_tuple(item.tenant_id, item.id));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
assistant_conversation_replace_claim(const std::vector<domain::assistant_conversation>& current) {
    if (current.empty())
        return {ores::utility::domain::precondition_kind::must_not_exist, std::nullopt};
    // No version column to state, so a replace names no claim at all; the
    // store replaces the row as it stands. A create over a live row is refused
    // when the claim is applied.
    return {ores::utility::domain::precondition_kind::any, std::nullopt};
}

/**
 * @brief The object with the claim's version stamped onto it.
 *
 * The caller passes the row the key names now whenever the claim reads it. A
 * claim the store cannot check is refused here rather than ignored.
 */
domain::assistant_conversation
assistant_conversation_apply_claim(const domain::assistant_conversation& v,
                                   const ores::utility::domain::precondition& claim,
                                   const std::vector<domain::assistant_conversation>& current) {
    using ores::utility::domain::precondition_kind;
    auto t = v;
    // No version column to state, so the claim is honoured by the read alone.
    if (claim.kind == precondition_kind::must_match_version)
        throw std::invalid_argument(
            "assistant_conversation_repository::write: this table keeps no version to match");
    if (claim.kind == precondition_kind::must_not_exist && !current.empty())
        throw std::invalid_argument(
            "assistant_conversation_repository::write: a current row already exists");
    return t;
}

}

void assistant_conversation_repository::write(const context& ctx,
                                              const domain::assistant_conversation& v) {
    write(ctx, v, assistant_conversation_replace_claim(read_latest(ctx, v.tenant_id, v.id)));
}

void assistant_conversation_repository::write(
    const context& ctx, const std::vector<domain::assistant_conversation>& v) {
    const auto current = assistant_conversation_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(
            assistant_conversation_replace_claim(assistant_conversation_rows_of(current, item)));
    write(ctx, v, claims);
}

void assistant_conversation_repository::write(const context& ctx,
                                              const domain::assistant_conversation& v,
                                              const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing conversation. " << "tenant_id: " << v.tenant_id
                              << " id: " << v.id;
    const auto t =
        assistant_conversation_apply_claim(v,
                                           claim,
                                           assistant_conversation_claim_reads_current(claim) ?
                                               read_latest(ctx, v.tenant_id, v.id) :
                                               std::vector<domain::assistant_conversation>{});
    query_builder::execute_write_op(
        ctx,
        query_builder::insert_or_replace(assistant_conversation_mapper::map(t)),
        lg(),
        "Writing conversation to database.");
}

void assistant_conversation_repository::write(
    const context& ctx,
    const std::vector<domain::assistant_conversation>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing assistant conversations. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "assistant_conversation_repository::write: one claim is needed for each row");
    std::vector<domain::assistant_conversation> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (assistant_conversation_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = assistant_conversation_current_rows(*this, ctx, to_read);
    std::vector<domain::assistant_conversation> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(assistant_conversation_apply_claim(
            v[i], claims[i], assistant_conversation_rows_of(current, v[i])));
    query_builder::execute_write_op(
        ctx,
        query_builder::insert_or_replace(assistant_conversation_mapper::map(batch)),
        lg(),
        "Writing assistant conversations to database.");
}

std::vector<domain::assistant_conversation>
assistant_conversation_repository::read_latest(const context& ctx) {
    const auto query = query_builder::read<std::vector<assistant_conversation_entity>> |
                       query_builder::order_by("tenant_id"_c, "id"_c);

    return query_builder::execute_read_query<assistant_conversation_entity,
                                             domain::assistant_conversation>(
        ctx,
        query,
        [](const auto& entities) { return assistant_conversation_mapper::map(entities); },
        lg(),
        "Reading latest assistant conversations");
}

std::vector<domain::assistant_conversation> assistant_conversation_repository::read_latest(
    const context& ctx, const std::string& tenant_id, const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest conversation. " << "tenant_id: " << tenant_id
                              << " id: " << id;
    const auto query = query_builder::read<std::vector<assistant_conversation_entity>> |
                       query_builder::where("tenant_id"_c == tenant_id && "id"_c == id);

    return query_builder::execute_read_query<assistant_conversation_entity,
                                             domain::assistant_conversation>(
        ctx,
        query,
        [](const auto& entities) { return assistant_conversation_mapper::map(entities); },
        lg(),
        "Reading latest conversation by tenant_id.");
}


std::vector<domain::assistant_conversation> assistant_conversation_repository::read_all(
    const context& ctx, const std::string& tenant_id, const std::string& id) {
    ORES_LOG_SEV(lg(), debug) << "Reading all conversation versions. " << "tenant_id: " << tenant_id
                              << " id: " << id;
    const auto query = query_builder::read<std::vector<assistant_conversation_entity>> |
                       query_builder::where("tenant_id"_c == tenant_id && "id"_c == id) |
                       query_builder::order_by("tenant_id"_c, "id"_c);

    return query_builder::execute_read_query<assistant_conversation_entity,
                                             domain::assistant_conversation>(
        ctx,
        query,
        [](const auto& entities) { return assistant_conversation_mapper::map(entities); },
        lg(),
        "Reading all conversation versions by tenant_id.");
}


assistant_conversation_repository::remove_status
assistant_conversation_repository::remove(const context& ctx,
                                          const std::string& tenant_id,
                                          const std::string& id,
                                          std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing conversation. " << "tenant_id: " << tenant_id
                              << " id: " << id;
    // The store keeps no version column, so a caller that stated a version
    // asked a question this table cannot answer.
    if (version)
        return remove_status::unsupported;
    const auto current = read_latest(ctx, tenant_id, id);
    if (current.empty())
        return remove_status::missing;
    const auto query = query_builder::delete_from<assistant_conversation_entity> |
                       query_builder::where("tenant_id"_c == tenant_id && "id"_c == id);

    query_builder::execute_delete_query(ctx, query, lg(), "Removing conversation from database.");
    return remove_status::removed;
}

void assistant_conversation_repository::remove(const context& ctx,
                                               const std::string& tenant_id,
                                               const std::string& id) {
    static_cast<void>(remove(ctx, tenant_id, id, std::nullopt));
}

std::vector<domain::assistant_conversation>
assistant_conversation_repository::read_latest(const context& ctx,
                                               std::uint32_t offset,
                                               std::uint32_t limit,
                                               const ores::utility::domain::order& order) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest assistant conversations with offset: " << offset
                              << " and limit: " << limit;
    const auto query = query_builder::read<std::vector<assistant_conversation_entity>> |
                       query_builder::offset(offset) | query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<assistant_conversation_entity,
                                                     domain::assistant_conversation>(
        ctx,
        query,
        assistant_conversation_list_order(order, {"tenant_id", "id"}, false),
        std::nullopt,
        [](const auto& entities) { return assistant_conversation_mapper::map(entities); },
        lg(),
        "Reading latest assistant conversations with pagination.");
}

std::uint32_t assistant_conversation_repository::get_total__count(const context& ctx) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active conversation count";

    const auto query = query_builder::read<std::vector<assistant_conversation_entity>>;

    return query_builder::execute_count_query<assistant_conversation_entity>(
        ctx, query, std::nullopt, lg(), "Counting assistant conversations");
}

std::vector<domain::assistant_conversation>
assistant_conversation_repository::read_latest(const context& ctx,
                                               const std::vector<std::string>& tenant_ids,
                                               const std::vector<std::string>& ids) {
    if (tenant_ids.empty() || ids.empty())
        return {};
    if (ids.size() != tenant_ids.size())
        throw std::invalid_argument("assistant_conversation_repository::read_latest: key column "
                                    "vectors must be the same length");
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (tenant_ids.size() > chunk_size) {
        std::vector<domain::assistant_conversation> all;
        for (std::size_t begin = 0; begin < tenant_ids.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, tenant_ids.size());
            auto part = read_latest(
                ctx,
                std::vector<std::string>(tenant_ids.begin() + begin, tenant_ids.begin() + end),
                std::vector<std::string>(ids.begin() + begin, ids.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    const auto query = query_builder::read<std::vector<assistant_conversation_entity>> |
                       query_builder::where("tenant_id"_c.in(tenant_ids) && "id"_c.in(ids));
    auto result = query_builder::execute_read_query<assistant_conversation_entity,
                                                    domain::assistant_conversation>(
        ctx,
        query,
        [](const auto& entities) { return assistant_conversation_mapper::map(entities); },
        lg(),
        "Reading latest assistant conversations by ids.");
    // Compound key: the query above is a per-column .in() cross-product
    // over-fetch (the query builder has no tuple IN), so filter down to the
    // exact requested key-tuples here.
    std::set<std::tuple<std::string, std::string>> requested;
    for (std::size_t i = 0; i < tenant_ids.size(); ++i)
        requested.emplace(tenant_ids[i], ids[i]);
    std::vector<domain::assistant_conversation> filtered;
    filtered.reserve(result.size());
    for (auto& item : result) {
        if (requested.contains(std::make_tuple(item.tenant_id, item.id)))
            filtered.push_back(std::move(item));
    }
    return filtered;
}

void assistant_conversation_repository::remove(const context& ctx,
                                               const std::vector<std::string>& tenant_ids,
                                               const std::vector<std::string>& ids) {
    // Compound key: a per-column .in() DELETE would be a cross-product
    // over-delete (rows outside the requested tuples), and a DELETE can't
    // be filtered after the fact like a read -- remove one tuple at a time.
    if (ids.size() != tenant_ids.size())
        throw std::invalid_argument("assistant_conversation_repository::remove: key column vectors "
                                    "must be the same length");
    for (std::size_t i = 0; i < tenant_ids.size(); ++i)
        remove(ctx, tenant_ids[i], ids[i]);
}


}
