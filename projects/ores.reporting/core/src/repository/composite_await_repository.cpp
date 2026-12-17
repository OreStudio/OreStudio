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
#include "ores.reporting.core/repository/composite_await_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.reporting.api/domain/composite_await.hpp"
#include "ores.reporting.api/domain/composite_await_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.core/repository/composite_await_entity.hpp"
#include "ores.reporting.core/repository/composite_await_mapper.hpp"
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

std::string composite_await_repository::sql() {
    return query_builder::insert_statement_sql<composite_await_entity>(lg());
}

bool composite_await_repository::is_sortable(std::string_view field) {
    const std::initializer_list<std::string_view> sortable = {};
    return std::ranges::find(sortable, field) != sortable.end();
}

namespace {

/*
 * The order a page is read in. An empty field is the default order, which
 * the stated direction reverses; any other field must be sortable, because
 * the service refuses the rest before it reaches the store.
 */
query_builder::order composite_await_list_order(const ores::utility::domain::order& order,
                                                std::initializer_list<std::string> default_columns,
                                                bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(
            default_columns, default_descending != order.descending, {"composite_instance_id"});
    if (!composite_await_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of composite awaits cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order({order.field}, order.descending, {"composite_instance_id"});
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool composite_await_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // The store checks a stated version itself. A claim of nothing still has
    // to state the version it replaces, so only that claim needs the row.
    return claim.kind == precondition_kind::any;
}

using composite_await_rows_by_key =
    std::map<std::tuple<std::string>, std::vector<domain::composite_await>>;

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
composite_await_rows_by_key
composite_await_current_rows(composite_await_repository& repo,
                             const ores::database::context& ctx,
                             const std::vector<domain::composite_await>& of) {
    std::vector<std::string> composite_instance_ids;
    composite_instance_ids.reserve(of.size());
    for (const auto& row : of) {
        composite_instance_ids.push_back(boost::uuids::to_string(row.composite_instance_id));
    }
    composite_await_rows_by_key current;
    for (auto& item : repo.read_latest(ctx, composite_instance_ids))
        current[std::make_tuple(boost::uuids::to_string(item.composite_instance_id))].push_back(
            std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::composite_await>&
composite_await_rows_of(const composite_await_rows_by_key& current,
                        const domain::composite_await& item) {
    static const std::vector<domain::composite_await> none;
    const auto found =
        current.find(std::make_tuple(boost::uuids::to_string(item.composite_instance_id)));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
composite_await_replace_claim(const std::vector<domain::composite_await>& current) {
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
domain::composite_await
composite_await_apply_claim(const domain::composite_await& v,
                            const ores::utility::domain::precondition& claim,
                            const std::vector<domain::composite_await>& current) {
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

void composite_await_repository::write(const context& ctx, const domain::composite_await& v) {
    write(ctx,
          v,
          composite_await_replace_claim(
              read_latest(ctx, boost::uuids::to_string(v.composite_instance_id))));
}

void composite_await_repository::write(const context& ctx,
                                       const std::vector<domain::composite_await>& v) {
    const auto current = composite_await_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(composite_await_replace_claim(composite_await_rows_of(current, item)));
    write(ctx, v, claims);
}

void composite_await_repository::write(const context& ctx,
                                       const domain::composite_await& v,
                                       const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing await. "
                              << "composite_instance_id: " << v.composite_instance_id;
    const auto t = composite_await_apply_claim(
        v,
        claim,
        composite_await_claim_reads_current(claim) ?
            read_latest(ctx, boost::uuids::to_string(v.composite_instance_id)) :
            std::vector<domain::composite_await>{});
    query_builder::execute_write_query(
        ctx, composite_await_mapper::map(t), lg(), "Writing await to database.");
}

void composite_await_repository::write(
    const context& ctx,
    const std::vector<domain::composite_await>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing composite awaits. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "composite_await_repository::write: one claim is needed for each row");
    std::vector<domain::composite_await> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (composite_await_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = composite_await_current_rows(*this, ctx, to_read);
    std::vector<domain::composite_await> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(
            composite_await_apply_claim(v[i], claims[i], composite_await_rows_of(current, v[i])));
    query_builder::execute_write_query(
        ctx, composite_await_mapper::map(batch), lg(), "Writing composite awaits to database.");
}

std::vector<domain::composite_await> composite_await_repository::read_latest(const context& ctx) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
                       query_builder::order_by("composite_instance_id"_c);

    return query_builder::execute_read_query<composite_await_entity, domain::composite_await>(
        ctx,
        query,
        [](const auto& entities) { return composite_await_mapper::map(entities); },
        lg(),
        "Reading latest composite awaits");
}

std::vector<domain::composite_await>
composite_await_repository::read_latest(const context& ctx,
                                        const std::string& composite_instance_id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest await. "
                              << "composite_instance_id: " << composite_instance_id;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c == composite_instance_id &&
                                            "valid_to"_c == max);

    return query_builder::execute_read_query<composite_await_entity, domain::composite_await>(
        ctx,
        query,
        [](const auto& entities) { return composite_await_mapper::map(entities); },
        lg(),
        "Reading latest await by composite_instance_id.");
}


std::vector<domain::composite_await>
composite_await_repository::read_all(const context& ctx, const std::string& composite_instance_id) {
    ORES_LOG_SEV(lg(), debug) << "Reading all await versions. "
                              << "composite_instance_id: " << composite_instance_id;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c == composite_instance_id) |
                       query_builder::order_by("version"_c.desc(), "valid_from"_c.desc());

    return query_builder::execute_read_query<composite_await_entity, domain::composite_await>(
        ctx,
        query,
        [](const auto& entities) { return composite_await_mapper::map(entities); },
        lg(),
        "Reading all await versions by composite_instance_id.");
}

std::optional<domain::composite_await> composite_await_repository::read_at_version(
    const context& ctx, const std::string& composite_instance_id, std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Reading await at version. "
                              << "composite_instance_id: " << composite_instance_id
                              << " version: " << version;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c == composite_instance_id &&
                                            "version"_c == version) |
                       query_builder::limit(1);

    const auto entities =
        query_builder::execute_read_query<composite_await_entity, domain::composite_await>(
            ctx,
            query,
            [](const auto& entities) { return composite_await_mapper::map(entities); },
            lg(),
            "Reading await at version.");

    if (entities.empty())
        return std::nullopt;
    return entities.front();
}

composite_await_repository::remove_status
composite_await_repository::remove(const context& ctx,
                                   const std::string& composite_instance_id,
                                   std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing await. "
                              << "composite_instance_id: " << composite_instance_id;
    const auto current = read_latest(ctx, composite_instance_id);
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
    const auto query = query_builder::delete_from<composite_await_entity> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c == composite_instance_id &&
                                            "valid_to"_c == max && "version"_c == expected);

    query_builder::execute_delete_query(ctx, query, lg(), "Removing await from database.");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(ctx, composite_instance_id).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void composite_await_repository::remove(const context& ctx,
                                        const std::string& composite_instance_id) {
    static_cast<void>(remove(ctx, composite_instance_id, std::nullopt));
}

std::vector<domain::composite_await>
composite_await_repository::read_latest(const context& ctx,
                                        std::uint32_t offset,
                                        std::uint32_t limit,
                                        const ores::utility::domain::order& order,
                                        const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest composite awaits with offset: " << offset
                              << " and limit: " << limit;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid) | query_builder::offset(offset) |
                       query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<composite_await_entity,
                                                     domain::composite_await>(
        ctx,
        query,
        composite_await_list_order(order, {"composite_instance_id"}, false),
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        [](const auto& entities) { return composite_await_mapper::map(entities); },
        lg(),
        "Reading latest composite awaits with pagination.");
}

std::uint32_t
composite_await_repository::get_total__count(const context& ctx,
                                             const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active await count";

    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid);

    return query_builder::execute_count_query<composite_await_entity>(
        ctx,
        query,
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        lg(),
        "Counting composite awaits");
}

std::vector<domain::composite_await>
composite_await_repository::read_latest(const context& ctx,
                                        const std::vector<std::string>& composite_instance_ids) {
    if (composite_instance_ids.empty())
        return {};
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (composite_instance_ids.size() > chunk_size) {
        std::vector<domain::composite_await> all;
        for (std::size_t begin = 0; begin < composite_instance_ids.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, composite_instance_ids.size());
            auto part = read_latest(ctx,
                                    std::vector<std::string>(composite_instance_ids.begin() + begin,
                                                             composite_instance_ids.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<composite_await_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c.in(composite_instance_ids) &&
                                            "valid_to"_c == max);
    auto result =
        query_builder::execute_read_query<composite_await_entity, domain::composite_await>(
            ctx,
            query,
            [](const auto& entities) { return composite_await_mapper::map(entities); },
            lg(),
            "Reading latest composite awaits by ids.");
    return result;
}

void composite_await_repository::remove(const context& ctx,
                                        const std::vector<std::string>& composite_instance_ids) {
    // A batch of nothing addresses no row, so there is nothing to delete. The
    // query builder renders an empty key list as an empty IN (), which the
    // server refuses as a syntax error; the read overloads answer the empty
    // case the same way. The compound branch above is left alone: it loops, so
    // it already removes nothing, and its length check still refuses an
    // asymmetric pair.
    if (composite_instance_ids.empty())
        return;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::delete_from<composite_await_entity> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "composite_instance_id"_c.in(composite_instance_ids) &&
                                            "valid_to"_c == max);
    query_builder::execute_delete_query(ctx, query, lg(), "Batch removing composite awaits.");
}


}
