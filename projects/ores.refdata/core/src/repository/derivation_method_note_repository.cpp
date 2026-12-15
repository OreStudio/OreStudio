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
#include "ores.refdata.core/repository/derivation_method_note_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.refdata.api/domain/derivation_method_note.hpp"
#include "ores.refdata.api/domain/derivation_method_note_json_io.hpp" // IWYU pragma: keep.
#include "ores.refdata.core/repository/derivation_method_note_entity.hpp"
#include "ores.refdata.core/repository/derivation_method_note_mapper.hpp"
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

namespace ores::refdata::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string derivation_method_note_repository::sql() {
    return query_builder::insert_statement_sql<derivation_method_note_entity>(lg());
}

bool derivation_method_note_repository::is_sortable(std::string_view field) {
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
derivation_method_note_list_order(const ores::utility::domain::order& order,
                                  std::initializer_list<std::string> default_columns,
                                  bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(default_columns,
                                         default_descending != order.descending,
                                         {"derivation_kind", "method_version"});
    if (!derivation_method_note_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of derivation method notes cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order(
        {order.field}, order.descending, {"derivation_kind", "method_version"});
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool derivation_method_note_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // The store checks a stated version itself. A claim of nothing still has
    // to state the version it replaces, so only that claim needs the row.
    return claim.kind == precondition_kind::any;
}

using derivation_method_note_rows_by_key =
    std::map<std::tuple<std::string, std::string>, std::vector<domain::derivation_method_note>>;

/**
 * @brief The rows a claim states: the caller's own, and none of the shared ones.
 *
 * The read admits the system tenant's rows beside the caller's. A claim is about
 * the row this write replaces, and that row is one the caller owns; taking the
 * system tenant's version would make the store refuse a write the caller is
 * entitled to make.
 */
std::vector<domain::derivation_method_note>
derivation_method_note_claim_rows(const ores::database::context& ctx,
                                  std::vector<domain::derivation_method_note> rows) {
    const auto tid = ctx.tenant_id();
    std::erase_if(rows, [&](const auto& row) { return row.tenant_id != tid; });
    return rows;
}

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
derivation_method_note_rows_by_key
derivation_method_note_current_rows(derivation_method_note_repository& repo,
                                    const ores::database::context& ctx,
                                    const std::vector<domain::derivation_method_note>& of) {
    std::vector<std::string> derivation_kinds;
    derivation_kinds.reserve(of.size());
    std::vector<std::string> method_versions;
    method_versions.reserve(of.size());
    for (const auto& row : of) {
        derivation_kinds.push_back(row.derivation_kind);
        method_versions.push_back(std::to_string(row.method_version));
    }
    derivation_method_note_rows_by_key current;
    for (auto& item : derivation_method_note_claim_rows(
             ctx, repo.read_latest(ctx, derivation_kinds, method_versions)))
        current[std::make_tuple(item.derivation_kind, std::to_string(item.method_version))]
            .push_back(std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::derivation_method_note>&
derivation_method_note_rows_of(const derivation_method_note_rows_by_key& current,
                               const domain::derivation_method_note& item) {
    static const std::vector<domain::derivation_method_note> none;
    const auto found =
        current.find(std::make_tuple(item.derivation_kind, std::to_string(item.method_version)));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
derivation_method_note_replace_claim(const std::vector<domain::derivation_method_note>& current) {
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
domain::derivation_method_note
derivation_method_note_apply_claim(const domain::derivation_method_note& v,
                                   const ores::utility::domain::precondition& claim,
                                   const std::vector<domain::derivation_method_note>& current) {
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

void derivation_method_note_repository::write(const context& ctx,
                                              const domain::derivation_method_note& v) {
    write(ctx,
          v,
          derivation_method_note_replace_claim(derivation_method_note_claim_rows(
              ctx, read_latest(ctx, v.derivation_kind, std::to_string(v.method_version)))));
}

void derivation_method_note_repository::write(
    const context& ctx, const std::vector<domain::derivation_method_note>& v) {
    const auto current = derivation_method_note_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(
            derivation_method_note_replace_claim(derivation_method_note_rows_of(current, item)));
    write(ctx, v, claims);
}

void derivation_method_note_repository::write(const context& ctx,
                                              const domain::derivation_method_note& v,
                                              const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing derivation method note. "
                              << "derivation_kind: " << v.derivation_kind
                              << " method_version: " << v.method_version;
    const auto t = derivation_method_note_apply_claim(
        v,
        claim,
        derivation_method_note_claim_reads_current(claim) ?
            derivation_method_note_claim_rows(
                ctx, read_latest(ctx, v.derivation_kind, std::to_string(v.method_version))) :
            std::vector<domain::derivation_method_note>{});
    query_builder::execute_write_query(ctx,
                                       derivation_method_note_mapper::map(t),
                                       lg(),
                                       "Writing derivation method note to database.");
}

void derivation_method_note_repository::write(
    const context& ctx,
    const std::vector<domain::derivation_method_note>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing derivation method notes. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "derivation_method_note_repository::write: one claim is needed for each row");
    std::vector<domain::derivation_method_note> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (derivation_method_note_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = derivation_method_note_current_rows(*this, ctx, to_read);
    std::vector<domain::derivation_method_note> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(derivation_method_note_apply_claim(
            v[i], claims[i], derivation_method_note_rows_of(current, v[i])));
    query_builder::execute_write_query(ctx,
                                       derivation_method_note_mapper::map(batch),
                                       lg(),
                                       "Writing derivation method notes to database.");
}

std::vector<domain::derivation_method_note>
derivation_method_note_repository::read_latest(const context& ctx) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query = query_builder::read<std::vector<derivation_method_note_entity>> |
                       query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys) &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("derivation_kind"_c, "method_version"_c);

    return query_builder::execute_read_query<derivation_method_note_entity,
                                             domain::derivation_method_note>(
        ctx,
        query,
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading latest derivation method notes");
}

std::vector<domain::derivation_method_note> derivation_method_note_repository::read_latest(
    const context& ctx, const std::string& derivation_kind, const std::string& method_version) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest derivation method note. "
                              << "derivation_kind: " << derivation_kind
                              << " method_version: " << method_version;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query =
        query_builder::read<std::vector<derivation_method_note_entity>> |
        query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys) &&
                             "derivation_kind"_c == derivation_kind &&
                             "method_version"_c == method_version && "valid_to"_c == max);

    return query_builder::execute_read_query<derivation_method_note_entity,
                                             domain::derivation_method_note>(
        ctx,
        query,
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading latest derivation method note by derivation_kind.");
}


std::vector<domain::derivation_method_note> derivation_method_note_repository::read_all(
    const context& ctx, const std::string& derivation_kind, const std::string& method_version) {
    ORES_LOG_SEV(lg(), debug) << "Reading all derivation method note versions. "
                              << "derivation_kind: " << derivation_kind
                              << " method_version: " << method_version;
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query = query_builder::read<std::vector<derivation_method_note_entity>> |
                       query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys) &&
                                            "derivation_kind"_c == derivation_kind &&
                                            "method_version"_c == method_version) |
                       query_builder::order_by("version"_c.desc(), "valid_from"_c.desc());

    return query_builder::execute_read_query<derivation_method_note_entity,
                                             domain::derivation_method_note>(
        ctx,
        query,
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading all derivation method note versions by derivation_kind.");
}

std::optional<domain::derivation_method_note>
derivation_method_note_repository::read_at_version(const context& ctx,
                                                   const std::string& derivation_kind,
                                                   const std::string& method_version,
                                                   std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Reading derivation method note at version. "
                              << "derivation_kind: " << derivation_kind
                              << " method_version: " << method_version << " version: " << version;
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query =
        query_builder::read<std::vector<derivation_method_note_entity>> |
        query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys) &&
                             "derivation_kind"_c == derivation_kind &&
                             "method_version"_c == method_version && "version"_c == version) |
        query_builder::limit(1);

    const auto entities = query_builder::execute_read_query<derivation_method_note_entity,
                                                            domain::derivation_method_note>(
        ctx,
        query,
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading derivation method note at version.");

    if (entities.empty())
        return std::nullopt;
    return entities.front();
}

derivation_method_note_repository::remove_status
derivation_method_note_repository::remove(const context& ctx,
                                          const std::string& derivation_kind,
                                          const std::string& method_version,
                                          std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing derivation method note. "
                              << "derivation_kind: " << derivation_kind
                              << " method_version: " << method_version;
    const auto current = read_latest(ctx, derivation_kind, method_version);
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
    const auto query =
        query_builder::delete_from<derivation_method_note_entity> |
        query_builder::where("tenant_id"_c == tid && "derivation_kind"_c == derivation_kind &&
                             "method_version"_c == method_version && "valid_to"_c == max &&
                             "version"_c == expected);

    query_builder::execute_delete_query(
        ctx, query, lg(), "Removing derivation method note from database.");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(ctx, derivation_kind, method_version).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void derivation_method_note_repository::remove(const context& ctx,
                                               const std::string& derivation_kind,
                                               const std::string& method_version) {
    static_cast<void>(remove(ctx, derivation_kind, method_version, std::nullopt));
}

std::vector<domain::derivation_method_note>
derivation_method_note_repository::read_latest(const context& ctx,
                                               std::uint32_t offset,
                                               std::uint32_t limit,
                                               const ores::utility::domain::order& order,
                                               const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest derivation method notes with offset: " << offset
                              << " and limit: " << limit;
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query = query_builder::read<std::vector<derivation_method_note_entity>> |
                       query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys)) |
                       query_builder::offset(offset) | query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<derivation_method_note_entity,
                                                     domain::derivation_method_note>(
        ctx,
        query,
        derivation_method_note_list_order(order, {"derivation_kind", "method_version"}, false),
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading latest derivation method notes with pagination.");
}

std::uint32_t
derivation_method_note_repository::get_total_note_count(const context& ctx,
                                                        const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active derivation method note count";

    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query = query_builder::read<std::vector<derivation_method_note_entity>> |
                       query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys));

    return query_builder::execute_count_query<derivation_method_note_entity>(
        ctx,
        query,
        query_builder::narrowed(query_builder::valid_at(as_of), std::nullopt),
        lg(),
        "Counting derivation method notes");
}

std::vector<domain::derivation_method_note>
derivation_method_note_repository::read_latest(const context& ctx,
                                               const std::vector<std::string>& derivation_kinds,
                                               const std::vector<std::string>& method_versions) {
    if (derivation_kinds.empty() || method_versions.empty())
        return {};
    if (method_versions.size() != derivation_kinds.size())
        throw std::invalid_argument("derivation_method_note_repository::read_latest: key column "
                                    "vectors must be the same length");
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (derivation_kinds.size() > chunk_size) {
        std::vector<domain::derivation_method_note> all;
        for (std::size_t begin = 0; begin < derivation_kinds.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, derivation_kinds.size());
            auto part = read_latest(ctx,
                                    std::vector<std::string>(derivation_kinds.begin() + begin,
                                                             derivation_kinds.begin() + end),
                                    std::vector<std::string>(method_versions.begin() + begin,
                                                             method_versions.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    static const std::string sys(ores::database::service::tenant_context::system_tenant_id);
    const auto query =
        query_builder::read<std::vector<derivation_method_note_entity>> |
        query_builder::where(("tenant_id"_c == tid || "tenant_id"_c == sys) &&
                             "derivation_kind"_c.in(derivation_kinds) &&
                             "method_version"_c.in(method_versions) && "valid_to"_c == max);
    auto result = query_builder::execute_read_query<derivation_method_note_entity,
                                                    domain::derivation_method_note>(
        ctx,
        query,
        [](const auto& entities) { return derivation_method_note_mapper::map(entities); },
        lg(),
        "Reading latest derivation method notes by ids.");
    // Compound key: the query above is a per-column .in() cross-product
    // over-fetch (the query builder has no tuple IN), so filter down to the
    // exact requested key-tuples here.
    std::set<std::tuple<std::string, std::string>> requested;
    for (std::size_t i = 0; i < derivation_kinds.size(); ++i)
        requested.emplace(derivation_kinds[i], method_versions[i]);
    std::vector<domain::derivation_method_note> filtered;
    filtered.reserve(result.size());
    for (auto& item : result) {
        if (requested.contains(
                std::make_tuple(item.derivation_kind, std::to_string(item.method_version))))
            filtered.push_back(std::move(item));
    }
    return filtered;
}

void derivation_method_note_repository::remove(const context& ctx,
                                               const std::vector<std::string>& derivation_kinds,
                                               const std::vector<std::string>& method_versions) {
    // Compound key: a per-column .in() DELETE would be a cross-product
    // over-delete (rows outside the requested tuples), and a DELETE can't
    // be filtered after the fact like a read -- remove one tuple at a time.
    if (method_versions.size() != derivation_kinds.size())
        throw std::invalid_argument("derivation_method_note_repository::remove: key column vectors "
                                    "must be the same length");
    for (std::size_t i = 0; i < derivation_kinds.size(); ++i)
        remove(ctx, derivation_kinds[i], method_versions[i]);
}


}
