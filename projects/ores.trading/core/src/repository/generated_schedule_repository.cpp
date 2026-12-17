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
#include "ores.trading.core/repository/generated_schedule_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.trading.api/domain/generated_schedule.hpp"
#include "ores.trading.api/domain/generated_schedule_json_io.hpp" // IWYU pragma: keep.
#include "ores.trading.api/messaging/generated_schedule_protocol.hpp"
#include "ores.trading.core/repository/generated_schedule_entity.hpp"
#include "ores.trading.core/repository/generated_schedule_mapper.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid_io.hpp>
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

namespace ores::trading::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string generated_schedule_repository::sql() {
    return query_builder::insert_statement_sql<generated_schedule_entity>(lg());
}

bool generated_schedule_repository::is_sortable(std::string_view field) {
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
generated_schedule_list_order(const ores::utility::domain::order& order,
                              std::initializer_list<std::string> default_columns,
                              bool default_descending) {
    if (order.field.empty())
        return query_builder::make_order(
            default_columns,
            default_descending != order.descending,
            {"trade_id", "owner_role", "owner_number", "generated_kind"});
    if (!generated_schedule_repository::is_sortable(order.field))
        throw std::invalid_argument("A list of generated schedules cannot be ordered by " +
                                    order.field + ".");
    return query_builder::make_order({order.field},
                                     order.descending,
                                     {"trade_id", "owner_role", "owner_number", "generated_kind"});
}

/*
 * The conditions the filter record sets. Every member is optional, and the
 * members a request sets must all hold.
 */
std::optional<query_builder::condition> generated_schedule_filter_condition(
    const std::optional<messaging::generated_schedules_filter>& filter) {
    if (!filter)
        return std::nullopt;
    std::vector<query_builder::condition> r;
    if (filter->trade_id)
        r.push_back(
            query_builder::equals("trade_id", query_builder::filter_value(*filter->trade_id)));
    if (filter->trade_id_one_of) {
        std::vector<query_builder::value> values;
        for (const auto& v : *filter->trade_id_one_of)
            values.push_back(query_builder::filter_value(v));
        r.push_back(query_builder::one_of("trade_id", std::move(values)));
    }
    return query_builder::all_of(std::move(r));
}

}

namespace {

/**
 * @brief Whether a claim is checked against the row its key names now.
 */
bool generated_schedule_claim_reads_current(const ores::utility::domain::precondition& claim) {
    using ores::utility::domain::precondition_kind;
    // The store checks a stated version itself. A claim of nothing still has
    // to state the version it replaces, so only that claim needs the row.
    return claim.kind == precondition_kind::any;
}

using generated_schedule_rows_by_key =
    std::map<std::tuple<std::string, std::string, std::string, std::string>,
             std::vector<domain::generated_schedule>>;

/**
 * @brief The current rows the objects name, by the text form of their key.
 *
 * One batch read for the set, so a batch checks its claims against one read
 * rather than one read per row.
 */
generated_schedule_rows_by_key
generated_schedule_current_rows(generated_schedule_repository& repo,
                                const ores::database::context& ctx,
                                const std::vector<domain::generated_schedule>& of) {
    std::vector<std::string> trade_ids;
    trade_ids.reserve(of.size());
    std::vector<std::string> owner_roles;
    owner_roles.reserve(of.size());
    std::vector<std::string> owner_numbers;
    owner_numbers.reserve(of.size());
    std::vector<std::string> generated_kinds;
    generated_kinds.reserve(of.size());
    for (const auto& row : of) {
        trade_ids.push_back(boost::uuids::to_string(row.trade_id));
        owner_roles.push_back(row.owner_role);
        owner_numbers.push_back(std::to_string(row.owner_number));
        generated_kinds.push_back(row.generated_kind);
    }
    generated_schedule_rows_by_key current;
    for (auto& item : repo.read_latest(ctx, trade_ids, owner_roles, owner_numbers, generated_kinds))
        current[std::make_tuple(boost::uuids::to_string(item.trade_id),
                                item.owner_role,
                                std::to_string(item.owner_number),
                                item.generated_kind)]
            .push_back(std::move(item));
    return current;
}

/**
 * @brief The current rows that the key of an object names, or none.
 */
const std::vector<domain::generated_schedule>&
generated_schedule_rows_of(const generated_schedule_rows_by_key& current,
                           const domain::generated_schedule& item) {
    static const std::vector<domain::generated_schedule> none;
    const auto found = current.find(std::make_tuple(boost::uuids::to_string(item.trade_id),
                                                    item.owner_role,
                                                    std::to_string(item.owner_number),
                                                    item.generated_kind));
    return found == current.end() ? none : found->second;
}

/**
 * @brief The claim a replace makes: the version the row carries now, or
 * that no row exists yet.
 */
ores::utility::domain::precondition
generated_schedule_replace_claim(const std::vector<domain::generated_schedule>& current) {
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
domain::generated_schedule
generated_schedule_apply_claim(const domain::generated_schedule& v,
                               const ores::utility::domain::precondition& claim,
                               const std::vector<domain::generated_schedule>& current) {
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

void generated_schedule_repository::write(const context& ctx, const domain::generated_schedule& v) {
    write(ctx,
          v,
          generated_schedule_replace_claim(read_latest(ctx,
                                                       boost::uuids::to_string(v.trade_id),
                                                       v.owner_role,
                                                       std::to_string(v.owner_number),
                                                       v.generated_kind)));
}

void generated_schedule_repository::write(const context& ctx,
                                          const std::vector<domain::generated_schedule>& v) {
    const auto current = generated_schedule_current_rows(*this, ctx, v);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(v.size());
    for (const auto& item : v)
        claims.push_back(
            generated_schedule_replace_claim(generated_schedule_rows_of(current, item)));
    write(ctx, v, claims);
}

void generated_schedule_repository::write(const context& ctx,
                                          const domain::generated_schedule& v,
                                          const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing generated schedule. " << "trade_id: " << v.trade_id
                              << " owner_role: " << v.owner_role
                              << " owner_number: " << v.owner_number
                              << " generated_kind: " << v.generated_kind;
    const auto t =
        generated_schedule_apply_claim(v,
                                       claim,
                                       generated_schedule_claim_reads_current(claim) ?
                                           read_latest(ctx,
                                                       boost::uuids::to_string(v.trade_id),
                                                       v.owner_role,
                                                       std::to_string(v.owner_number),
                                                       v.generated_kind) :
                                           std::vector<domain::generated_schedule>{});
    query_builder::execute_write_query(
        ctx, generated_schedule_mapper::map(t), lg(), "Writing generated schedule to database.");
}

void generated_schedule_repository::write(
    const context& ctx,
    const std::vector<domain::generated_schedule>& v,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing generated schedules. Count: " << v.size();
    if (claims.size() != v.size())
        throw std::invalid_argument(
            "generated_schedule_repository::write: one claim is needed for each row");
    std::vector<domain::generated_schedule> to_read;
    for (std::size_t i = 0; i < v.size(); ++i) {
        if (generated_schedule_claim_reads_current(claims[i]))
            to_read.push_back(v[i]);
    }
    const auto current = generated_schedule_current_rows(*this, ctx, to_read);
    std::vector<domain::generated_schedule> batch;
    batch.reserve(v.size());
    for (std::size_t i = 0; i < v.size(); ++i)
        batch.push_back(generated_schedule_apply_claim(
            v[i], claims[i], generated_schedule_rows_of(current, v[i])));
    query_builder::execute_write_query(ctx,
                                       generated_schedule_mapper::map(batch),
                                       lg(),
                                       "Writing generated schedules to database.");
}

std::vector<domain::generated_schedule>
generated_schedule_repository::read_latest(const context& ctx) {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<generated_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
        query_builder::order_by("trade_id"_c, "owner_role"_c, "owner_number"_c, "generated_kind"_c);

    return query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
        ctx,
        query,
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        lg(),
        "Reading latest generated schedules");
}

std::vector<domain::generated_schedule>
generated_schedule_repository::read_latest(const context& ctx,
                                           const std::string& trade_id,
                                           const std::string& owner_role,
                                           const std::string& owner_number,
                                           const std::string& generated_kind) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest generated schedule. " << "trade_id: " << trade_id
                              << " owner_role: " << owner_role << " owner_number: " << owner_number
                              << " generated_kind: " << generated_kind;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<generated_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                             "owner_role"_c == owner_role && "owner_number"_c == owner_number &&
                             "generated_kind"_c == generated_kind && "valid_to"_c == max);

    return query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
        ctx,
        query,
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        lg(),
        "Reading latest generated schedule by trade_id.");
}


std::vector<domain::generated_schedule>
generated_schedule_repository::read_all(const context& ctx,
                                        const std::string& trade_id,
                                        const std::string& owner_role,
                                        const std::string& owner_number,
                                        const std::string& generated_kind) {
    ORES_LOG_SEV(lg(), debug) << "Reading all generated schedule versions. "
                              << "trade_id: " << trade_id << " owner_role: " << owner_role
                              << " owner_number: " << owner_number
                              << " generated_kind: " << generated_kind;
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<generated_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                             "owner_role"_c == owner_role && "owner_number"_c == owner_number &&
                             "generated_kind"_c == generated_kind) |
        query_builder::order_by("version"_c.desc(), "valid_from"_c.desc());

    return query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
        ctx,
        query,
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        lg(),
        "Reading all generated schedule versions by trade_id.");
}

std::optional<domain::generated_schedule>
generated_schedule_repository::read_at_version(const context& ctx,
                                               const std::string& trade_id,
                                               const std::string& owner_role,
                                               const std::string& owner_number,
                                               const std::string& generated_kind,
                                               std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Reading generated schedule at version. "
                              << "trade_id: " << trade_id << " owner_role: " << owner_role
                              << " owner_number: " << owner_number
                              << " generated_kind: " << generated_kind << " version: " << version;
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<generated_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                             "owner_role"_c == owner_role && "owner_number"_c == owner_number &&
                             "generated_kind"_c == generated_kind && "version"_c == version) |
        query_builder::limit(1);

    const auto entities =
        query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
            ctx,
            query,
            [](const auto& entities) { return generated_schedule_mapper::map(entities); },
            lg(),
            "Reading generated schedule at version.");

    if (entities.empty())
        return std::nullopt;
    return entities.front();
}

std::vector<domain::generated_schedule> generated_schedule_repository::read_latest_by_trade_id(
    const context& ctx,
    const std::string& trade_id,
    std::uint32_t offset,
    std::uint32_t limit,
    const ores::utility::domain::order& order,
    const std::optional<messaging::generated_schedules_filter>& filter) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest generated schedules. trade_id: " << trade_id
                              << " offset: " << offset << " limit: " << limit;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                                            "valid_to"_c == max) |
                       query_builder::offset(offset) | query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<generated_schedule_entity,
                                                     domain::generated_schedule>(
        ctx,
        query,
        generated_schedule_list_order(
            order, {"trade_id", "owner_role", "owner_number", "generated_kind"}, false),
        generated_schedule_filter_condition(filter),
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        lg(),
        "Reading latest generated schedules by trade_id.");
}

std::uint32_t generated_schedule_repository::get_total_generated_schedule_count_by_trade_id(
    const context& ctx,
    const std::string& trade_id,
    const std::optional<messaging::generated_schedules_filter>& filter) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active generated schedules count. trade_id: "
                              << trade_id;
    static constexpr auto max = db_timestamp::max();

    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                                            "valid_to"_c == max);

    return query_builder::execute_count_query<generated_schedule_entity>(
        ctx,
        query,
        generated_schedule_filter_condition(filter),
        lg(),
        "Counting generated schedules by trade_id");
}


generated_schedule_repository::remove_status
generated_schedule_repository::remove(const context& ctx,
                                      const std::string& trade_id,
                                      const std::string& owner_role,
                                      const std::string& owner_number,
                                      const std::string& generated_kind,
                                      std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing generated schedule. " << "trade_id: " << trade_id
                              << " owner_role: " << owner_role << " owner_number: " << owner_number
                              << " generated_kind: " << generated_kind;
    const auto current = read_latest(ctx, trade_id, owner_role, owner_number, generated_kind);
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
        query_builder::delete_from<generated_schedule_entity> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c == trade_id &&
                             "owner_role"_c == owner_role && "owner_number"_c == owner_number &&
                             "generated_kind"_c == generated_kind && "valid_to"_c == max &&
                             "version"_c == expected);

    query_builder::execute_delete_query(
        ctx, query, lg(), "Removing generated schedule from database.");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(ctx, trade_id, owner_role, owner_number, generated_kind).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void generated_schedule_repository::remove(const context& ctx,
                                           const std::string& trade_id,
                                           const std::string& owner_role,
                                           const std::string& owner_number,
                                           const std::string& generated_kind) {
    static_cast<void>(
        remove(ctx, trade_id, owner_role, owner_number, generated_kind, std::nullopt));
}

std::vector<domain::generated_schedule> generated_schedule_repository::read_latest(
    const context& ctx,
    std::uint32_t offset,
    std::uint32_t limit,
    const ores::utility::domain::order& order,
    const std::optional<messaging::generated_schedules_filter>& filter,
    const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest generated schedules with offset: " << offset
                              << " and limit: " << limit;
    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid) | query_builder::offset(offset) |
                       query_builder::limit(limit);

    return query_builder::execute_ordered_read_query<generated_schedule_entity,
                                                     domain::generated_schedule>(
        ctx,
        query,
        generated_schedule_list_order(
            order, {"trade_id", "owner_role", "owner_number", "generated_kind"}, false),
        query_builder::narrowed(query_builder::valid_at(as_of),
                                generated_schedule_filter_condition(filter)),
        [](const auto& entities) { return generated_schedule_mapper::map(entities); },
        lg(),
        "Reading latest generated schedules with pagination.");
}

std::uint32_t generated_schedule_repository::get_total_generated_schedule_count(
    const context& ctx,
    const std::optional<messaging::generated_schedules_filter>& filter,
    const std::optional<std::string>& as_of) {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active generated schedule count";

    const auto tid = ctx.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<generated_schedule_entity>> |
                       query_builder::where("tenant_id"_c == tid);

    return query_builder::execute_count_query<generated_schedule_entity>(
        ctx,
        query,
        query_builder::narrowed(query_builder::valid_at(as_of),
                                generated_schedule_filter_condition(filter)),
        lg(),
        "Counting generated schedules");
}

std::vector<domain::generated_schedule>
generated_schedule_repository::read_latest(const context& ctx,
                                           const std::vector<std::string>& trade_ids,
                                           const std::vector<std::string>& owner_roles,
                                           const std::vector<std::string>& owner_numbers,
                                           const std::vector<std::string>& generated_kinds) {
    if (trade_ids.empty() || owner_roles.empty() || owner_numbers.empty() ||
        generated_kinds.empty())
        return {};
    if (owner_roles.size() != trade_ids.size() || owner_numbers.size() != trade_ids.size() ||
        generated_kinds.size() != trade_ids.size())
        throw std::invalid_argument("generated_schedule_repository::read_latest: key column "
                                    "vectors must be the same length");
    // Every key is a bind and the store's bind count is finite, so a larger
    // key set is read one chunk at a time.
    constexpr std::size_t chunk_size = 1000;
    if (trade_ids.size() > chunk_size) {
        std::vector<domain::generated_schedule> all;
        for (std::size_t begin = 0; begin < trade_ids.size(); begin += chunk_size) {
            const auto end = std::min(begin + chunk_size, trade_ids.size());
            auto part = read_latest(
                ctx,
                std::vector<std::string>(trade_ids.begin() + begin, trade_ids.begin() + end),
                std::vector<std::string>(owner_roles.begin() + begin, owner_roles.begin() + end),
                std::vector<std::string>(owner_numbers.begin() + begin,
                                         owner_numbers.begin() + end),
                std::vector<std::string>(generated_kinds.begin() + begin,
                                         generated_kinds.begin() + end));
            all.insert(all.end(),
                       std::make_move_iterator(part.begin()),
                       std::make_move_iterator(part.end()));
        }
        return all;
    }
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<generated_schedule_entity>> |
        query_builder::where("tenant_id"_c == tid && "trade_id"_c.in(trade_ids) &&
                             "owner_role"_c.in(owner_roles) && "owner_number"_c.in(owner_numbers) &&
                             "generated_kind"_c.in(generated_kinds) && "valid_to"_c == max);
    auto result =
        query_builder::execute_read_query<generated_schedule_entity, domain::generated_schedule>(
            ctx,
            query,
            [](const auto& entities) { return generated_schedule_mapper::map(entities); },
            lg(),
            "Reading latest generated schedules by ids.");
    // Compound key: the query above is a per-column .in() cross-product
    // over-fetch (the query builder has no tuple IN), so filter down to the
    // exact requested key-tuples here.
    std::set<std::tuple<std::string, std::string, std::string, std::string>> requested;
    for (std::size_t i = 0; i < trade_ids.size(); ++i)
        requested.emplace(trade_ids[i], owner_roles[i], owner_numbers[i], generated_kinds[i]);
    std::vector<domain::generated_schedule> filtered;
    filtered.reserve(result.size());
    for (auto& item : result) {
        if (requested.contains(std::make_tuple(boost::uuids::to_string(item.trade_id),
                                               item.owner_role,
                                               std::to_string(item.owner_number),
                                               item.generated_kind)))
            filtered.push_back(std::move(item));
    }
    return filtered;
}

void generated_schedule_repository::remove(const context& ctx,
                                           const std::vector<std::string>& trade_ids,
                                           const std::vector<std::string>& owner_roles,
                                           const std::vector<std::string>& owner_numbers,
                                           const std::vector<std::string>& generated_kinds) {
    // Compound key: a per-column .in() DELETE would be a cross-product
    // over-delete (rows outside the requested tuples), and a DELETE can't
    // be filtered after the fact like a read -- remove one tuple at a time.
    if (owner_roles.size() != trade_ids.size() || owner_numbers.size() != trade_ids.size() ||
        generated_kinds.size() != trade_ids.size())
        throw std::invalid_argument(
            "generated_schedule_repository::remove: key column vectors must be the same length");
    for (std::size_t i = 0; i < trade_ids.size(); ++i)
        remove(ctx, trade_ids[i], owner_roles[i], owner_numbers[i], generated_kinds[i]);
}


}
