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
#include "ores.reporting.core/repository/report_member_repository.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/helpers.hpp"
#include "ores.reporting.api/domain/report_member.hpp"
#include "ores.reporting.api/domain/report_member_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.core/repository/report_member_entity.hpp"
#include "ores.reporting.core/repository/report_member_mapper.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace ores::reporting::repository {

namespace query_builder = ores::database::query_builder;
using namespace ores::database::query_builder::literals;
using namespace ores::logging;
using namespace ores::database::repository;

std::string report_member_repository::sql() {
    return query_builder::insert_statement_sql<report_member_entity>(lg());
}

report_member_repository::report_member_repository(const context& ctx)
    : ctx_(ctx) {}

namespace {

/**
 * @brief The key of a link in the text form the store compares it in.
 */
std::pair<std::string, std::string> report_member_pair_of(const domain::report_member& v) {
    return {boost::uuids::to_string(v.composite_definition_id),
            boost::uuids::to_string(v.member_definition_id)};
}

/**
 * @brief The claim a replace makes, from the rows the key names now: the
 * version the row carries, or that no row exists yet.
 */
ores::utility::domain::precondition
report_member_replace_claim_of(const std::vector<domain::report_member>& current) {
    if (current.empty())
        return {ores::utility::domain::precondition_kind::must_not_exist, std::nullopt};
    return {ores::utility::domain::precondition_kind::must_match_version,
            static_cast<std::uint32_t>(current.front().version)};
}

/**
 * @brief The object with the claim's version stamped onto it.
 *
 * The caller passes the rows the key names now whenever the claim is any.
 */
domain::report_member report_member_apply_claim(const domain::report_member& v,
                                                const ores::utility::domain::precondition& claim,
                                                const std::vector<domain::report_member>& current) {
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

/**
 * @brief The current rows the key of an object names, or none.
 */
const std::vector<domain::report_member>&
report_member_rows_of(const report_member_repository::rows_by_pair& current,
                      const domain::report_member& v) {
    static const std::vector<domain::report_member> none;
    const auto found = current.find(report_member_pair_of(v));
    return found == current.end() ? none : found->second;
}

}

report_member_repository::rows_by_pair
report_member_repository::read_current(const std::vector<domain::report_member>& of) {
    rows_by_pair current;
    static constexpr auto max = db_timestamp::max();
    // Every key is a bind and the store's bind count is finite, so a larger
    // set is read one part at a time.
    constexpr std::size_t part_size = 1000;
    for (std::size_t begin = 0; begin < of.size(); begin += part_size) {
        const auto end = std::min(begin + part_size, of.size());
        std::set<std::pair<std::string, std::string>> requested;
        std::set<std::string> left_set;
        std::set<std::string> right_set;
        for (std::size_t i = begin; i < end; ++i) {
            auto pair = report_member_pair_of(of[i]);
            left_set.insert(pair.first);
            right_set.insert(pair.second);
            requested.insert(std::move(pair));
        }
        const std::vector<std::string> lefts(left_set.begin(), left_set.end());
        const std::vector<std::string> rights(right_set.begin(), right_set.end());
        const auto tid = ctx_.tenant_id().to_string();
        const auto query =
            query_builder::read<std::vector<report_member_entity>> |
            query_builder::where("tenant_id"_c == tid && "composite_definition_id"_c.in(lefts) &&
                                 "member_definition_id"_c.in(rights) && "valid_to"_c == max);
        auto rows = query_builder::execute_read_query<report_member_entity, domain::report_member>(
            ctx_,
            query,
            [](const auto& entities) { return report_member_mapper::map(entities); },
            lg(),
            "Reading current report members by key.");
        // The query matches every left with every right, so a row outside the
        // requested pairs is dropped here.
        for (auto& row : rows) {
            auto pair = report_member_pair_of(row);
            if (requested.contains(pair))
                current[std::move(pair)].push_back(std::move(row));
        }
    }
    return current;
}

ores::utility::domain::precondition
report_member_repository::replace_claim(const domain::report_member& v) {
    return report_member_replace_claim_of(
        read_latest(v.composite_definition_id, v.member_definition_id));
}

void report_member_repository::write(const domain::report_member& report_member) {
    write(report_member, replace_claim(report_member));
}

void report_member_repository::write(const std::vector<domain::report_member>& report_members) {
    // One read for the set, so a batch states its claims from one read rather
    // than one read per row.
    const auto current = read_current(report_members);
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(report_members.size());
    for (const auto& item : report_members)
        claims.push_back(report_member_replace_claim_of(report_member_rows_of(current, item)));
    write(report_members, claims);
}

void report_member_repository::write(const domain::report_member& report_member,
                                     const ores::utility::domain::precondition& claim) {
    ORES_LOG_SEV(lg(), debug) << "Writing report member to database: "
                              << report_member.composite_definition_id << "/"
                              << report_member.member_definition_id;
    const auto current =
        claim.kind == ores::utility::domain::precondition_kind::any ?
            read_latest(report_member.composite_definition_id, report_member.member_definition_id) :
            std::vector<domain::report_member>{};
    const auto t = report_member_apply_claim(report_member, claim, current);
    query_builder::execute_write_query(
        ctx_, report_member_mapper::map(t), lg(), "writing report member to database");
}

void report_member_repository::write(
    const std::vector<domain::report_member>& report_members,
    const std::vector<ores::utility::domain::precondition>& claims) {
    ORES_LOG_SEV(lg(), debug) << "Writing report members to database. Count: "
                              << report_members.size();
    if (claims.size() != report_members.size())
        throw std::invalid_argument(
            "report_member_repository::write: one claim is needed for each row");
    std::vector<domain::report_member> to_read;
    for (std::size_t i = 0; i < report_members.size(); ++i) {
        if (claims[i].kind == ores::utility::domain::precondition_kind::any)
            to_read.push_back(report_members[i]);
    }
    const auto current = read_current(to_read);
    std::vector<domain::report_member> batch;
    batch.reserve(report_members.size());
    for (std::size_t i = 0; i < report_members.size(); ++i)
        batch.push_back(report_member_apply_claim(
            report_members[i], claims[i], report_member_rows_of(current, report_members[i])));
    query_builder::execute_write_query(
        ctx_, report_member_mapper::map(batch), lg(), "writing report members to database");
}

std::vector<domain::report_member> report_member_repository::read_latest() {
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx_.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_member_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
                       query_builder::order_by("composite_definition_id"_c, "member_role"_c);

    return query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report members");
}

std::vector<domain::report_member> report_member_repository::read_latest(std::uint32_t offset,
                                                                         std::uint32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report members with offset: " << offset
                              << " and limit: " << limit;
    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx_.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_member_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max) |
                       query_builder::order_by("composite_definition_id"_c, "member_role"_c) |
                       query_builder::offset(offset) | query_builder::limit(limit);

    return query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report members (paginated).");
}

std::vector<domain::report_member>
report_member_repository::read_latest(const boost::uuids::uuid& composite_definition_id,
                                      const boost::uuids::uuid& member_definition_id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report member. " << composite_definition_id << "/"
                              << member_definition_id;

    static constexpr auto max = db_timestamp::max();
    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    const auto member_definition_id_str = boost::uuids::to_string(member_definition_id);
    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_member_entity>> |
        query_builder::where(
            "tenant_id"_c == tid && "composite_definition_id"_c == composite_definition_id_str &&
            "member_definition_id"_c == member_definition_id_str && "valid_to"_c == max);

    return query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report member by key.");
}

std::uint32_t report_member_repository::get_total_report_member_count() {
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active report members count";
    static constexpr auto max = db_timestamp::max();

    const auto tid = ctx_.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_member_entity>> |
                       query_builder::where("tenant_id"_c == tid && "valid_to"_c == max);

    const auto count = query_builder::execute_count_query<report_member_entity>(
        ctx_, query, std::nullopt, lg(), "Counting report members");
    ORES_LOG_SEV(lg(), debug) << "Total active report members count: " << count;
    return count;
}

std::vector<domain::report_member> report_member_repository::read_latest_by_composite_definition(
    const boost::uuids::uuid& composite_definition_id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report members. Composite Definition: "
                              << composite_definition_id;

    static constexpr auto max = db_timestamp::max();
    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_member_entity>> |
        query_builder::where("tenant_id"_c == tid &&
                             "composite_definition_id"_c == composite_definition_id_str &&
                             "valid_to"_c == max) |
        query_builder::order_by("member_role"_c);

    auto rows = query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report members by composite_definition.");

    return rows;
}

std::vector<domain::report_member> report_member_repository::read_latest_by_member_definition(
    const boost::uuids::uuid& member_definition_id) {
    ORES_LOG_SEV(lg(), debug) << "Reading latest report members. Member Definition: "
                              << member_definition_id;

    static constexpr auto max = db_timestamp::max();
    const auto member_definition_id_str = boost::uuids::to_string(member_definition_id);
    const auto tid = ctx_.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_member_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "member_definition_id"_c == member_definition_id_str &&
                                            "valid_to"_c == max) |
                       query_builder::order_by("composite_definition_id"_c);

    auto rows = query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report members by member_definition.");

    return rows;
}

std::vector<domain::report_member> report_member_repository::read_latest_by_composite_definition(
    const boost::uuids::uuid& composite_definition_id, std::uint32_t offset, std::uint32_t limit) {
    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    ORES_LOG_SEV(lg(), debug) << "Reading latest report members. Composite Definition: "
                              << composite_definition_id << " offset: " << offset
                              << " limit: " << limit;

    static constexpr auto max = db_timestamp::max();
    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_member_entity>> |
        query_builder::where("tenant_id"_c == tid &&
                             "composite_definition_id"_c == composite_definition_id_str &&
                             "valid_to"_c == max) |
        query_builder::order_by("member_role"_c) | query_builder::offset(offset) |
        query_builder::limit(limit);

    auto rows = query_builder::execute_read_query<report_member_entity, domain::report_member>(
        ctx_,
        query,
        [](const auto& entities) { return report_member_mapper::map(entities); },
        lg(),
        "Reading latest report members by composite_definition (paginated).");

    return rows;
}

std::uint32_t report_member_repository::get_total_report_member_count_by_composite_definition(
    const boost::uuids::uuid& composite_definition_id) {
    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    ORES_LOG_SEV(lg(), debug)
        << "Retrieving total active report members count. Composite Definition: "
        << composite_definition_id;
    static constexpr auto max = db_timestamp::max();

    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::read<std::vector<report_member_entity>> |
        query_builder::where("tenant_id"_c == tid &&
                             "composite_definition_id"_c == composite_definition_id_str &&
                             "valid_to"_c == max);

    const auto count = query_builder::execute_count_query<report_member_entity>(
        ctx_, query, std::nullopt, lg(), "Counting report members");
    ORES_LOG_SEV(lg(), debug) << "Total active report members count by composite_definition: "
                              << count;
    return count;
}

std::uint32_t report_member_repository::get_total_report_member_count_by_member_definition(
    const boost::uuids::uuid& member_definition_id) {
    const auto member_definition_id_str = boost::uuids::to_string(member_definition_id);
    ORES_LOG_SEV(lg(), debug) << "Retrieving total active report members count. Member Definition: "
                              << member_definition_id;
    static constexpr auto max = db_timestamp::max();

    const auto tid = ctx_.tenant_id().to_string();
    const auto query = query_builder::read<std::vector<report_member_entity>> |
                       query_builder::where("tenant_id"_c == tid &&
                                            "member_definition_id"_c == member_definition_id_str &&
                                            "valid_to"_c == max);

    const auto count = query_builder::execute_count_query<report_member_entity>(
        ctx_, query, std::nullopt, lg(), "Counting report members");
    ORES_LOG_SEV(lg(), debug) << "Total active report members count by member_definition: "
                              << count;
    return count;
}

void report_member_repository::remove(const boost::uuids::uuid& composite_definition_id,
                                      const boost::uuids::uuid& member_definition_id) {
    static_cast<void>(remove(composite_definition_id, member_definition_id, std::nullopt));
}

report_member_repository::remove_status
report_member_repository::remove(const boost::uuids::uuid& composite_definition_id,
                                 const boost::uuids::uuid& member_definition_id,
                                 std::optional<std::uint32_t> version) {
    ORES_LOG_SEV(lg(), debug) << "Removing report member from database: " << composite_definition_id
                              << "/" << member_definition_id;

    const auto current = read_latest(composite_definition_id, member_definition_id);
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
    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    const auto member_definition_id_str = boost::uuids::to_string(member_definition_id);
    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::delete_from<report_member_entity> |
        query_builder::where("tenant_id"_c == tid &&
                             "composite_definition_id"_c == composite_definition_id_str &&
                             "member_definition_id"_c == member_definition_id_str &&
                             "valid_to"_c == max && "version"_c == expected);

    query_builder::execute_delete_query(ctx_, query, lg(), "removing report member from database");
    // The delete reports no affected-row count, so the row is read back: a row
    // still open after the statement means the store refused the removal, and
    // the caller hears "conflicting" rather than "removed".
    if (!read_latest(composite_definition_id, member_definition_id).empty())
        return remove_status::conflicting;
    return remove_status::removed;
}

void report_member_repository::remove(
    const std::vector<boost::uuids::uuid>& composite_definition_ids,
    const std::vector<boost::uuids::uuid>& member_definition_ids) {
    // A junction's key is the pair of columns, and a per-column .in() DELETE
    // would be a cross-product over-delete (rows outside the requested pairs),
    // so each pair is removed on its own.
    if (composite_definition_ids.size() != member_definition_ids.size())
        throw std::invalid_argument(
            "report_member_repository::remove: key column vectors must be the same length");
    for (std::size_t i = 0; i < composite_definition_ids.size(); ++i)
        static_cast<void>(
            remove(composite_definition_ids[i], member_definition_ids[i], std::nullopt));
}

void report_member_repository::remove_by_composite_definition(
    const boost::uuids::uuid& composite_definition_id) {
    ORES_LOG_SEV(lg(), debug) << "Removing all report members from database: "
                              << composite_definition_id;

    const auto composite_definition_id_str = boost::uuids::to_string(composite_definition_id);
    const auto tid = ctx_.tenant_id().to_string();
    const auto query =
        query_builder::delete_from<report_member_entity> |
        query_builder::where("tenant_id"_c == tid &&
                             "composite_definition_id"_c == composite_definition_id_str);

    query_builder::execute_delete_query(
        ctx_, query, lg(), "removing all report members from database");
}


}
