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
#include "ores.vault.core/repository/secret_browse_repository.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include <string>
#include <vector>

namespace ores::vault::repository {

using namespace ores::logging;
using ores::database::query_builder::execute_parameterized_multi_column_query;
using ores::database::query_builder::execute_parameterized_string_query;

namespace {

/**
 * @brief The where clause both reads share: one tenant, the rows current now,
 * and a name at or below one path.
 *
 * The path is a parameter and the match is =^@=, the server's own starts-with,
 * so a name that carries a label's punctuation and a name that carries an
 * underscore are both read as themselves: a pattern match would treat them as
 * wildcards.
 */
constexpr std::string_view at_or_below = R"(
    tenant_id = $2::uuid
    and valid_to = ores_utility_infinity_timestamp_fn()
    and name ^@ $1)";

}

std::vector<folder_summary> secret_browse_repository::read_child_folders(const context& ctx,
                                                                         const std::string& path) {
    ORES_LOG_SEV(lg(), debug) << "Reading the folders below " << path;

    // The first segment of what follows the path is the folder, and a row with
    // no separator there is a secret at this level and not a folder.
    const std::string sql = R"(
        select $1 || split_part(substr(name, length($1) + 1), '/', 1) || '/' as folder,
               count(*)::text as secrets
        from ores_vault_secrets_tbl
        where)" + std::string(at_or_below) +
                            R"(
          and position('/' in substr(name, length($1) + 1)) > 0
        group by 1
        order by 1)";

    const auto rows = execute_parameterized_multi_column_query(
        ctx, sql, {path, ctx.tenant_id().to_string()}, lg(), "Reading the folders below a path");

    std::vector<folder_summary> folders;
    folders.reserve(rows.size());
    for (const auto& row : rows) {
        // A folder whose path or count the statement could not answer is one the
        // screen cannot walk into, and a listing that hides it silently is worse
        // than one that says so.
        if (row.size() < 2 || !row[0] || !row[1]) {
            ORES_LOG_SEV(lg(), error) << "Leaving out a folder below " << path
                                      << ": its path or count came back empty";
            continue;
        }
        folders.push_back(folder_summary{.path = *row[0], .secrets = std::stoi(*row[1])});
    }
    return folders;
}

std::vector<browsed_secret> secret_browse_repository::read_secrets_at(const context& ctx,
                                                                      const std::string& path,
                                                                      std::int32_t offset,
                                                                      std::int32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Reading the secrets at " << path;

    // The instant is stated as text because this statement answers text, and in
    // the wire's own shape: a date, a space, a time, six fractional digits and
    // Z, which is what the codec writes and the screens parse. A second
    // rendering of the instant (an ISO 8601 T, or milliseconds) is a string the
    // browser refuses.
    const std::string sql = R"(
        select id::text,
               name,
               owner,
               coalesce(description, ''),
               key_version::text,
               modified_by,
               to_char(valid_from at time zone 'UTC',
                       'YYYY-MM-DD HH24:MI:SS.US"Z"'),
               labels::text
        from ores_vault_secrets_tbl
        where)" + std::string(at_or_below) +
                            R"(
          and position('/' in substr(name, length($1) + 1)) = 0
        order by name
        limit $3::int
        offset $4::int)";

    const auto rows = execute_parameterized_multi_column_query(
        ctx,
        sql,
        {path, ctx.tenant_id().to_string(), std::to_string(limit), std::to_string(offset)},
        lg(),
        "Reading the secrets at a path");

    std::vector<browsed_secret> secrets;
    secrets.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() < 8 || !row[0] || !row[1] || !row[2] || !row[4] || !row[5] || !row[6] ||
            !row[7]) {
            ORES_LOG_SEV(lg(), error) << "Leaving a secret out of the listing of " << path
                                      << ": a column it answers with came back empty";
            continue;
        }
        secrets.push_back(browsed_secret{.id = *row[0],
                                         .name = *row[1],
                                         .owner = *row[2],
                                         .description = row[3] ? *row[3] : std::string(),
                                         .key_version = std::stoi(*row[4]),
                                         .modified_by = *row[5],
                                         .written_at = *row[6],
                                         .labels = *row[7]});
    }
    return secrets;
}

std::int32_t secret_browse_repository::count_secrets_at(const context& ctx,
                                                        const std::string& path) {
    ORES_LOG_SEV(lg(), debug) << "Counting the secrets at " << path;

    const std::string sql = R"(
        select count(*)::text
        from ores_vault_secrets_tbl
        where)" + std::string(at_or_below) +
                            R"(
          and position('/' in substr(name, length($1) + 1)) = 0)";

    const auto rows = execute_parameterized_string_query(
        ctx, sql, {path, ctx.tenant_id().to_string()}, lg(), "Counting the secrets at a path");
    return rows.empty() ? 0 : std::stoi(rows.front());
}

}
