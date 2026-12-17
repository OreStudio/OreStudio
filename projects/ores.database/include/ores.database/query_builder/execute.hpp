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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_DATABASE_QUERY_BUILDER_EXECUTE_HPP
#define ORES_DATABASE_QUERY_BUILDER_EXECUTE_HPP

#include "ores.database/domain/context_transact.hpp"
#include "ores.database/export.hpp"
#include "ores.database/pq/result.hpp"
#include "ores.database/pq/store_error.hpp"
#include "ores.database/query_builder/query.hpp"
#include "ores.database/repository/entity_write_observer.hpp"
#include "ores.database/repository/repository_exception.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include <boost/exception/exception.hpp>
#include <boost/throw_exception.hpp>
#include <chrono>
#include <cstdint>
#include <format>
#include <optional>
#include <string>
#include <type_traits>
#include <utility>
#include <vector>

/*
 * How a generated repository's queries run: each call is one transaction on
 * the context's libpq pool, or runs on the transaction of the unit of work the
 * context is bound to. A statement whose text is fixed is prepared once per
 * connection; one whose text varies with a list or a request's filter runs
 * unnamed. A store error reaches the caller as a repository_exception.
 */
namespace ores::database::query_builder {

namespace detail {

/**
 * @brief The SQL with each '?' replaced by $1, $2, ... in order.
 */
ORES_DATABASE_EXPORT std::string numbered(const std::string& sql);

/**
 * @brief The prepared statement for a fixed text, one for the process.
 */
ORES_DATABASE_EXPORT const pq::fixed_statement& prepared(const std::string& sql);

/**
 * @brief Runs one statement in a transaction and returns its result.
 */
ORES_DATABASE_EXPORT pq::result run(pq::transaction& tx,
                                    const std::string& sql,
                                    const std::vector<pq::param>& params,
                                    bool variadic);

[[noreturn]] ORES_DATABASE_EXPORT void refused(const pq::store_error& e, logging::logger_t& lg);

ORES_DATABASE_EXPORT void finished(logging::logger_t& lg,
                                   const std::string& what,
                                   std::size_t rows,
                                   std::chrono::steady_clock::time_point began);

template <typename Entity>
const std::string& table() {
    static const std::string t = std::string(Entity::schema) + "." + Entity::tablename;
    return t;
}

template <typename Entity>
const std::string& select_list() {
    static const std::string list = [] {
        std::string out;
        Entity::columns().apply([&](const auto&... b) {
            (([&] {
                 std::string column(b.name);
                 // A column the row holds as text is asked for as text, so
                 // the binary format never describes a type the layer has no
                 // codec for.
                 if constexpr (std::remove_cvref_t<decltype(b)>::as_text)
                     column += "::text";
                 out += (out.empty() ? "" : ", ") + column;
             }()),
             ...);
        });
        return out;
    }();
    return list;
}

template <typename Entity>
const std::string& insert_sql(bool replace) {
    static const auto build = [](bool upsert) {
        std::string names, values, keys, sets;
        Entity::columns().apply([&](const auto&... b) {
            (([&] {
                 // A store-filled column is left out, so the table's default
                 // states it before the row is routed to a chunk. It is still
                 // read back, so the select list keeps it.
                 if constexpr (std::remove_cvref_t<decltype(b)>::store_filled)
                     return;
                 const std::string n(b.name);
                 names += (names.empty() ? "" : ", ") + n;
                 values += values.empty() ? "?" : ", ?";
                 if (b.key)
                     keys += (keys.empty() ? "" : ", ") + n;
                 else
                     sets += (sets.empty() ? "" : ", ") + n + " = excluded." + n;
             }()),
             ...);
        });
        std::string sql =
            "insert into " + table<Entity>() + " (" + names + ") values (" + values + ")";
        if (upsert)
            sql += " on conflict (" + keys + ") do update set " + sets;
        return numbered(sql);
    };
    static const std::string plain = build(false);
    static const std::string upsert = build(true);
    return replace ? upsert : plain;
}

template <typename Entity>
std::vector<pq::param> row_params(const Entity& e) {
    std::vector<pq::param> out;
    Entity::columns().apply([&](const auto&... b) {
        (([&] {
             // The insert statement leaves a store-filled column out, so no
             // parameter is stated for it.
             if constexpr (std::remove_cvref_t<decltype(b)>::store_filled)
                 return;
             if constexpr (std::remove_cvref_t<decltype(b)>::as_text)
                 out.push_back(pq::to_text(e.*(b.member)));
             else
                 out.push_back(pq::encode_param(e.*(b.member)));
         }()),
         ...);
    });
    return out;
}

/**
 * @brief An entity whose table is written through its generated write
 * function rather than by INSERT.
 */
template <typename Entity>
concept writes_through_function = requires { Entity::write_function; };

/**
 * @brief Whether a column is one the write function receives.
 *
 * The validity window is the store's: the write function stamps it, as the
 * insert trigger does, so the client never states it.
 */
template <typename Binding>
bool write_function_takes(const Binding& b) {
    return !Binding::store_filled && b.name != "valid_from" && b.name != "valid_to";
}

template <typename Entity>
const std::string& write_function_sql() {
    static const std::string sql = [] {
        std::string args;
        int n = 0;
        Entity::columns().apply([&](const auto&... b) {
            (([&] {
                 using binding = std::remove_cvref_t<decltype(b)>;
                 using member =
                     std::remove_cvref_t<decltype(std::declval<const Entity&>().*(b.member))>;
                 // A column held as a string travels as text[], and the write
                 // function casts it to the column's type.
                 static_assert(!binding::as_text || std::is_same_v<member, std::string>,
                               "a column held as text travels as text[] only from a string");
                 if (write_function_takes(b))
                     args += (args.empty() ? "p_" : ", p_") + std::string(b.name) + " => $" +
                             std::to_string(++n);
             }()),
             ...);
        });
        return "select action, row_count from " + std::string(Entity::write_function) + "(" + args +
               ")";
    }();
    return sql;
}

/**
 * @brief The rows as one array per column, in the order write_function_sql
 * names them.
 */
template <typename Entity>
std::vector<pq::param> column_arrays(const std::vector<Entity>& rows) {
    std::vector<pq::param> out;
    Entity::columns().apply([&](const auto&... b) {
        (([&] {
             if (!write_function_takes(b))
                 return;
             using member =
                 std::remove_cvref_t<decltype(std::declval<const Entity&>().*(b.member))>;
             std::vector<member> column;
             column.reserve(rows.size());
             for (const auto& r : rows)
                 column.push_back(r.*(b.member));
             out.push_back(pq::encode_param(column));
         }()),
         ...);
    });
    return out;
}

template <typename Entity>
std::vector<Entity> entity_rows(const pq::result& r) {
    std::vector<Entity> out(static_cast<std::size_t>(r.rows()));
    for (int row = 0; row < r.rows(); ++row) {
        int column = 0;
        Entity::columns().apply([&](const auto&... b) {
            (([&] {
                 using member_type = std::remove_cvref_t<decltype(out[0].*(b.member))>;
                 auto& cell = out[static_cast<std::size_t>(row)].*(b.member);
                 // A column held as text is read through the text form, so
                 // the member may keep a type the database does not store.
                 if constexpr (std::remove_cvref_t<decltype(b)>::as_text)
                     cell = pq::from_text<member_type>(r, row, column);
                 else
                     cell = pq::read<member_type>(r, row, column);
                 ++column;
             }()),
             ...);
        });
    }
    return out;
}

inline std::string order_sql(const order& o) {
    std::string sql;
    for (const auto& item : o) {
        sql += sql.empty() ? " order by " : ", ";
        sql += item.column;
        if (item.desc)
            sql += " desc";
    }
    return sql;
}

template <typename Entity>
condition select_sql(const std::optional<condition>& filter,
                     const order& sorting,
                     std::optional<std::uint32_t> max_rows,
                     std::optional<std::uint32_t> skip) {
    condition c{"select " + select_list<Entity>() + " from " + table<Entity>(), {}};
    if (filter) {
        c.sql += " where " + filter->sql;
        c.params = filter->params;
        c.variadic = filter->variadic;
    }
    c.sql += order_sql(sorting);
    if (max_rows) {
        c.sql += " limit ?";
        c.params.push_back(pq::encode_param(static_cast<std::int64_t>(*max_rows)));
    }
    if (skip) {
        c.sql += " offset ?";
        c.params.push_back(pq::encode_param(static_cast<std::int64_t>(*skip)));
    }
    return c;
}

template <typename Entity>
std::vector<Entity> select(const context& ctx, const condition& statement) {
    return database::transact(ctx, [&](pq::transaction& tx) {
        return entity_rows<Entity>(
            run(tx, numbered(statement.sql), statement.params, statement.variadic));
    });
}

}

/**
 * @brief Runs one statement of hand-written SQL, numbered $1.. already, with
 * text parameters, and returns every row as text, a missing value as nothing.
 *
 * The statement runs on the transaction of the unit of work the context is
 * bound to, or in a transaction of its own on a pooled connection. A failure
 * throws repository_exception with the server's SQLSTATE.
 */
ORES_DATABASE_EXPORT std::vector<std::vector<std::optional<std::string>>>
execute_parameterized_multi_column_query(const context& ctx,
                                         const std::string& sql,
                                         const std::vector<std::optional<std::string>>& params,
                                         logging::logger_t& lg,
                                         const std::string& operation_desc);

/**
 * @brief Runs hand-written SQL with text parameters and returns the first
 * column of each row, leaving out a row whose first column is missing.
 */
ORES_DATABASE_EXPORT std::vector<std::string>
execute_parameterized_string_query(const context& ctx,
                                   const std::string& sql,
                                   const std::vector<std::string>& params,
                                   logging::logger_t& lg,
                                   const std::string& operation_desc);

/**
 * @brief The same, for SQL with no parameters.
 */
ORES_DATABASE_EXPORT std::vector<std::vector<std::optional<std::string>>>
execute_raw_multi_column_query(const context& ctx,
                               const std::string& sql,
                               logging::logger_t& lg,
                               const std::string& operation_desc);

/**
 * @brief The first column of each row, for SQL with no parameters.
 */
ORES_DATABASE_EXPORT std::vector<std::string>
execute_raw_string_query(const context& ctx,
                         const std::string& sql,
                         logging::logger_t& lg,
                         const std::string& operation_desc);

/**
 * @brief Runs hand-written SQL with text parameters for its effect.
 */
ORES_DATABASE_EXPORT void execute_parameterized_command(const context& ctx,
                                                        const std::string& sql,
                                                        const std::vector<std::string>& params,
                                                        logging::logger_t& lg,
                                                        const std::string& operation_desc);

/**
 * @brief The same, for SQL with no parameters.
 */
ORES_DATABASE_EXPORT void execute_raw_command(const context& ctx,
                                              const std::string& sql,
                                              logging::logger_t& lg,
                                              const std::string& operation_desc);

/**
 * @brief The text of the insert a repository writes, for its sql().
 */
template <typename Entity>
std::string insert_statement_sql(logging::logger_t&) {
    return detail::insert_sql<Entity>(false);
}

template <typename Entity, typename Domain, typename Mapper>
std::vector<Domain> execute_read_query(const context& ctx,
                                       const read_query<Entity>& query,
                                       Mapper&& mapper,
                                       logging::logger_t& lg,
                                       const std::string& operation_desc) {
    using namespace ores::logging;
    ORES_LOG_SEV(lg, debug) << operation_desc << ".";
    const auto began = std::chrono::steady_clock::now();
    try {
        const auto rows = detail::select<Entity>(
            ctx,
            detail::select_sql<Entity>(query.filter, query.sorting, query.max_rows, query.skip));
        detail::finished(lg, operation_desc, rows.size(), began);
        return std::forward<Mapper>(mapper)(rows);
    } catch (const pq::store_error& e) {
        detail::refused(e, lg);
    }
}

template <typename Entity, typename Domain, typename Mapper>
std::vector<Domain> execute_ordered_read_query(const context& ctx,
                                               const read_query<Entity>& query,
                                               order sorting,
                                               std::optional<condition> filter,
                                               Mapper&& mapper,
                                               logging::logger_t& lg,
                                               const std::string& operation_desc) {
    using namespace ores::logging;
    ORES_LOG_SEV(lg, debug) << operation_desc << ".";
    const auto began = std::chrono::steady_clock::now();
    std::optional<condition> where = query.filter;
    if (filter)
        where = where ? std::move(*where) && std::move(*filter) : std::move(*filter);
    auto statement = detail::select_sql<Entity>(
        where, sorting.empty() ? query.sorting : sorting, query.max_rows, query.skip);
    statement.variadic = true;
    try {
        const auto rows = detail::select<Entity>(ctx, statement);
        detail::finished(lg, operation_desc, rows.size(), began);
        return std::forward<Mapper>(mapper)(rows);
    } catch (const pq::store_error& e) {
        detail::refused(e, lg);
    }
}

template <typename Entity>
std::uint32_t execute_count_query(const context& ctx,
                                  const read_query<Entity>& query,
                                  std::optional<condition> filter,
                                  logging::logger_t& lg,
                                  const std::string& operation_desc) {
    using namespace ores::logging;
    ORES_LOG_SEV(lg, debug) << operation_desc << ".";
    std::optional<condition> where = query.filter;
    if (filter)
        where = where ? std::move(*where) && std::move(*filter) : std::move(*filter);
    condition statement{"select count(*) from " + detail::table<Entity>(), {}, true};
    if (where) {
        statement.sql += " where " + where->sql;
        statement.params = where->params;
    }
    try {
        return database::transact(ctx, [&](pq::transaction& tx) {
            const auto r = detail::run(tx, detail::numbered(statement.sql), statement.params, true);
            return static_cast<std::uint32_t>(pq::read<std::int64_t>(r, 0, 0));
        });
    } catch (const pq::store_error& e) {
        detail::refused(e, lg);
    }
}

template <typename Entity>
void execute_write_op(const context& ctx,
                      const write_query<Entity>& query,
                      logging::logger_t& lg,
                      const std::string& operation_desc) {
    using namespace ores::logging;
    ORES_LOG_SEV(lg, debug) << operation_desc << ".";
    if (query.rows.empty())
        return;
    try {
        database::transact(ctx, [&](pq::transaction& tx) {
            if constexpr (detail::writes_through_function<Entity>) {
                detail::run(tx,
                            detail::write_function_sql<Entity>(),
                            detail::column_arrays(query.rows),
                            false);
                return;
            }
            const auto& statement = detail::prepared(detail::insert_sql<Entity>(query.replace));
            pq::transaction::batch b;
            for (const auto& row : query.rows)
                b.add(statement, detail::row_params(row));
            tx.run(b);
        });
    } catch (const pq::store_error& e) {
        detail::refused(e, lg);
    }
    ORES_LOG_SEV(lg, debug) << "Finished " << operation_desc << ".";
}

/**
 * @brief Inserts rows, and observes each one when its entity has a write
 * observer.
 *
 * The observation is one unit with the write. A context bound to a unit of
 * work already is one; for any other the write opens a unit of work, so a
 * failure in the write or the observation leaves neither.
 */
template <typename Entity>
void execute_write_query(const context& ctx,
                         const std::vector<Entity>& entities,
                         logging::logger_t& lg,
                         const std::string& operation_desc) {
    using observer = repository::entity_write_observer<Entity>;
    if constexpr (observer::observes) {
        const auto write_and_observe = [&](const context& c) {
            execute_write_op(c, insert(entities), lg, operation_desc);
            for (const auto& entity : entities)
                observer::observe(c, entity, lg);
        };
        if (ctx.active_transaction()) {
            write_and_observe(ctx);
        } else {
            repository::unit_of_work uow(ctx);
            write_and_observe(uow.ctx());
            uow.commit();
        }
    } else {
        execute_write_op(ctx, insert(entities), lg, operation_desc);
    }
}

template <typename Entity>
void execute_write_query(const context& ctx,
                         const Entity& entity,
                         logging::logger_t& lg,
                         const std::string& operation_desc) {
    execute_write_query(ctx, std::vector<Entity>{entity}, lg, operation_desc);
}

template <typename Entity>
void execute_delete_query(const context& ctx,
                          const delete_query<Entity>& query,
                          logging::logger_t& lg,
                          const std::string& operation_desc) {
    using namespace ores::logging;
    ORES_LOG_SEV(lg, debug) << operation_desc << ".";
    condition statement{"delete from " + detail::table<Entity>(), {}};
    if (query.filter) {
        statement.sql += " where " + query.filter->sql;
        statement.params = query.filter->params;
        statement.variadic = query.filter->variadic;
    }
    try {
        database::transact(ctx, [&](pq::transaction& tx) {
            detail::run(tx, detail::numbered(statement.sql), statement.params, statement.variadic);
        });
    } catch (const pq::store_error& e) {
        detail::refused(e, lg);
    }
    ORES_LOG_SEV(lg, debug) << "Finished " << operation_desc << ".";
}

}

#endif
