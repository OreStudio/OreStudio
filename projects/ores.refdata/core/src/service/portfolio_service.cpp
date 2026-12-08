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
 * Template: cpp_service.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.refdata.core/service/portfolio_service.hpp"
#include "ores.refdata.api/domain/portfolio.hpp"
#include "ores.refdata.api/messaging/portfolio_protocol.hpp"
#include "ores.refdata.core/repository/portfolio_change_repository.hpp"
#include "ores.refdata.core/repository/portfolio_repository.hpp"
#include "ores.service/messaging/approval_gate.hpp"
#include <boost/uuid/uuid.hpp>
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>
// Log lines stream uuids with uuid_io's operator<<, which the include check
// does not count as a use.
#include "ores.database/domain/context.hpp"
#include "ores.database/domain/outcome_code.hpp"
#include "ores.database/repository/valid_at.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid_io.hpp> // IWYU pragma: keep.

using ores::service::messaging::stamp;
// Every refusal names its outcome; the catalogue supplies the code and the
// sentence, so a service states what happened and nothing about how to say it.
using ores::database::domain::outcome_args;
using ores::database::domain::outcome_code;
using ores::database::domain::refuse;
using ores::utility::domain::max_batch_size;

namespace ores::refdata::service {

using namespace ores::logging;

portfolio_service::portfolio_service(const context& ctx)
    : ctx_(ctx) {}
namespace {

/**
 * @brief The current row a key names, or an empty vector when there is none.
 *
 * A key record carries each column with the column's own type, and the
 * repository takes the text form every one of its key parameters shares, so
 * the conversion lives here rather than at every call site.
 *
 * The key record carries the key the model declares, which is the one a caller
 * holds. When that is not the storage key the row is found by it and the
 * repository's storage-key read is not used at all.
 */
std::vector<domain::portfolio> portfolio_read_one(repository::portfolio_repository& repo,
                                                  const ores::database::context& ctx,
                                                  const messaging::portfolio_key& key) {
    return repo.read_latest_by_name(ctx, key.name);
}

/**
 * @brief The current rows a key set names, one entry per key in the keys' order.
 *
 * Each entry holds what the one-key read holds for its key, so a batch checks
 * each row against the same answer a single request gets. The repository
 * reads the key set in one batch read.
 *
 * A row is joined back to its key by the text form of each key column. Both
 * sides convert the typed value with the same function, and the store compares
 * key text exactly, so every row the read returns finds its key.
 *
 * When the declared key is not the storage key the batch is read by the
 * declared key instead. A model that states its own read by that key has no
 * batch form of it, so its keys are read one at a time.
 */
std::vector<std::vector<domain::portfolio>>
portfolio_read_many(repository::portfolio_repository& repo,
                    const ores::database::context& ctx,
                    const std::vector<messaging::portfolio_key>& keys) {
    std::vector<std::vector<domain::portfolio>> found(keys.size());
    std::vector<std::string> name_keys;
    name_keys.reserve(keys.size());
    for (const auto& key : keys)
        name_keys.push_back(key.name);
    std::map<std::string, std::vector<domain::portfolio>> by_key;
    for (auto& row : repo.read_latest_by_name(ctx, name_keys))
        by_key[row.name].push_back(std::move(row));
    for (std::size_t i = 0; i < keys.size(); ++i) {
        const auto& key = keys[i];
        const auto rows = by_key.find(key.name);
        if (rows != by_key.end())
            found[i] = rows->second;
    }
    return found;
}

/**
 * @brief The key a domain object states, so a written row can be read back.
 *
 * A create states its own key in the write record, so the key of the row a
 * write produced is the one the object carries.
 */
messaging::portfolio_key portfolio_key_from(const domain::portfolio& v) {
    messaging::portfolio_key key;
    key.name = v.name;
    return key;
}

/**
 * @brief Builds the domain object a write record states.
 *
 * The record carries the user-owned fields and nothing else: tenancy,
 * provenance, the version and the validity window are the service's and the
 * database's to state, and are set after this conversion.
 */
domain::portfolio portfolio_to_domain(const messaging::portfolio_write& write) {
    domain::portfolio v;
    v.id = write.id;
    v.party_id = write.party_id;
    v.name = write.name;
    v.description = write.description;
    v.parent_portfolio_id = write.parent_portfolio_id;
    v.owner_unit_id = write.owner_unit_id;
    v.purpose_type = write.purpose_type;
    v.aggregation_ccy = write.aggregation_ccy;
    v.is_virtual = write.is_virtual;
    v.sandbox_id = write.sandbox_id;
    v.status = write.status;
    return v;
}


/**
 * @brief The columns a write changes, by the names the approval policy uses.
 *
 * A write that creates a row changes every column.
 */
std::vector<std::string> portfolio_columns_changed(const std::vector<domain::portfolio>& live,
                                                   const domain::portfolio& next) {
    const bool created = live.empty();
    std::vector<std::string> names;
    // The key names the row and is not a column a policy decides.
    const auto note = [&](std::string_view name, bool changed) {
        if (changed && name != "id")
            names.emplace_back(name);
    };
    note("id", created || live.front().id != next.id);
    note("party_id", created || live.front().party_id != next.party_id);
    note("name", created || live.front().name != next.name);
    note("description", created || live.front().description != next.description);
    note("parent_portfolio_id",
         created || live.front().parent_portfolio_id != next.parent_portfolio_id);
    note("owner_unit_id", created || live.front().owner_unit_id != next.owner_unit_id);
    note("purpose_type", created || live.front().purpose_type != next.purpose_type);
    note("aggregation_ccy", created || live.front().aggregation_ccy != next.aggregation_ccy);
    note("is_virtual", created || live.front().is_virtual != next.is_virtual);
    note("sandbox_id", created || live.front().sandbox_id != next.sandbox_id);
    note("status", created || live.front().status != next.status);
    return names;
}

/**
 * @brief Refuses a direct write to a gated entity.
 *
 * The in-process save and remove methods take no request, so no approved
 * request could open the gate for them. They are refused, and the protocol
 * operations are the only way to write.
 */
[[noreturn]] void portfolio_refuse_direct_write() {
    throw std::logic_error(
        ores::database::domain::describe(outcome_code::approval_required, {.entity = "portfolio"}));
}

}

messaging::list_portfolios_response
portfolio_service::list_portfolios(const messaging::list_portfolios_request& request) {
    messaging::list_portfolios_response response;
    if (!request.order.field.empty() &&
        !repository::portfolio_repository::is_sortable(request.order.field)) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "portfolios", .field = request.order.field});
        return response;
    }
    if (request.filter && request.filter->id_one_of &&
        request.filter->id_one_of->size() > max_batch_size) {
        response.result = refuse(outcome_code::filter_too_large,
                                 {.field = "id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->sandbox_id_one_of &&
        request.filter->sandbox_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "sandbox_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->status_one_of &&
        request.filter->status_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "status_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->search && request.filter->search->size() > 256) {
        response.result =
            refuse(outcome_code::filter_too_large, {.field = "search", .limit = "256"});
        return response;
    }
    // A stated instant is checked here, so a malformed one is the caller's
    // mistake rather than a database error. The caller's text is what the
    // store reads, so a fraction of a second is kept.
    std::optional<std::string> as_of;
    if (request.as_of) {
        as_of = ores::database::repository::parse_as_of(*request.as_of);
        if (!as_of) {
            response.result = refuse(outcome_code::as_of_invalid, {.value = *request.as_of});
            return response;
        }
    }
    response.portfolios = repo_.read_latest(
        ctx_, request.offset, request.limit, request.order, request.filter, as_of);
    response.total = repo_.get_total_portfolio_count(ctx_, request.filter, as_of);
    return response;
}

messaging::list_by_sandbox_id_portfolios_response portfolio_service::list_by_sandbox_id_portfolios(
    const messaging::list_by_sandbox_id_portfolios_request& request) {
    messaging::list_by_sandbox_id_portfolios_response response;
    if (!request.order.field.empty() &&
        !repository::portfolio_repository::is_sortable(request.order.field)) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "portfolios", .field = request.order.field});
        return response;
    }
    if (request.filter && request.filter->id_one_of &&
        request.filter->id_one_of->size() > max_batch_size) {
        response.result = refuse(outcome_code::filter_too_large,
                                 {.field = "id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->sandbox_id_one_of &&
        request.filter->sandbox_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "sandbox_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->status_one_of &&
        request.filter->status_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "status_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->search && request.filter->search->size() > 256) {
        response.result =
            refuse(outcome_code::filter_too_large, {.field = "search", .limit = "256"});
        return response;
    }
    if (request.scope == ores::utility::domain::scope::subtree) {
        response.result = refuse(outcome_code::scope_not_supported, {.entity = "portfolios"});
        return response;
    }
    // A read scoped by a relation the request may leave unstated has no scope
    // when it does, so it is refused rather than answered with every unset row.
    if (!request.sandbox_id) {
        response.result = refuse(outcome_code::relation_required,
                                 {.entity = "portfolios", .field = "sandbox_id"});
        return response;
    }
    const auto relation = boost::uuids::to_string(*request.sandbox_id);
    response.portfolios = repo_.read_latest_by_sandbox_id(
        ctx_, relation, request.offset, request.limit, request.order, request.filter);
    response.total = repo_.get_total_portfolio_count_by_sandbox_id(ctx_, relation, request.filter);
    return response;
}

messaging::get_portfolio_response
portfolio_service::get_portfolio(const messaging::get_portfolio_request& request) {
    messaging::get_portfolio_response response;
    auto found = portfolio_read_one(repo_, ctx_, request.key);
    if (found.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
        return response;
    }
    response.portfolio = std::move(found.front());
    return response;
}

messaging::get_many_portfolios_response
portfolio_service::get_many_portfolios(const messaging::get_many_portfolios_request& request) {
    messaging::get_many_portfolios_response response;
    // A key set carries at most as many keys as the protocol lets a batch
    // carry, so one request cannot ask for an unbounded reply.
    if (request.keys.size() > max_batch_size) {
        response.result = refuse(outcome_code::filter_too_large,
                                 {.field = "keys", .limit = std::to_string(max_batch_size)});
        return response;
    }
    // One entry per requested key, in the order asked for, so the reply is
    // positional and a caller reads absence from an empty entry rather than
    // from a missing one.
    response.entries.reserve(request.keys.size());
    auto found = portfolio_read_many(repo_, ctx_, request.keys);
    for (std::size_t i = 0; i < request.keys.size(); ++i) {
        messaging::portfolio_lookup entry;
        entry.key = request.keys[i];
        if (!found[i].empty())
            entry.portfolio = std::move(found[i].front());
        response.entries.push_back(std::move(entry));
    }
    return response;
}

messaging::put_portfolio_response
portfolio_service::put_portfolio(const messaging::put_portfolio_request& request) {
    messaging::put_portfolio_response response;
    domain::portfolio value;
    const auto current = portfolio_read_one(
        repo_, ctx_, portfolio_key_from(portfolio_to_domain(request.change.write)));
    response.result = prepare_change(request.change, request.intent, current, value);
    if (response.result.outcome != ores::utility::domain::outcome::ok)
        return response;
    repo_.write(ctx_, value, request.change.precondition);
    auto written = portfolio_read_one(repo_, ctx_, portfolio_key_from(value));
    if (!written.empty())
        response.portfolio = std::move(written.front());
    return response;
}

messaging::put_many_portfolios_response
portfolio_service::put_many_portfolios(const messaging::put_many_portfolios_request& request) {
    messaging::put_many_portfolios_response response;
    if (request.changes.size() > max_batch_size) {
        response.result = refuse(outcome_code::batch_too_large,
                                 {.entity = "portfolio", .limit = std::to_string(max_batch_size)});
        return response;
    }
    // The rows the set names are read once, before any change is checked, so
    // a set of n rows costs one read rather than n.
    std::vector<messaging::portfolio_key> keys;
    keys.reserve(request.changes.size());
    for (const auto& change : request.changes)
        keys.push_back(portfolio_key_from(portfolio_to_domain(change.write)));
    const auto current = portfolio_read_many(repo_, ctx_, keys);
    std::vector<domain::portfolio> batch;
    batch.reserve(request.changes.size());
    for (std::size_t i = 0; i < request.changes.size(); ++i) {
        domain::portfolio value;
        const auto result = prepare_change(request.changes[i], request.intent, current[i], value);
        if (result.outcome != ores::utility::domain::outcome::ok) {
            // Nothing has been written: the whole set is checked before any
            // of it lands, so a refused element refuses the batch.
            response.result = result;
            return response;
        }
        batch.push_back(std::move(value));
    }
    // One statement, so the set lands together. The store checks each row's
    // claim inside that statement, which is what makes the check above and the
    // write one decision rather than two.
    std::vector<ores::utility::domain::precondition> claims;
    claims.reserve(request.changes.size());
    for (const auto& change : request.changes)
        claims.push_back(change.precondition);
    repo_.write(ctx_, batch, claims);
    response.portfolios.reserve(batch.size());
    // The keys of the written rows are the keys read above: a write keeps
    // the key its change states.
    auto written = portfolio_read_many(repo_, ctx_, keys);
    for (std::size_t i = 0; i < batch.size(); ++i) {
        response.portfolios.push_back(written[i].empty() ? batch[i] :
                                                           std::move(written[i].front()));
    }
    return response;
}

messaging::delete_portfolio_response
portfolio_service::delete_portfolio(const messaging::delete_portfolio_request& request) {
    messaging::delete_portfolio_response response;
    using ores::utility::domain::outcome;
    using ores::utility::domain::precondition_kind;
    if (request.removal.precondition.kind == precondition_kind::must_not_exist) {
        response.result = refuse(outcome_code::precondition_not_supported);
        return response;
    }
    std::optional<std::uint32_t> expected;
    if (request.removal.precondition.kind == precondition_kind::must_match_version) {
        if (!request.removal.precondition.version) {
            response.result = refuse(outcome_code::precondition_incomplete);
            return response;
        }
        expected = request.removal.precondition.version;
    }
    if (const auto refused =
            gate_delete(portfolio_read_one(repo_, ctx_, request.removal.key), expected)) {
        response.result = *refused;
        return response;
    }
    const auto named = portfolio_read_one(repo_, ctx_, request.removal.key);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
        return response;
    }
    const auto& row = named.front();
    switch (repo_.remove(ctx_, boost::uuids::to_string(row.id), expected)) {
        case repository::portfolio_repository::remove_status::removed:
            break;
        case repository::portfolio_repository::remove_status::missing:
            response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
            break;
        case repository::portfolio_repository::remove_status::conflicting: {
            // A conflicting removal states the version it expected but not the one
            // the row now holds, and the sentence wants both. The row is read only
            // on the refusal path.
            const auto live = portfolio_read_one(repo_, ctx_, request.removal.key);
            response.result = refuse(
                outcome_code::version_conflict,
                {.entity = "portfolio",
                 .field = "id",
                 .expected = expected ? std::to_string(*expected) : std::string{},
                 .current = live.empty() ? std::string{} : std::to_string(live.front().version)});
            break;
        }
        case repository::portfolio_repository::remove_status::unsupported:
            response.result = refuse(outcome_code::precondition_not_supported);
            break;
    }
    return response;
}

messaging::delete_many_portfolios_response portfolio_service::delete_many_portfolios(
    const messaging::delete_many_portfolios_request& request) {
    messaging::delete_many_portfolios_response response;
    if (request.removals.size() > max_batch_size) {
        response.result = refuse(outcome_code::batch_too_large,
                                 {.entity = "portfolio", .limit = std::to_string(max_batch_size)});
        return response;
    }
    using ores::utility::domain::outcome;
    using ores::utility::domain::precondition_kind;
    for (const auto& removal : request.removals) {
        if (removal.precondition.kind != precondition_kind::any) {
            // The store removes a set in one statement, which carries no
            // per-row version. Refusing is the only answer that keeps the
            // batch atomic: serving it as a sequence of single removals would
            // leave a partial batch behind as soon as one row had moved on.
            response.result = refuse(outcome_code::batch_removal_is_unconditional);
            return response;
        }
    }
    if (request.removals.empty())
        return response;
    // A batch carries no versions, so an approved line that claims one never
    // matches here. The applier removes one row at a time, with its version.
    {
        std::vector<messaging::portfolio_key> keys;
        keys.reserve(request.removals.size());
        for (const auto& removal : request.removals)
            keys.push_back(removal.key);
        for (const auto& live : portfolio_read_many(repo_, ctx_, keys)) {
            if (const auto refused = gate_delete(live, std::nullopt)) {
                response.result = *refused;
                return response;
            }
        }
    }
    // A removal names its row by the key a caller holds, and the repository
    // takes the storage key, so the two are joined once here rather than at
    // each column's conversion. A name that matches no row is skipped: the
    // batch reports what it removed, and a row that is already gone is not a
    // failure.
    std::vector<messaging::portfolio_key> keys;
    keys.reserve(request.removals.size());
    for (const auto& removal : request.removals)
        keys.push_back(removal.key);
    std::vector<domain::portfolio> resolved;
    resolved.reserve(request.removals.size());
    for (auto& named : portfolio_read_many(repo_, ctx_, keys)) {
        if (!named.empty())
            resolved.push_back(std::move(named.front()));
    }
    std::vector<std::string> id_keys;
    id_keys.reserve(resolved.size());
    for (const auto& row : resolved)
        id_keys.push_back(boost::uuids::to_string(row.id));
    repo_.remove(ctx_, id_keys);
    return response;
}

messaging::list_portfolio_versions_response portfolio_service::list_portfolio_versions(
    const messaging::list_portfolio_versions_request& request) {
    messaging::list_portfolio_versions_response response;
    if (!request.order.field.empty() || request.order.descending) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "portfolios", .field = request.order.field});
        return response;
    }
    if (request.filter) {
        response.result = refuse(outcome_code::filter_not_supported, {.entity = "portfolios"});
        return response;
    }
    // The versions of the row the caller's key names. The repository reads by
    // the storage key, so the declared key is resolved once here.
    const auto named = portfolio_read_one(repo_, ctx_, request.key);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
        return response;
    }
    const auto& row = named.front();
    auto all = repo_.read_all(ctx_, boost::uuids::to_string(row.id));
    // The store reads versions newest first, and the order a caller gets when
    // it states none is key order, which for a version key is oldest first.
    std::reverse(all.begin(), all.end());
    response.total = all.size();
    const auto begin = std::min<std::size_t>(request.offset, all.size());
    const auto end = std::min<std::size_t>(begin + request.limit, all.size());
    response.versions.assign(std::make_move_iterator(all.begin() + begin),
                             std::make_move_iterator(all.begin() + end));
    return response;
}

messaging::get_portfolio_version_response
portfolio_service::get_portfolio_version(const messaging::get_portfolio_version_request& request) {
    messaging::get_portfolio_version_response response;
    // The version key nests the entity's own key, which is the declared one.
    // The repository reads by the storage key, so it is resolved once here.
    const auto named = portfolio_read_one(repo_, ctx_, request.key.portfolio);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
        return response;
    }
    const auto& row = named.front();
    auto found = repo_.read_at_version(ctx_, boost::uuids::to_string(row.id), request.key.version);
    if (!found) {
        response.result = refuse(outcome_code::not_found, {.entity = "portfolio"});
        return response;
    }
    response.version = std::move(*found);
    return response;
}

ores::utility::domain::result
portfolio_service::prepare_change(const messaging::portfolio_change& change,
                                  const ores::utility::domain::change_intent& intent,
                                  const std::vector<domain::portfolio>& current,
                                  domain::portfolio& out) {
    using ores::utility::domain::outcome;
    using ores::utility::domain::precondition_kind;
    ores::utility::domain::result result;
    out = portfolio_to_domain(change.write);
    // The gate comes before the claim is checked, so an unapproved caller
    // learns nothing about the row from a conflict.
    if (const auto refused = gate_put(current, out, change.precondition))
        return *refused;
    switch (change.precondition.kind) {
        case precondition_kind::must_not_exist:
            if (!current.empty())
                return refuse(outcome_code::already_exists, {.entity = "portfolio", .field = "id"});
            break;
        case precondition_kind::must_match_version:
            if (current.empty())
                return refuse(outcome_code::not_found, {.entity = "portfolio"});
            // The protocol states the version as a uint32 and the row carries it
            // as an int, so the comparison states the conversion.
            if (!change.precondition.version ||
                static_cast<std::uint32_t>(current.front().version) !=
                    *change.precondition.version) {
                return refuse(outcome_code::version_conflict,
                              {.entity = "portfolio",
                               .field = "id",
                               .expected = change.precondition.version ?
                                               std::to_string(*change.precondition.version) :
                                               std::string{},
                               .current = std::to_string(current.front().version)});
            }
            break;
        case precondition_kind::any:
            break;
    }
    // The version is the repository's to state, from the claim: it is the one
    // thing the store's arbiter reads, and stating it in two places is how the
    // two come to disagree.
    stamp(out,
          ctx_,
          intent.reason_code.empty() ?
              std::string(ores::service::messaging::change_reasons::new_record) :
              intent.reason_code);
    out.change_commentary = intent.commentary;
    return result;
}

void portfolio_service::carry_out_request(std::string request_id) {
    pass_ = {.request_id = std::move(request_id), .rehearsal = false};
}

void portfolio_service::rehearse() {
    pass_.rehearsal = true;
}

std::vector<std::string>
portfolio_service::changed_columns(const messaging::portfolio_write& proposed) {
    const auto next = portfolio_to_domain(proposed);
    return portfolio_columns_changed(portfolio_read_one(repo_, ctx_, portfolio_key_from(next)),
                                     next);
}

bool portfolio_service::holds_line(const std::string& operation,
                                   const boost::uuids::uuid& id,
                                   int base_version) {
    if (pass_.request_id.empty())
        return false;
    // One more than the most a request may hold, so a request over the limit
    // is seen as over it and never read as a shorter one.
    constexpr std::uint32_t max_request_lines = 1000;
    const auto lines = repository::portfolio_change_repository{}.read_latest_by_request_id(
        ctx_, pass_.request_id, 0, max_request_lines + 1);
    return std::ranges::any_of(lines, [&](const auto& l) {
        return !l.applied && l.operation == operation && l.entity_id == id &&
               l.base_version == base_version;
    });
}

std::optional<ores::utility::domain::result>
portfolio_service::gate_put(const std::vector<domain::portfolio>& current,
                            const domain::portfolio& next,
                            const ores::utility::domain::precondition& claim) {
    using ores::service::messaging::gate_verdict;
    using ores::utility::domain::precondition_kind;
    if (pass_.rehearsal)
        return std::nullopt;
    switch (ores::service::messaging::gate_verdict_of(
        ctx_, "portfolio", "put", portfolio_columns_changed(current, next), pass_.request_id)) {
        case gate_verdict::free:
            return std::nullopt;
        case gate_verdict::approved: {
            // The line holds the version the maker read. A write with no claim
            // names no line, so it never matches.
            int base_version = -1;
            if (claim.kind == precondition_kind::must_not_exist)
                base_version = 0;
            else if (claim.kind == precondition_kind::must_match_version && claim.version)
                base_version = static_cast<int>(*claim.version);
            if (holds_line("put", next.id, base_version))
                return std::nullopt;
            break;
        }
        case gate_verdict::required:
            break;
    }
    return refuse(outcome_code::approval_required, {.entity = "portfolio"});
}

std::optional<ores::utility::domain::result>
portfolio_service::gate_delete(const std::vector<domain::portfolio>& live,
                               std::optional<std::uint32_t> expected) {
    using ores::service::messaging::gate_verdict;
    // A row that is not there has nothing to protect: the removal answers
    // that it is missing.
    if (pass_.rehearsal || live.empty())
        return std::nullopt;
    switch (ores::service::messaging::gate_verdict_of(
        ctx_, "portfolio", "delete", {}, pass_.request_id)) {
        case gate_verdict::free:
            return std::nullopt;
        case gate_verdict::approved:
            if (holds_line("delete", live.front().id, static_cast<int>(expected.value_or(0))))
                return std::nullopt;
            break;
        case gate_verdict::required:
            break;
    }
    return refuse(outcome_code::approval_required, {.entity = "portfolio"});
}

std::vector<domain::portfolio> portfolio_service::list_portfolios(std::uint32_t offset,
                                                                  std::uint32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Listing all portfolios";
    return repo_.read_latest(ctx_, offset, limit);
}

std::uint32_t portfolio_service::count_portfolios() {
    ORES_LOG_SEV(lg(), debug) << "Getting total portfolios count";
    return repo_.get_total_portfolio_count(ctx_);
}


std::vector<domain::portfolio> portfolio_service::list_portfolios_by_sandbox_id(
    const std::string& sandbox_id, std::uint32_t offset, std::uint32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Listing portfolios by sandbox_id: " << sandbox_id;
    return repo_.read_latest_by_sandbox_id(ctx_, sandbox_id, offset, limit);
}

std::uint32_t portfolio_service::count_portfolios_by_sandbox_id(const std::string& sandbox_id) {
    ORES_LOG_SEV(lg(), debug) << "Getting total portfolios count by sandbox_id: " << sandbox_id;
    return repo_.get_total_portfolio_count_by_sandbox_id(ctx_, sandbox_id);
}

std::vector<domain::portfolio> portfolio_service::list_portfolios_by_sandbox_id(
    const boost::uuids::uuid& sandbox_id, std::uint32_t offset, std::uint32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Listing portfolios by sandbox_id: " << sandbox_id;
    return repo_.read_latest_by_sandbox_id(
        ctx_, boost::uuids::to_string(sandbox_id), offset, limit);
}

std::uint32_t
portfolio_service::count_portfolios_by_sandbox_id(const boost::uuids::uuid& sandbox_id) {
    ORES_LOG_SEV(lg(), debug) << "Getting total portfolios count by sandbox_id: " << sandbox_id;
    return repo_.get_total_portfolio_count_by_sandbox_id(ctx_, boost::uuids::to_string(sandbox_id));
}


std::optional<domain::portfolio>
portfolio_service::get_portfolio_at_version(const boost::uuids::uuid& id, std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Getting portfolio at version. " << "id: " << id
                              << " version: " << version;
    return repo_.read_at_version(ctx_, boost::uuids::to_string(id), version);
}

std::optional<domain::portfolio> portfolio_service::get_portfolio(const boost::uuids::uuid& id) {
    ORES_LOG_SEV(lg(), debug) << "Getting portfolio. " << "id: " << id;
    auto results = repo_.read_latest(ctx_, boost::uuids::to_string(id));
    if (results.empty())
        return std::nullopt;
    return results.front();
}

std::optional<domain::portfolio> portfolio_service::get_portfolio_by_name(const std::string& name) {
    ORES_LOG_SEV(lg(), debug) << "Getting portfolio by name: " << name;
    messaging::portfolio_key k;
    k.name = name;
    auto found = portfolio_read_one(repo_, ctx_, k);
    if (found.empty())
        return std::nullopt;
    return found.front();
}

std::optional<domain::portfolio> portfolio_service::find_portfolio(const boost::uuids::uuid& id) {
    ORES_LOG_SEV(lg(), debug) << "Finding portfolio. " << "id: " << id;
    auto results = repo_.read_latest(ctx_, boost::uuids::to_string(id));
    if (results.empty())
        return std::nullopt;
    return results.front();
}

std::vector<domain::portfolio>
portfolio_service::get_portfolios(const std::vector<std::string>& ids) {
    return repo_.read_latest(ctx_, ids);
}

void portfolio_service::save_portfolio(const domain::portfolio&) {
    portfolio_refuse_direct_write();
}

void portfolio_service::save_portfolios(const std::vector<domain::portfolio>&) {
    portfolio_refuse_direct_write();
}

void portfolio_service::delete_portfolio(const boost::uuids::uuid&) {
    portfolio_refuse_direct_write();
}

void portfolio_service::remove_portfolio(const boost::uuids::uuid&) {
    portfolio_refuse_direct_write();
}

void portfolio_service::delete_portfolios(const std::vector<std::string>&) {
    portfolio_refuse_direct_write();
}

std::vector<domain::portfolio> portfolio_service::get_portfolio_history(const std::string& key) {
    ORES_LOG_SEV(lg(), debug) << "Getting history for portfolio. key: " << key;
    // The caller holds the key the model declares and this reads by the
    // storage key, so the two are joined here exactly as they are for any
    // other read. Without this step a provider looks the versions up under a
    // value the storage key never holds, and reports an entity that has a
    // history as having none.
    messaging::portfolio_key k;
    k.name = key;
    // A delete here closes the transaction-time window and leaves every version
    // in place, so resolving through a latest read would lose the history at
    // exactly the moment it is wanted. This takes the newest row carrying the
    // declared key whether or not it is still current, which for a record that
    // still exists is the same row the latest read would have returned.
    const auto found = repo_.read_any_by_name(ctx_, k.name);
    if (found.empty())
        return {};
    const auto& row = found.front();
    return repo_.read_all(ctx_, boost::uuids::to_string(row.id));
}

std::vector<domain::portfolio>
portfolio_service::get_portfolio_history(const boost::uuids::uuid& id) {
    ORES_LOG_SEV(lg(), debug) << "Getting history for portfolio. " << "id: " << id;
    return repo_.read_all(ctx_, boost::uuids::to_string(id));
}

}
