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
#include "ores.reporting.core/service/report_instance_service.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.api/messaging/report_instance_protocol.hpp"
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include <boost/uuid/uuid.hpp>
#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <tuple>
#include <utility>
#include <vector>
// Log lines stream uuids with uuid_io's operator<<, which the include check
// does not count as a use.
#include "ores.database/domain/context.hpp"
#include "ores.database/domain/outcome_code.hpp"
#include "ores.database/repository/valid_at.hpp"
#include "ores.reporting.api/messaging/report_definition_protocol.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include "ores.reporting.core/service/report_health.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid_io.hpp> // IWYU pragma: keep.
#include <array>
#include <cstdint>
#include <map>

using ores::service::messaging::stamp;
// Every refusal names its outcome; the catalogue supplies the code and the
// sentence, so a service states what happened and nothing about how to say it.
using ores::database::domain::outcome_args;
using ores::database::domain::outcome_code;
using ores::database::domain::refuse;
using ores::utility::domain::max_batch_size;

namespace ores::reporting::service {

using namespace ores::logging;

report_instance_service::report_instance_service(const context& ctx)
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
std::vector<domain::report_instance>
report_instance_read_one(repository::report_instance_repository& repo,
                         const ores::database::context& ctx,
                         const messaging::report_instance_key& key) {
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
std::vector<std::vector<domain::report_instance>>
report_instance_read_many(repository::report_instance_repository& repo,
                          const ores::database::context& ctx,
                          const std::vector<messaging::report_instance_key>& keys) {
    std::vector<std::vector<domain::report_instance>> found(keys.size());
    std::vector<std::string> name_keys;
    name_keys.reserve(keys.size());
    for (const auto& key : keys)
        name_keys.push_back(key.name);
    std::map<std::string, std::vector<domain::report_instance>> by_key;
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
messaging::report_instance_key report_instance_key_from(const domain::report_instance& v) {
    messaging::report_instance_key key;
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
domain::report_instance report_instance_to_domain(const messaging::report_instance_write& write) {
    domain::report_instance v;
    v.id = write.id;
    v.name = write.name;
    v.description = write.description;
    v.definition_id = write.definition_id;
    v.kind = write.kind;
    v.run_grant_id = write.run_grant_id;
    v.fsm_state_id = write.fsm_state_id;
    v.trigger_id = write.trigger_id;
    v.output_message = write.output_message;
    v.output_storage_key = write.output_storage_key;
    v.priced_at = write.priced_at;
    v.price_note = write.price_note;
    v.engine_settings_id = write.engine_settings_id;
    v.engine_settings_version = write.engine_settings_version;
    v.cut_id = write.cut_id;
    v.cut_label = write.cut_label;
    v.cut_kind_code = write.cut_kind_code;
    v.cut_timepoint = write.cut_timepoint;
    v.app_version_id = write.app_version_id;
    v.device = write.device;
    v.parent_instance_id = write.parent_instance_id;
    v.member_role = write.member_role;
    return v;
}


}

messaging::list_report_instances_response report_instance_service::list_report_instances(
    const messaging::list_report_instances_request& request) {
    messaging::list_report_instances_response response;
    if (!request.order.field.empty() &&
        !repository::report_instance_repository::is_sortable(request.order.field)) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "report instances", .field = request.order.field});
        return response;
    }
    if (request.filter && request.filter->id_one_of &&
        request.filter->id_one_of->size() > max_batch_size) {
        response.result = refuse(outcome_code::filter_too_large,
                                 {.field = "id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->definition_id_one_of &&
        request.filter->definition_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "definition_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->kind_one_of &&
        request.filter->kind_one_of->size() > max_batch_size) {
        response.result = refuse(outcome_code::filter_too_large,
                                 {.field = "kind_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->cut_id_one_of &&
        request.filter->cut_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "cut_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->app_version_id_one_of &&
        request.filter->app_version_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "app_version_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    if (request.filter && request.filter->parent_instance_id_one_of &&
        request.filter->parent_instance_id_one_of->size() > max_batch_size) {
        response.result =
            refuse(outcome_code::filter_too_large,
                   {.field = "parent_instance_id_one_of", .limit = std::to_string(max_batch_size)});
        return response;
    }
    // A list narrows to kind unless the caller states one, so the default view is
    // the common case and the others are asked for by name. A caller that named the
    // rows it wants has already been specific, and narrowing a lookup by a default
    // would answer nothing about a row that exists.
    auto filter = request.filter.value_or(messaging::report_instances_filter{});
    if (!filter.kind && !filter.id_one_of)
        filter.kind = std::string("production");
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
    response.instances =
        repo_.read_latest(ctx_, request.offset, request.limit, request.order, filter, as_of);
    response.total = repo_.get_total_instance_count(ctx_, filter, as_of);
    return response;
}

messaging::get_report_instance_response report_instance_service::get_report_instance(
    const messaging::get_report_instance_request& request) {
    messaging::get_report_instance_response response;
    auto found = report_instance_read_one(repo_, ctx_, request.key);
    if (found.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
        return response;
    }
    response.report_instance = std::move(found.front());
    return response;
}

messaging::get_many_report_instances_response report_instance_service::get_many_report_instances(
    const messaging::get_many_report_instances_request& request) {
    messaging::get_many_report_instances_response response;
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
    auto found = report_instance_read_many(repo_, ctx_, request.keys);
    for (std::size_t i = 0; i < request.keys.size(); ++i) {
        messaging::report_instance_lookup entry;
        entry.key = request.keys[i];
        if (!found[i].empty())
            entry.report_instance = std::move(found[i].front());
        response.entries.push_back(std::move(entry));
    }
    return response;
}

messaging::put_report_instance_response report_instance_service::put_report_instance(
    const messaging::put_report_instance_request& request) {
    messaging::put_report_instance_response response;
    domain::report_instance value;
    const auto current = report_instance_read_one(
        repo_, ctx_, report_instance_key_from(report_instance_to_domain(request.change.write)));
    response.result = prepare_change(request.change, request.intent, current, value);
    if (response.result.outcome != ores::utility::domain::outcome::ok)
        return response;
    repo_.write(ctx_, value, request.change.precondition);
    auto written = report_instance_read_one(repo_, ctx_, report_instance_key_from(value));
    if (!written.empty())
        response.report_instance = std::move(written.front());
    return response;
}

messaging::put_many_report_instances_response report_instance_service::put_many_report_instances(
    const messaging::put_many_report_instances_request& request) {
    messaging::put_many_report_instances_response response;
    if (request.changes.size() > max_batch_size) {
        response.result =
            refuse(outcome_code::batch_too_large,
                   {.entity = "report_instance", .limit = std::to_string(max_batch_size)});
        return response;
    }
    // The rows the set names are read once, before any change is checked, so
    // a set of n rows costs one read rather than n.
    std::vector<messaging::report_instance_key> keys;
    keys.reserve(request.changes.size());
    for (const auto& change : request.changes)
        keys.push_back(report_instance_key_from(report_instance_to_domain(change.write)));
    const auto current = report_instance_read_many(repo_, ctx_, keys);
    std::vector<domain::report_instance> batch;
    batch.reserve(request.changes.size());
    for (std::size_t i = 0; i < request.changes.size(); ++i) {
        domain::report_instance value;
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
    response.instances.reserve(batch.size());
    // The keys of the written rows are the keys read above: a write keeps
    // the key its change states.
    auto written = report_instance_read_many(repo_, ctx_, keys);
    for (std::size_t i = 0; i < batch.size(); ++i) {
        response.instances.push_back(written[i].empty() ? batch[i] : std::move(written[i].front()));
    }
    return response;
}

messaging::delete_report_instance_response report_instance_service::delete_report_instance(
    const messaging::delete_report_instance_request& request) {
    messaging::delete_report_instance_response response;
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
    const auto named = report_instance_read_one(repo_, ctx_, request.removal.key);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
        return response;
    }
    const auto& row = named.front();
    switch (repo_.remove(ctx_, boost::uuids::to_string(row.id), expected)) {
        case repository::report_instance_repository::remove_status::removed:
            break;
        case repository::report_instance_repository::remove_status::missing:
            response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
            break;
        case repository::report_instance_repository::remove_status::conflicting: {
            // A conflicting removal states the version it expected but not the one
            // the row now holds, and the sentence wants both. The row is read only
            // on the refusal path.
            const auto live = report_instance_read_one(repo_, ctx_, request.removal.key);
            response.result = refuse(
                outcome_code::version_conflict,
                {.entity = "report_instance",
                 .field = "id",
                 .expected = expected ? std::to_string(*expected) : std::string{},
                 .current = live.empty() ? std::string{} : std::to_string(live.front().version)});
            break;
        }
        case repository::report_instance_repository::remove_status::unsupported:
            response.result = refuse(outcome_code::precondition_not_supported);
            break;
    }
    return response;
}

messaging::delete_many_report_instances_response
report_instance_service::delete_many_report_instances(
    const messaging::delete_many_report_instances_request& request) {
    messaging::delete_many_report_instances_response response;
    if (request.removals.size() > max_batch_size) {
        response.result =
            refuse(outcome_code::batch_too_large,
                   {.entity = "report_instance", .limit = std::to_string(max_batch_size)});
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
    // A removal names its row by the key a caller holds, and the repository
    // takes the storage key, so the two are joined once here rather than at
    // each column's conversion. A name that matches no row is skipped: the
    // batch reports what it removed, and a row that is already gone is not a
    // failure.
    std::vector<messaging::report_instance_key> keys;
    keys.reserve(request.removals.size());
    for (const auto& removal : request.removals)
        keys.push_back(removal.key);
    std::vector<domain::report_instance> resolved;
    resolved.reserve(request.removals.size());
    for (auto& named : report_instance_read_many(repo_, ctx_, keys)) {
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

messaging::list_report_instance_versions_response
report_instance_service::list_report_instance_versions(
    const messaging::list_report_instance_versions_request& request) {
    messaging::list_report_instance_versions_response response;
    if (!request.order.field.empty() || request.order.descending) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "report instances", .field = request.order.field});
        return response;
    }
    if (request.filter) {
        response.result =
            refuse(outcome_code::filter_not_supported, {.entity = "report instances"});
        return response;
    }
    // The versions of the row the caller's key names. The repository reads by
    // the storage key, so the declared key is resolved once here.
    const auto named = report_instance_read_one(repo_, ctx_, request.key);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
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

messaging::get_report_instance_version_response
report_instance_service::get_report_instance_version(
    const messaging::get_report_instance_version_request& request) {
    messaging::get_report_instance_version_response response;
    // The version key nests the entity's own key, which is the declared one.
    // The repository reads by the storage key, so it is resolved once here.
    const auto named = report_instance_read_one(repo_, ctx_, request.key.report_instance);
    if (named.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
        return response;
    }
    const auto& row = named.front();
    auto found = repo_.read_at_version(ctx_, boost::uuids::to_string(row.id), request.key.version);
    if (!found) {
        response.result = refuse(outcome_code::not_found, {.entity = "report_instance"});
        return response;
    }
    response.version = std::move(*found);
    return response;
}

ores::utility::domain::result
report_instance_service::prepare_change(const messaging::report_instance_change& change,
                                        const ores::utility::domain::change_intent& intent,
                                        const std::vector<domain::report_instance>& current,
                                        domain::report_instance& out) {
    using ores::utility::domain::outcome;
    using ores::utility::domain::precondition_kind;
    ores::utility::domain::result result;
    out = report_instance_to_domain(change.write);
    switch (change.precondition.kind) {
        case precondition_kind::must_not_exist:
            if (!current.empty())
                return refuse(outcome_code::already_exists,
                              {.entity = "report_instance", .field = "id"});
            break;
        case precondition_kind::must_match_version:
            if (current.empty())
                return refuse(outcome_code::not_found, {.entity = "report_instance"});
            // The protocol states the version as a uint32 and the row carries it
            // as an int, so the comparison states the conversion.
            if (!change.precondition.version ||
                static_cast<std::uint32_t>(current.front().version) !=
                    *change.precondition.version) {
                return refuse(outcome_code::version_conflict,
                              {.entity = "report_instance",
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
    // What the row already records about its own life is the row's to keep.
    // The write carries no way to state these, so an edit that let them take
    // a default would clear the stamps the service itself wrote.
    if (!current.empty()) {
        out.started_at = current.front().started_at;
        out.completed_at = current.front().completed_at;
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


std::vector<domain::report_instance> report_instance_service::list_instances(std::uint32_t offset,
                                                                             std::uint32_t limit) {
    ORES_LOG_SEV(lg(), debug) << "Listing all report instances";
    return repo_.read_latest(ctx_, offset, limit);
}

std::uint32_t report_instance_service::count_instances() {
    ORES_LOG_SEV(lg(), debug) << "Getting total report instances count";
    return repo_.get_total_instance_count(ctx_);
}


std::optional<domain::report_instance>
report_instance_service::get_instance_at_version(const boost::uuids::uuid& id,
                                                 std::uint32_t version) {
    ORES_LOG_SEV(lg(), debug) << "Getting report instance at version. " << "id: " << id
                              << " version: " << version;
    return repo_.read_at_version(ctx_, boost::uuids::to_string(id), version);
}

std::optional<domain::report_instance>
report_instance_service::get_instance(const boost::uuids::uuid& id) {
    ORES_LOG_SEV(lg(), debug) << "Getting report instance. " << "id: " << id;
    auto results = repo_.read_latest(ctx_, boost::uuids::to_string(id));
    if (results.empty())
        return std::nullopt;
    return results.front();
}

std::optional<domain::report_instance>
report_instance_service::get_instance_by_name(const std::string& name) {
    ORES_LOG_SEV(lg(), debug) << "Getting report instance by name: " << name;
    messaging::report_instance_key k;
    k.name = name;
    auto found = report_instance_read_one(repo_, ctx_, k);
    if (found.empty())
        return std::nullopt;
    return found.front();
}

std::vector<domain::report_instance>
report_instance_service::get_instances(const std::vector<std::string>& ids) {
    return repo_.read_latest(ctx_, ids);
}

void report_instance_service::save_instance(const domain::report_instance& v) {
    if (v.id.is_nil())
        throw std::invalid_argument("Report Instance id cannot be empty.");
    ORES_LOG_SEV(lg(), debug) << "Saving report instance. " << "id: " << v.id;
    auto t = v;
    stamp(t, ctx_);
    repo_.write(ctx_, t);
    ORES_LOG_SEV(lg(), info) << "Saved report instance. " << "id: " << v.id;
}

void report_instance_service::save_instances(
    const std::vector<domain::report_instance>& instances) {
    for (const auto& e : instances) {
        if (e.id.is_nil())
            throw std::invalid_argument("Report Instance id cannot be empty.");
    }
    ORES_LOG_SEV(lg(), debug) << "Saving " << instances.size() << " report instances";
    auto ts = instances;
    for (auto& e : ts) {
        stamp(e, ctx_);
    }
    repo_.write(ctx_, ts);
}

void report_instance_service::delete_instance(const boost::uuids::uuid& id) {
    ORES_LOG_SEV(lg(), debug) << "Removing report instance. " << "id: " << id;
    repo_.remove(ctx_, boost::uuids::to_string(id));
    ORES_LOG_SEV(lg(), info) << "Removed report instance. " << "id: " << id;
}

void report_instance_service::delete_instances(const std::vector<std::string>& ids) {
    repo_.remove(ctx_, ids);
}

std::vector<domain::report_instance>
report_instance_service::get_instance_history(const std::string& key) {
    ORES_LOG_SEV(lg(), debug) << "Getting history for report instance. key: " << key;
    // The caller holds the key the model declares and this reads by the
    // storage key, so the two are joined here exactly as they are for any
    // other read. Without this step a provider looks the versions up under a
    // value the storage key never holds, and reports an entity that has a
    // history as having none.
    messaging::report_instance_key k;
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

messaging::get_latest_report_instances_by_definition_response
report_instance_service::get_latest_report_instances_by_definition(
    const messaging::get_latest_report_instances_by_definition_request& request) {
    messaging::get_latest_report_instances_by_definition_response response;
    // The cap is the same one the generated filters state, so one caller
    // cannot ask the store for more rows than the list reads allow.
    if (request.definition_ids.size() > 1000) {
        response.result =
            refuse(outcome_code::filter_too_large, {.field = "definition_ids", .limit = "1000"});
        return response;
    }
    response.instances = repo_.read_latest_by_definition_ids(ctx_, request.definition_ids);
    return response;
}

messaging::get_report_instance_health_response report_instance_service::get_report_instance_health(
    const messaging::get_report_instance_health_request& request) {
    messaging::get_report_instance_health_response response;
    // The cap is the same one the generated filters state, so one caller cannot
    // ask the store for more runs than the list reads allow.
    if (request.instance_ids.size() > 1000) {
        response.result =
            refuse(outcome_code::filter_too_large, {.field = "instance_ids", .limit = "1000"});
        return response;
    }

    for (const auto& facts : repo_.read_health_facts_by_instance_ids(ctx_, request.instance_ids)) {
        messaging::report_instance_health row;
        row.report_instance_id = facts.report_instance_id;
        row.state_name = facts.state_name;
        row.health = health_word(facts.state_name, facts.error_count);
        response.health.push_back(std::move(row));
    }
    return response;
}

messaging::count_report_definitions_by_health_response
report_instance_service::count_report_definitions_by_health(
    const messaging::count_report_definitions_by_health_request& request) {
    messaging::count_report_definitions_by_health_response response;
    // The cap is the same one the generated filter states.
    if (request.search && request.search->size() > 256) {
        response.result =
            refuse(outcome_code::filter_too_large, {.field = "search", .limit = "256"});
        return response;
    }

    // The words in the order the screen draws them, with the empty word last.
    constexpr std::array<std::string_view, 6> words{
        "failed", "completed with errors", "running", "never run", "completed clean", ""};
    std::map<std::string, std::int64_t> tally;
    for (const auto word : words)
        tally.emplace(std::string(word), 0);
    response.total = 0;

    messaging::list_report_definitions_request list;
    list.limit = 1000;
    list.filter = messaging::report_definitions_filter{};
    list.filter->party_id = request.party_id;
    list.filter->search = request.search;

    report_definition_service definitions(ctx_);
    for (;;) {
        const auto page = definitions.list_report_definitions(list);
        if (page.result.outcome != ores::utility::domain::outcome::ok) {
            response.result = page.result;
            return response;
        }

        std::vector<boost::uuids::uuid> definition_ids;
        definition_ids.reserve(page.definitions.size());
        for (const auto& definition : page.definitions)
            definition_ids.push_back(definition.id);

        // One latest run per definition that has run, and the health facts of
        // those runs, so a page costs two reads however many runs exist.
        std::map<boost::uuids::uuid, boost::uuids::uuid> run_of;
        std::vector<boost::uuids::uuid> run_ids;
        for (const auto& run : repo_.read_latest_by_definition_ids(ctx_, definition_ids)) {
            run_of.emplace(run.definition_id, run.id);
            run_ids.push_back(run.id);
        }
        std::map<boost::uuids::uuid, std::string> word_of;
        for (const auto& facts : repo_.read_health_facts_by_instance_ids(ctx_, run_ids))
            word_of.emplace(facts.report_instance_id,
                            health_word(facts.state_name, facts.error_count));

        for (const auto& id : definition_ids) {
            const auto run = run_of.find(id);
            if (run == run_of.end()) {
                ++tally.at("never run");
                continue;
            }
            // A run the session cannot read states no word, so it is counted
            // with the runs whose state has none.
            const auto word = word_of.find(run->second);
            ++tally.at(word == word_of.end() ? std::string() : word->second);
        }
        response.total += static_cast<std::int64_t>(definition_ids.size());

        list.offset += list.limit;
        if (page.definitions.size() < list.limit)
            break;
    }

    for (const auto word : words) {
        messaging::report_health_count entry;
        entry.health = std::string(word);
        entry.count = tally.at(entry.health);
        response.counts.push_back(std::move(entry));
    }
    return response;
}
}
