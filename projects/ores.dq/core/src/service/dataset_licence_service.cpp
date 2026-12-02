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
#include "ores.dq.core/service/dataset_licence_service.hpp"
#include "ores.database/domain/outcome_code.hpp"
#include "ores.dq.api/domain/dataset_licence.hpp"
#include "ores.dq.api/messaging/dataset_licence_protocol.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <cstdint>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace ores::dq::service {

using namespace ores::logging;
using ores::service::messaging::stamp;
// Every refusal names its outcome; the catalogue supplies the code and the
// sentence, so a service states what happened and nothing about how to say it.
using ores::database::domain::outcome_args;
using ores::database::domain::outcome_code;
using ores::database::domain::refuse;
using ores::utility::domain::max_batch_size;


dataset_licence_service::dataset_licence_service(const context& ctx)
    : ctx_(ctx)
    , repo_(ctx_) {}

namespace {

/**
 * @brief The current row a key names, or an empty vector when there is none.
 *
 * A junction key is the pair of columns that names one link, and the
 * repository takes each in its own column's type, so the pair passes
 * straight through.
 */
std::vector<domain::dataset_licence>
dataset_licence_read_one(repository::dataset_licence_repository& repo,
                         const messaging::dataset_licence_key& key) {
    return repo.read_latest(key.licence_code, key.dataset_code);
}

/**
 * @brief The key a domain object states, so a written row can be read back.
 *
 * A create states its own key in the write record, so the key of the row a
 * write produced is the one the object carries.
 */
messaging::dataset_licence_key dataset_licence_key_from(const domain::dataset_licence& v) {
    messaging::dataset_licence_key key;
    key.licence_code = v.licence_code;
    key.dataset_code = v.dataset_code;
    return key;
}

/**
 * @brief Builds the domain object a write record states.
 *
 * The record carries the two halves of the key and the junction's own
 * columns and nothing else: tenancy, provenance, the version and the
 * validity window are the service's and the database's to state, and are
 * set after this conversion.
 */
domain::dataset_licence dataset_licence_to_domain(const messaging::dataset_licence_write& write) {
    domain::dataset_licence v;
    v.licence_code = write.licence_code;
    v.dataset_code = write.dataset_code;
    v.display_order = write.display_order;
    return v;
}

}

messaging::list_dataset_licences_response dataset_licence_service::list_dataset_licences(
    const messaging::list_dataset_licences_request& request) {
    messaging::list_dataset_licences_response response;
    if (!request.order.field.empty() || request.order.descending) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "dataset_licences", .field = request.order.field});
        return response;
    }
    if (request.filter) {
        response.result =
            refuse(outcome_code::filter_not_supported, {.entity = "dataset_licences"});
        return response;
    }
    response.dataset_licences = repo_.read_latest(request.offset, request.limit);
    response.total = repo_.get_total_licence_count();
    return response;
}

messaging::list_by_licence_code_dataset_licences_response
dataset_licence_service::list_by_licence_code_dataset_licences(
    const messaging::list_by_licence_code_dataset_licences_request& request) {
    messaging::list_by_licence_code_dataset_licences_response response;
    if (!request.order.field.empty() || request.order.descending) {
        response.result = refuse(outcome_code::order_not_supported,
                                 {.entity = "dataset_licences", .field = request.order.field});
        return response;
    }
    if (request.filter) {
        response.result =
            refuse(outcome_code::filter_not_supported, {.entity = "dataset_licences"});
        return response;
    }
    if (request.scope == ores::utility::domain::scope::subtree) {
        response.result = refuse(outcome_code::scope_not_supported, {.entity = "dataset_licences"});
        return response;
    }
    response.dataset_licences =
        repo_.read_latest_by_licence(request.licence_code, request.offset, request.limit);
    response.total = repo_.get_total_licence_count_by_licence(request.licence_code);
    return response;
}

messaging::get_dataset_licence_response dataset_licence_service::get_dataset_licence(
    const messaging::get_dataset_licence_request& request) {
    messaging::get_dataset_licence_response response;
    auto found = dataset_licence_read_one(repo_, request.key);
    if (found.empty()) {
        response.result = refuse(outcome_code::not_found, {.entity = "dataset_licence"});
        return response;
    }
    response.dataset_licence = std::move(found.front());
    return response;
}

messaging::get_many_dataset_licences_response dataset_licence_service::get_many_dataset_licences(
    const messaging::get_many_dataset_licences_request& request) {
    messaging::get_many_dataset_licences_response response;
    // One entry per requested key, in the order asked for, so the reply is
    // positional and a caller reads absence from an empty entry rather than
    // from a missing one.
    response.entries.reserve(request.keys.size());
    for (const auto& k : request.keys) {
        messaging::dataset_licence_lookup entry;
        entry.key = k;
        auto found = dataset_licence_read_one(repo_, k);
        if (!found.empty())
            entry.dataset_licence = std::move(found.front());
        response.entries.push_back(std::move(entry));
    }
    return response;
}

messaging::put_dataset_licence_response dataset_licence_service::put_dataset_licence(
    const messaging::put_dataset_licence_request& request) {
    messaging::put_dataset_licence_response response;
    domain::dataset_licence value;
    response.result = prepare_change(request.change, request.intent, value);
    if (response.result.outcome != ores::utility::domain::outcome::ok)
        return response;
    repo_.write(value, request.change.precondition);
    auto written = dataset_licence_read_one(repo_, dataset_licence_key_from(value));
    if (!written.empty())
        response.dataset_licence = std::move(written.front());
    return response;
}

messaging::put_many_dataset_licences_response dataset_licence_service::put_many_dataset_licences(
    const messaging::put_many_dataset_licences_request& request) {
    messaging::put_many_dataset_licences_response response;
    if (request.changes.size() > max_batch_size) {
        response.result =
            refuse(outcome_code::batch_too_large,
                   {.entity = "dataset_licence", .limit = std::to_string(max_batch_size)});
        return response;
    }
    std::vector<domain::dataset_licence> batch;
    batch.reserve(request.changes.size());
    for (const auto& change : request.changes) {
        domain::dataset_licence value;
        const auto result = prepare_change(change, request.intent, value);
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
    repo_.write(batch, claims);
    response.dataset_licences.reserve(batch.size());
    for (const auto& value : batch) {
        auto written = dataset_licence_read_one(repo_, dataset_licence_key_from(value));
        response.dataset_licences.push_back(written.empty() ? value : std::move(written.front()));
    }
    return response;
}

messaging::delete_dataset_licence_response dataset_licence_service::delete_dataset_licence(
    const messaging::delete_dataset_licence_request& request) {
    messaging::delete_dataset_licence_response response;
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
    switch (repo_.remove(
        request.removal.key.licence_code, request.removal.key.dataset_code, expected)) {
        case repository::dataset_licence_repository::remove_status::removed:
            break;
        case repository::dataset_licence_repository::remove_status::missing:
            response.result = refuse(outcome_code::not_found, {.entity = "dataset_licence"});
            break;
        case repository::dataset_licence_repository::remove_status::conflicting: {
            // The junction's removal states neither version, so the row is read for
            // the one it now holds. The sentence carries what the caller stated and
            // what the store holds.
            const auto live = dataset_licence_read_one(repo_, request.removal.key);
            response.result = refuse(
                outcome_code::version_conflict,
                {.entity = "dataset_licence",
                 .field = "licence_code",
                 .expected = expected ? std::to_string(*expected) : std::string{},
                 .current = live.empty() ? std::string{} : std::to_string(live.front().version)});
            break;
        }
        case repository::dataset_licence_repository::remove_status::unsupported:
            response.result = refuse(outcome_code::precondition_not_supported);
            break;
    }
    return response;
}

messaging::delete_many_dataset_licences_response
dataset_licence_service::delete_many_dataset_licences(
    const messaging::delete_many_dataset_licences_request& request) {
    messaging::delete_many_dataset_licences_response response;
    if (request.removals.size() > max_batch_size) {
        response.result =
            refuse(outcome_code::batch_too_large,
                   {.entity = "dataset_licence", .limit = std::to_string(max_batch_size)});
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
    std::vector<std::string> licence_code_keys;
    licence_code_keys.reserve(request.removals.size());
    for (const auto& removal : request.removals)
        licence_code_keys.push_back(removal.key.licence_code);
    std::vector<std::string> dataset_code_keys;
    dataset_code_keys.reserve(request.removals.size());
    for (const auto& removal : request.removals)
        dataset_code_keys.push_back(removal.key.dataset_code);
    repo_.remove(licence_code_keys, dataset_code_keys);
    return response;
}

ores::utility::domain::result
dataset_licence_service::prepare_change(const messaging::dataset_licence_change& change,
                                        const ores::utility::domain::change_intent& intent,
                                        domain::dataset_licence& out) {
    using ores::utility::domain::outcome;
    using ores::utility::domain::precondition_kind;
    ores::utility::domain::result result;
    out = dataset_licence_to_domain(change.write);
    const auto current = dataset_licence_read_one(repo_, dataset_licence_key_from(out));
    switch (change.precondition.kind) {
        case precondition_kind::must_not_exist:
            if (!current.empty())
                return refuse(outcome_code::already_exists,
                              {.entity = "dataset_licence", .field = "licence_code"});
            break;
        case precondition_kind::must_match_version:
            if (current.empty())
                return refuse(outcome_code::not_found, {.entity = "dataset_licence"});
            // The protocol states the version as a uint32 and the row carries it
            // as an int, so the comparison states the conversion.
            if (!change.precondition.version ||
                static_cast<std::uint32_t>(current.front().version) !=
                    *change.precondition.version) {
                return refuse(outcome_code::version_conflict,
                              {.entity = "dataset_licence",
                               .field = "licence_code",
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
    return result;
}

}
