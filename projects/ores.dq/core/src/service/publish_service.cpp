/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
// compass:except-file(entity_writes/cpp_writer) expires=2027-05-18 approver=marco reason=predates the check
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <format>
#include <map>
#include <ranges>
#include <set>
#include <stdexcept>
#include <utility>

namespace ores::dq::service {

using namespace ores::logging;
using namespace ores::database::repository;

std::vector<std::string>
publication_order(const std::vector<std::string>& requested,
                  const std::vector<domain::dataset_dependency>& dependencies) {
    std::map<std::string, std::vector<std::string>> needs;
    for (const auto& dep : dependencies)
        needs[dep.dataset_code].push_back(dep.dependency_code);

    /*
     * A dataset's rank is the position of the first requested dataset that is it
     * or needs it, directly or not, so a dependency is published just before the
     * first dataset that reads it rather than wherever it happens to fall.
     */
    std::map<std::string, std::size_t> rank;
    for (std::size_t i = 0; i < requested.size(); ++i) {
        std::vector<std::string> pending{requested[i]};
        while (!pending.empty()) {
            const auto code = pending.back();
            pending.pop_back();
            if (!rank.emplace(code, i).second)
                continue;
            if (const auto it = needs.find(code); it != needs.end())
                pending.insert(pending.end(), it->second.begin(), it->second.end());
        }
    }

    std::map<std::string, std::size_t> unmet;
    std::map<std::string, std::vector<std::string>> needed_by;
    for (const auto& [code, r] : rank) {
        unmet[code];
        if (const auto it = needs.find(code); it != needs.end())
            for (const auto& dependency : std::set(it->second.begin(), it->second.end())) {
                ++unmet[code];
                needed_by[dependency].push_back(code);
            }
    }

    std::set<std::pair<std::size_t, std::string>> ready;
    for (const auto& [code, count] : unmet)
        if (count == 0)
            ready.emplace(rank.at(code), code);

    std::vector<std::string> order;
    order.reserve(rank.size());
    while (!ready.empty()) {
        const auto code = ready.begin()->second;
        ready.erase(ready.begin());
        order.push_back(code);
        if (const auto it = needed_by.find(code); it != needed_by.end())
            for (const auto& dependent : it->second)
                if (--unmet.at(dependent) == 0)
                    ready.emplace(rank.at(dependent), dependent);
    }

    if (order.size() != rank.size())
        throw std::runtime_error("Circular dependency detected in datasets");
    return order;
}

publish_service::publish_service(const context& ctx)
    : ctx_(ctx)
    , dependency_repo_(ctx_) {
    ORES_LOG_SEV(lg(), debug) << "publish_service initialized";
}

std::vector<domain::publication_result>
publish_service::publish(const std::vector<boost::uuids::uuid>& dataset_ids,
                         domain::publication_mode mode,
                         const std::string& published_by,
                         bool resolve_dependencies) {

    ORES_LOG_SEV(lg(), info) << "Publishing " << dataset_ids.size()
                             << " datasets with mode: " << mode
                             << ", resolve_dependencies: " << resolve_dependencies
                             << ", published_by: " << published_by;

    if (dataset_ids.empty()) {
        ORES_LOG_SEV(lg(), warn) << "No datasets specified for publication";
        return {};
    }

    // Resolve publication order (handles dependencies if requested)
    std::vector<domain::dataset> ordered_datasets;
    if (resolve_dependencies) {
        ordered_datasets = resolve_publication_order(dataset_ids);
    } else {
        // Just fetch the datasets in the order given
        for (const auto& id : dataset_ids) {
            auto datasets = dataset_repo_.read_latest(ctx_, boost::uuids::to_string(id));
            if (!datasets.empty()) {
                ordered_datasets.push_back(datasets.front());
            } else {
                ORES_LOG_SEV(lg(), warn) << "Dataset not found: " << id;
            }
        }
    }

    ORES_LOG_SEV(lg(), info) << "Publication order resolved: " << ordered_datasets.size()
                             << " datasets";

    // Build artefact type cache to avoid redundant DB queries
    auto artefact_type_cache = build_artefact_type_cache(ordered_datasets);
    ORES_LOG_SEV(lg(), debug) << "Built artefact type cache with " << artefact_type_cache.size()
                              << " entries";

    // Publish each dataset in order
    std::vector<domain::publication_result> results;
    results.reserve(ordered_datasets.size());

    for (const auto& dataset : ordered_datasets) {
        ORES_LOG_SEV(lg(), info) << "Publishing dataset: " << dataset.code << " (" << dataset.name
                                 << ")";

        auto result = publish_dataset(dataset, mode, published_by, artefact_type_cache);
        results.push_back(result);

        if (result.success) {
            ORES_LOG_SEV(lg(), info) << "Successfully published " << dataset.code
                                     << " - inserted: " << result.records_inserted
                                     << ", updated: " << result.records_updated
                                     << ", skipped: " << result.records_skipped
                                     << ", deleted: " << result.records_deleted;

            // Record in audit table
            record_publication(result, mode, published_by);
        } else {
            ORES_LOG_SEV(lg(), error)
                << "Failed to publish " << dataset.code << ": " << result.error_message;
        }
    }

    ORES_LOG_SEV(lg(), info) << "Publication complete: " << results.size() << " datasets processed";

    return results;
}

std::vector<domain::dataset>
publish_service::resolve_publication_order(const std::vector<boost::uuids::uuid>& dataset_ids) {

    ORES_LOG_SEV(lg(), debug) << "Resolving publication order for " << dataset_ids.size()
                              << " datasets";

    std::map<std::string, domain::dataset> datasets_by_code;
    std::vector<std::string> requested;
    requested.reserve(dataset_ids.size());
    for (const auto& id : dataset_ids) {
        auto datasets = dataset_repo_.read_latest(ctx_, boost::uuids::to_string(id));
        if (datasets.empty()) {
            ORES_LOG_SEV(lg(), warn) << "Dataset not found: " << id;
            continue;
        }
        const auto& dataset = datasets.front();
        if (datasets_by_code.emplace(dataset.code, dataset).second)
            requested.push_back(dataset.code);
    }

    const auto all_dependencies = dependency_repo_.read_latest();
    ORES_LOG_SEV(lg(), debug) << "Found " << all_dependencies.size() << " total dependencies";

    std::vector<std::string> codes;
    try {
        codes = publication_order(requested, all_dependencies);
    } catch (const std::runtime_error& e) {
        ORES_LOG_SEV(lg(), error) << e.what();
        throw;
    }

    if (codes.size() > datasets_by_code.size()) {
        ORES_LOG_SEV(lg(), debug) << "Fetching " << (codes.size() - datasets_by_code.size())
                                  << " additional dependency datasets";
        for (const auto& ds : dataset_repo_.read_latest(ctx_))
            datasets_by_code.emplace(ds.code, ds);
    }

    std::vector<domain::dataset> result;
    result.reserve(codes.size());
    for (const auto& code : codes) {
        const auto it = datasets_by_code.find(code);
        if (it == datasets_by_code.end()) {
            ORES_LOG_SEV(lg(), warn)
                << "Dataset " << code
                << " is a dependency of the publication but has no dataset row; it is left out";
            continue;
        }
        result.push_back(it->second);
    }

    ORES_LOG_SEV(lg(), debug) << "Publication order resolved: " << result.size() << " datasets";

    return result;
}


std::map<std::string, domain::artefact_type>
publish_service::build_artefact_type_cache(const std::vector<domain::dataset>& datasets) {

    ORES_LOG_SEV(lg(), debug) << "Building artefact type cache for " << datasets.size()
                              << " datasets";

    // Collect unique artefact type codes
    std::set<std::string> artefact_type_codes;
    for (const auto& dataset : datasets) {
        if (!dataset.artefact_type.empty())
            artefact_type_codes.insert(dataset.artefact_type);
    }

    // Fetch each artefact type once
    std::map<std::string, domain::artefact_type> cache;
    for (const auto& code : artefact_type_codes) {
        auto artefact_types = artefact_type_repo_.read_latest(ctx_, code);
        if (!artefact_types.empty()) {
            cache[code] = std::move(artefact_types.front());
        } else {
            ORES_LOG_SEV(lg(), warn) << "Artefact type not found: " << code;
        }
    }

    return cache;
}

domain::publication_result publish_service::publish_dataset(
    const domain::dataset& dataset,
    domain::publication_mode mode,
    const std::string& published_by,
    const std::map<std::string, domain::artefact_type>& artefact_type_cache) {

    ORES_LOG_SEV(lg(), debug) << "Publishing dataset: " << dataset.code
                              << " with artefact_type: " << dataset.artefact_type;

    domain::publication_result result;
    result.dataset_id = dataset.id;
    result.dataset_code = dataset.code;
    result.dataset_name = dataset.name;

    // The licences are refused here, before anything is dispatched, so an
    // install whose terms are not accepted stops while nothing has been
    // written. The check reads the publisher's own acceptance record and this
    // service keeps no copy of it.
    try {
        ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx_,
            "SELECT ores_dq_refuse_unaccepted_licences_fn($1)",
            {dataset.code},
            lg(),
            "refusing an install whose licences are not accepted");
    } catch (const std::exception& e) {
        result.success = false;
        result.error_message = e.what();
        ORES_LOG_SEV(lg(), warn) << result.error_message;
        return result;
    }

    if (dataset.artefact_type.empty()) {
        result.success = false;
        result.error_message = "Dataset has no artefact_type specified";
        ORES_LOG_SEV(lg(), warn) << result.error_message << " for dataset: " << dataset.code;
        return result;
    }

    // Look up the artefact_type from cache
    auto it = artefact_type_cache.find(dataset.artefact_type);
    if (it == artefact_type_cache.end()) {
        result.success = false;
        result.error_message = "Unknown artefact_type: " + dataset.artefact_type;
        ORES_LOG_SEV(lg(), warn) << result.error_message << " for dataset: " << dataset.code;
        return result;
    }

    const auto& artefact_type = it->second;

    if (!artefact_type.target_table.has_value() || artefact_type.target_table->empty()) {
        result.success = false;
        result.error_message = "Artefact type has no target_table: " + dataset.artefact_type;
        ORES_LOG_SEV(lg(), warn) << result.error_message << " for dataset: " << dataset.code;
        return result;
    }

    if (!artefact_type.target_subject.has_value() || artefact_type.target_subject->empty()) {
        result.success = false;
        result.error_message = "Artefact type has no target_subject: " + dataset.artefact_type;
        ORES_LOG_SEV(lg(), warn) << result.error_message << " for dataset: " << dataset.code;
        return result;
    }

    result.target_table = *artefact_type.target_table;
    return call_populate_function(dataset, artefact_type, mode, published_by);
}

void publish_service::record_publication(const domain::publication_result& result,
                                         domain::publication_mode mode,
                                         const std::string& published_by) {

    ORES_LOG_SEV(lg(), debug) << "Recording publication for dataset: " << result.dataset_code;

    // Build the INSERT query
    const auto sql = std::format(
        "INSERT INTO ores_dq_dataset_publications_tbl ("
        "tenant_id, dataset_id, dataset_code, mode, target_table, "
        "records_inserted, records_updated, records_skipped, records_deleted, published_by"
        ") VALUES ('{}', '{}', '{}', '{}', '{}', {}, {}, {}, {}, '{}')",
        ctx_.tenant_id().to_string(),
        boost::uuids::to_string(result.dataset_id),
        result.dataset_code,
        to_string(mode),
        result.target_table,
        result.records_inserted,
        result.records_updated,
        result.records_skipped,
        result.records_deleted,
        published_by);

    try {
        ores::database::query_builder::execute_raw_command(
            ctx_, sql, lg(), "Recording publication");
        ORES_LOG_SEV(lg(), debug) << "Publication recorded successfully";
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Failed to record publication: " << e.what();
    }
}

domain::publication_result
publish_service::call_populate_function(const domain::dataset& dataset,
                                        const domain::artefact_type& artefact_type,
                                        domain::publication_mode mode,
                                        const std::string& /*published_by*/) {

    domain::publication_result result;
    result.dataset_id = dataset.id;
    result.dataset_code = dataset.code;
    result.dataset_name = dataset.name;
    result.target_table = *artefact_type.target_table;

    const std::string mode_str = to_string(mode);
    const std::string function_name = *artefact_type.target_subject;
    const std::string dataset_id_str = boost::uuids::to_string(dataset.id);

    ORES_LOG_SEV(lg(), debug) << "Calling populate function: " << function_name
                              << ", mode: " << mode_str;

    const auto sql = std::format("SELECT * FROM {}('{}'::uuid, '{}'::uuid, '{}'::text)",
                                 function_name,
                                 dataset_id_str,
                                 ctx_.tenant_id().to_string(),
                                 mode_str);

    try {
        auto rows = ores::database::query_builder::execute_raw_multi_column_query(
            ctx_, sql, lg(), std::format("Calling {}", function_name));

        // Aggregate results from the function
        // The function returns (action, record_count) rows
        for (const auto& row : rows) {
            if (row.size() >= 2 && row[0].has_value() && row[1].has_value()) {
                const std::string action = *row[0];
                const auto count = static_cast<std::uint64_t>(std::stoll(*row[1]));

                if (action == "inserted") {
                    result.records_inserted += count;
                } else if (action == "updated") {
                    result.records_updated += count;
                } else if (action == "skipped") {
                    result.records_skipped += count;
                } else if (action == "deleted") {
                    result.records_deleted += count;
                }
            }
        }

        result.success = true;

        ORES_LOG_SEV(lg(), debug) << "Populate function completed: " << "inserted="
                                  << result.records_inserted
                                  << ", updated=" << result.records_updated
                                  << ", skipped=" << result.records_skipped
                                  << ", deleted=" << result.records_deleted;

    } catch (const std::exception& e) {
        result.success = false;
        result.error_message = e.what();
        ORES_LOG_SEV(lg(), error) << "Populate function failed: " << e.what();
    }

    return result;
}

std::vector<bundle_publishable_dataset>
publish_service::list_publishable_datasets(const std::vector<boost::uuids::uuid>& dataset_ids,
                                           bool resolve_dependencies) {

    ORES_LOG_SEV(lg(), debug) << "Resolving publishable datasets for " << dataset_ids.size()
                              << " IDs, resolve_dependencies=" << resolve_dependencies;

    std::vector<domain::dataset> ordered_datasets;
    if (resolve_dependencies) {
        ordered_datasets = resolve_publication_order(dataset_ids);
    } else {
        for (const auto& id : dataset_ids) {
            auto rows = dataset_repo_.read_latest(ctx_, boost::uuids::to_string(id));
            if (!rows.empty())
                ordered_datasets.push_back(rows.front());
            else
                ORES_LOG_SEV(lg(), warn) << "Dataset not found: " << id;
        }
    }

    auto cache = build_artefact_type_cache(ordered_datasets);

    std::vector<bundle_publishable_dataset> result;
    result.reserve(ordered_datasets.size());
    for (const auto& ds : ordered_datasets) {
        if (ds.artefact_type.empty()) {
            ORES_LOG_SEV(lg(), warn) << "Skipping dataset without artefact_type: " << ds.code;
            continue;
        }
        auto it = cache.find(ds.artefact_type);
        if (it == cache.end()) {
            ORES_LOG_SEV(lg(), warn) << "Artefact type not found for dataset: " << ds.code;
            continue;
        }
        if (!it->second.target_subject.has_value() || it->second.target_subject->empty()) {
            ORES_LOG_SEV(lg(), warn) << "No target_subject for dataset: " << ds.code;
            continue;
        }
        bundle_publishable_dataset entry;
        entry.dataset_id = boost::uuids::to_string(ds.id);
        entry.dataset_code = ds.code;
        entry.target_subject = *it->second.target_subject;
        result.push_back(std::move(entry));
    }

    ORES_LOG_SEV(lg(), debug) << "Resolved " << result.size() << " publishable datasets";
    return result;
}

namespace {

/** One column of a row as text, or an empty string when the row lacks it. */
std::string text_of(const std::vector<std::optional<std::string>>& row, std::size_t at) {
    if (at >= row.size() || !row[at])
        return {};
    return *row[at];
}

/** One column of a row as a number, or zero when the row lacks it. */
std::int64_t number_of(const std::vector<std::optional<std::string>>& row, std::size_t at) {
    const auto text = text_of(row, at);
    if (text.empty())
        return 0;
    return std::stoll(text);
}

/** One column of a row as a flag, or false when the row lacks it. */
bool flag_of(const std::vector<std::optional<std::string>>& row, std::size_t at) {
    const auto text = text_of(row, at);
    return text == "t" || text == "true";
}

} // namespace

std::vector<messaging::bundle_roster_bundle> publish_service::list_bundle_roster() {
    const auto sql = "SELECT bundle_code, bundle_name, description, level, dataset_count, "
                     "caller_may_publish FROM ores_dq_bundles_list_fn()";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_, sql, {}, lg(), "Reading the bundle roster");

    std::vector<messaging::bundle_roster_bundle> bundles;
    bundles.reserve(rows.size());
    for (const auto& row : rows) {
        messaging::bundle_roster_bundle bundle;
        bundle.code = text_of(row, 0);
        bundle.name = text_of(row, 1);
        bundle.description = text_of(row, 2);
        bundle.level = text_of(row, 3);
        bundle.dataset_count = number_of(row, 4);
        bundle.caller_may_publish = flag_of(row, 5);
        bundles.push_back(std::move(bundle));
    }

    ORES_LOG_SEV(lg(), debug) << "Read " << bundles.size() << " bundles for the roster";
    return bundles;
}

std::vector<messaging::bundle_roster_member>
publish_service::list_bundle_members(const std::string& bundle_code) {
    const auto sql = "SELECT display_order, dataset_code, dataset_name, artefact_type, "
                     "artefact_table, target_subject, has_dataset, has_artefact_type, "
                     "staged_count, is_publishable, optional, has_run, last_published_at, "
                     "last_published_by, last_outcome, last_inserted, last_updated, "
                     "last_skipped, last_deleted, last_instance_id "
                     "FROM ores_dq_bundle_datasets_list_fn($1)";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {bundle_code},
        lg(),
        std::format("Reading the members of bundle {}", bundle_code));

    std::vector<messaging::bundle_roster_member> members;
    members.reserve(rows.size());
    for (const auto& row : rows) {
        messaging::bundle_roster_member member;
        member.display_order = static_cast<int>(number_of(row, 0));
        member.dataset_code = text_of(row, 1);
        member.dataset_name = text_of(row, 2);
        member.artefact_type = text_of(row, 3);
        member.artefact_table = text_of(row, 4);
        member.target_subject = text_of(row, 5);
        member.has_dataset = flag_of(row, 6);
        member.has_artefact_type = flag_of(row, 7);
        member.staged_count = number_of(row, 8);
        member.is_publishable = flag_of(row, 9);
        member.optional = flag_of(row, 10);
        member.last_run.has_run = flag_of(row, 11);
        member.last_run.published_at = text_of(row, 12);
        member.last_run.published_by = text_of(row, 13);
        member.last_run.outcome = text_of(row, 14);
        member.last_run.inserted = number_of(row, 15);
        member.last_run.updated = number_of(row, 16);
        member.last_run.skipped = number_of(row, 17);
        member.last_run.deleted = number_of(row, 18);
        member.last_run.instance_id = text_of(row, 19);
        members.push_back(std::move(member));
    }

    ORES_LOG_SEV(lg(), debug) << "Read " << members.size() << " members of bundle " << bundle_code;
    return members;
}

publish_service::dataset_publish_level
publish_service::dataset_level(const std::string& dataset_code) {
    // A dataset may sit in more than one bundle, and the bundles may disagree
    // about the level: the seeded refdata.conventions is in a tenant bundle and
    // in a platform one. Taking the lowest bundle code would answer the tenant
    // level and admit a tenant to publish platform data, so the most restrictive
    // level wins: platform over world over tenant.
    //
    // A dataset a bundle does not carry has no level of its own, and its rows are
    // shared exactly when it lives in the system tenant. Stating that here rather
    // than skipping the dataset is what keeps a tenant from publishing the system
    // tenant's rows into itself through a dataset no bundle lists.
    const auto sql =
        "SELECT coalesce(string_agg(distinct b.level, ','), ''), "
        "coalesce(bool_or(d.tenant_id = ores_utility_system_tenant_id_fn()), false) "
        "FROM ores_dq_datasets_tbl d "
        "LEFT JOIN ores_dq_dataset_bundle_members_tbl m "
        "  ON m.dataset_code = d.code AND m.valid_to = ores_utility_infinity_timestamp_fn() "
        "LEFT JOIN ores_dq_dataset_bundles_tbl b "
        "  ON b.code = m.bundle_code AND b.valid_to = ores_utility_infinity_timestamp_fn() "
        "WHERE d.code = $1 AND d.valid_to = ores_utility_infinity_timestamp_fn() "
        "GROUP BY d.code";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {dataset_code},
        lg(),
        std::format("Reading the level of dataset {}", dataset_code));

    dataset_publish_level answer;
    if (rows.empty())
        return answer;

    answer.has_dataset = true;
    answer.in_system_tenant = flag_of(rows.front(), 1);

    const auto levels = text_of(rows.front(), 0);
    const auto has = [&](const std::string& one) {
        return ("," + levels + ",").find("," + one + ",") != std::string::npos;
    };
    if (has("platform")) {
        answer.level = "platform";
    } else if (has("world")) {
        answer.level = "world";
    } else if (has("tenant")) {
        answer.level = "tenant";
    }

    // A dataset the system tenant holds is shared whether or not a bundle states
    // so, and a bundle's platform or world level says the same thing. Everything
    // else belongs to the tenant that asked.
    answer.shared =
        answer.in_system_tenant || answer.level == "platform" || answer.level == "world";
    return answer;
}

messaging::dataset_preview_response
publish_service::dataset_preview(const std::string& dataset_code) {
    messaging::dataset_preview_response resp;
    resp.dataset_code = dataset_code;

    const auto level = dataset_level(dataset_code);
    if (!level.has_dataset) {
        resp.error_message = std::format("No such dataset: {}", dataset_code);
        return resp;
    }
    resp.level = level.level;
    resp.caller_may_publish = !level.shared;

    // A dataset is published through the bundle that carries it, and that bundle
    // states the member facts. A dataset no bundle carries has none of them, so
    // its own row answers what it can.
    const auto carrying = bundle_of_dataset(dataset_code);
    if (!carrying) {
        const auto facts = read_dataset_facts(dataset_code);
        resp.dataset_name = facts.name;
        resp.artefact_type = facts.artefact_type;
        resp.has_dataset = facts.has_dataset;
        resp.has_artefact_type = facts.has_artefact_type;
        resp.staged_count = facts.staged_count;
        resp.is_publishable = facts.has_dataset && facts.has_artefact_type;
        resp.success = true;
        return resp;
    }

    // One bundle's members, which is the read the roster and the plan use, so a
    // preview states what the run would state. The bundle's code is the one the
    // publish resolves, and the dataset is taken from it rather than from the
    // first code that matches: one code may name two rows, and the plan states
    // the one that can run.
    resp.bundle_code = *carrying;
    const auto members = list_bundle_members(*carrying);
    const messaging::bundle_roster_member* chosen = nullptr;
    for (const auto& member : members) {
        if (member.dataset_code != dataset_code)
            continue;
        if (chosen == nullptr || (!chosen->is_publishable && member.is_publishable))
            chosen = &member;
    }
    if (chosen == nullptr) {
        const auto facts = read_dataset_facts(dataset_code);
        resp.dataset_name = facts.name;
        resp.artefact_type = facts.artefact_type;
        resp.has_dataset = facts.has_dataset;
        resp.has_artefact_type = facts.has_artefact_type;
        resp.staged_count = facts.staged_count;
        resp.success = true;
        return resp;
    }

    resp.dataset_name = chosen->dataset_name;
    resp.artefact_type = chosen->artefact_type;
    resp.artefact_table = chosen->artefact_table;
    resp.target_subject = chosen->target_subject;
    resp.has_dataset = chosen->has_dataset;
    resp.has_artefact_type = chosen->has_artefact_type;
    resp.staged_count = chosen->staged_count;
    resp.is_publishable = chosen->is_publishable;
    resp.success = true;
    return resp;
}

std::vector<messaging::dataset_publication>
publish_service::list_dataset_publications(const std::string& dataset_code,
                                           const std::string& instance_id) {
    // A run is the narrower question, so it wins when a caller names both. The
    // log answers by dataset for a dataset's own page and by instance for the
    // receipt of a run, and both are reads of the same rows.
    const auto by_run = instance_id != "";
    const auto sql = by_run ? "SELECT dataset_code, instance_id::text, "
                              "to_char(published_at at time zone 'UTC', "
                              "'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
                              "published_by, mode, target_table, records_inserted, "
                              "records_updated, records_skipped, records_deleted, outcome, "
                              "messages::text "
                              "FROM ores_dq_dataset_publications_tbl "
                              "WHERE instance_id = $1::uuid "
                              "ORDER BY dataset_code" :
                              "SELECT dataset_code, coalesce(instance_id::text, ''), "
                              "to_char(published_at at time zone 'UTC', "
                              "'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
                              "published_by, mode, target_table, records_inserted, "
                              "records_updated, records_skipped, records_deleted, outcome, "
                              "messages::text "
                              "FROM ores_dq_dataset_publications_tbl "
                              "WHERE dataset_code = $1 "
                              "ORDER BY published_at DESC, id DESC";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {by_run ? instance_id : dataset_code},
        lg(),
        std::format("Reading the publications of {} {}",
                    by_run ? "run" : "dataset",
                    by_run ? instance_id : dataset_code));

    std::vector<messaging::dataset_publication> runs;
    runs.reserve(rows.size());
    for (const auto& row : rows) {
        messaging::dataset_publication run;
        run.dataset_code = text_of(row, 0);
        run.instance_id = text_of(row, 1);
        run.published_at = text_of(row, 2);
        run.published_by = text_of(row, 3);
        run.mode = text_of(row, 4);
        run.target_table = text_of(row, 5);
        run.records_inserted = number_of(row, 6);
        run.records_updated = number_of(row, 7);
        run.records_skipped = number_of(row, 8);
        run.records_deleted = number_of(row, 9);
        run.outcome = text_of(row, 10);
        run.messages = text_of(row, 11);
        runs.push_back(std::move(run));
    }
    return runs;
}

messaging::publication_runs_response
publish_service::list_publication_runs(int limit, int offset, const std::string& instance_id) {
    messaging::publication_runs_response resp;

    // A run is the rows that share an instance, so it is read by grouping them.
    // The newest row of a run is the last dataset it dispatched, which is the
    // instant a person means by "when that publish happened". A caller that names
    // an instance asks for that run and no other, which is what the run's own page
    // does: a page that read the newest fifty and searched them would answer
    // nothing at all for an older run.
    const auto one_run = !instance_id.empty();
    const auto sql = std::format(
        "SELECT instance_id::text, "
        "to_char(max(published_at) at time zone 'UTC', 'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
        "max(published_by), max(mode), count(*), "
        "coalesce(sum(records_inserted), 0), coalesce(sum(records_updated), 0), "
        "coalesce(sum(records_skipped), 0), coalesce(sum(records_deleted), 0), "
        "count(*) filter (where outcome = 'failed') "
        "FROM ores_dq_dataset_publications_tbl "
        "WHERE tenant_id = ores_iam_current_tenant_id_fn() AND instance_id IS NOT NULL {}"
        "GROUP BY instance_id "
        "ORDER BY max(published_at) DESC, instance_id "
        "LIMIT $1 OFFSET $2",
        one_run ? "AND instance_id = $3::uuid " : "");
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        one_run ?
            std::vector<std::optional<std::string>>{
                std::to_string(limit), std::to_string(offset), instance_id} :
            std::vector<std::optional<std::string>>{std::to_string(limit), std::to_string(offset)},
        lg(),
        std::format("Reading publication runs from {} ({})", offset, limit));

    resp.runs.reserve(rows.size());
    for (const auto& row : rows) {
        messaging::publication_run run;
        run.instance_id = text_of(row, 0);
        run.published_at = text_of(row, 1);
        run.published_by = text_of(row, 2);
        run.mode = text_of(row, 3);
        run.dataset_count = number_of(row, 4);
        run.records_inserted = number_of(row, 5);
        run.records_updated = number_of(row, 6);
        run.records_skipped = number_of(row, 7);
        run.records_deleted = number_of(row, 8);
        run.failed_count = number_of(row, 9);
        resp.runs.push_back(std::move(run));
    }

    // The count is of runs and not of rows, because that is what a page counts:
    // a list of 40 runs is not 40 rows of the log.
    const auto total = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        std::format("SELECT count(distinct instance_id) FROM ores_dq_dataset_publications_tbl "
                    "WHERE tenant_id = ores_iam_current_tenant_id_fn() "
                    "AND instance_id IS NOT NULL {}",
                    one_run ? "AND instance_id = $1::uuid" : ""),
        one_run ? std::vector<std::optional<std::string>>{instance_id} :
                  std::vector<std::optional<std::string>>{},
        lg(),
        "Counting the publication runs");
    resp.total = total.empty() ? 0 : number_of(total.front(), 0);
    resp.success = true;
    return resp;
}

messaging::dataset_contents_response publish_service::read_dataset_contents(
    const std::string& dataset_code, const std::string& table_name, int limit, int offset) {
    messaging::dataset_contents_response resp;

    const auto tables_sql = "SELECT table_name, display_order, columns, staged_count "
                            "FROM ores_dq_dataset_tables_fn($1)";
    const auto table_rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        tables_sql,
        {dataset_code},
        lg(),
        std::format("Reading the tables of dataset {}", dataset_code));

    resp.tables.reserve(table_rows.size());
    for (const auto& row : table_rows) {
        messaging::dataset_table table;
        table.table_name = text_of(row, 0);
        table.display_order = static_cast<int>(number_of(row, 1));
        table.columns = text_of(row, 2);
        table.staged_count = number_of(row, 3);
        resp.tables.push_back(std::move(table));
    }

    // A dataset whose artefact type is unknown stages into no table, which is
    // not the same answer as an empty one and is reported rather than shown.
    if (resp.tables.empty()) {
        resp.success = false;
        resp.error_message = std::format(
            "No dataset called {} is readable here, or its artefact type names no table",
            dataset_code);
        return resp;
    }

    resp.success = true;
    if (table_name.empty())
        return resp;

    // The table was listed a moment ago, so it is checked here rather than left
    // to the store's refusal: the answer is the same page of tables, and the
    // store's own exception names the portal and its parameters, which is not
    // what a screen should read.
    const auto known = std::any_of(resp.tables.begin(), resp.tables.end(), [&](const auto& table) {
        return table.table_name == table_name;
    });
    if (!known) {
        resp.success = false;
        resp.error_message = std::format("This dataset stages into no table called {}", table_name);
        return resp;
    }

    // A dataset no row names, or a table outside its family, makes the store
    // raise; that is a backstop here, since both were checked above.
    const auto rows_sql = "SELECT ores_dq_dataset_rows_fn($1, $2, $3, $4)::text";
    const auto row_rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        rows_sql,
        {dataset_code, table_name, std::to_string(limit), std::to_string(offset)},
        lg(),
        std::format("Reading the rows of {} in dataset {}", table_name, dataset_code));

    if (row_rows.empty() || row_rows.front().empty() || !row_rows.front().front().has_value()) {
        resp.success = false;
        resp.error_message = std::format("No rows were read from {}", table_name);
        return resp;
    }
    resp.rows = *row_rows.front().front();
    return resp;
}

messaging::dataset_profile_response
publish_service::read_dataset_profile(const std::string& dataset_code) {
    messaging::dataset_profile_response resp;

    // The methodologies are joined by the id the dataset names, and the upstream
    // dataset by the id it derives from, so the page is answered once rather than
    // three times. The timestamp shape is the wire's own, as the run log states
    // it, because a screen reads the same spelling from both reads.
    const auto sql =
        "SELECT d.code, d.name, d.description, d.business_context, "
        "d.domain_name, d.subject_area_name, d.catalog_name, "
        "d.origin_code, d.nature_code, d.treatment_code, "
        "d.source_system_id, d.license_info, d.coding_scheme_code, "
        "up.code, d.lineage_depth, "
        "to_char(d.as_of_date at time zone 'UTC', 'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
        "to_char(d.ingestion_timestamp at time zone 'UTC', 'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
        "d.version, d.modified_by, "
        "to_char(d.valid_from at time zone 'UTC', 'YYYY-MM-DD HH24:MI:SS.MS\"Z\"'), "
        "d.change_reason_code, d.change_commentary, "
        "m.id, m.name, m.version, m.description, m.logic_reference, m.implementation_details "
        "FROM ores_dq_datasets_tbl d "
        "LEFT JOIN ores_dq_datasets_tbl up ON up.id = d.upstream_derivation_id "
        "AND up.valid_to = ores_utility_infinity_timestamp_fn() "
        "LEFT JOIN ores_dq_methodologies_tbl m ON m.id = d.methodology_id "
        "AND m.valid_to = ores_utility_infinity_timestamp_fn() "
        "WHERE d.code = $1 AND d.valid_to = ores_utility_infinity_timestamp_fn() "
        // A code may be held twice: a tenant's own copy and the system tenant's.
        // The caller's own row is the one it may change, so it is drawn.
        "ORDER BY (d.tenant_id = ores_iam_current_tenant_id_fn()) DESC LIMIT 1";

    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {dataset_code},
        lg(),
        std::format("Reading the profile of dataset {}", dataset_code));

    if (rows.empty() || rows.front().empty()) {
        resp.success = false;
        resp.error_message = std::format("No dataset called {} is readable here", dataset_code);
        return resp;
    }

    const auto& row = rows.front();
    resp.record.code = text_of(row, 0);
    resp.record.name = text_of(row, 1);
    resp.record.description = text_of(row, 2);
    resp.record.business_context = text_of(row, 3);
    resp.record.domain_name = text_of(row, 4);
    resp.record.subject_area_name = text_of(row, 5);
    resp.record.catalog_name = text_of(row, 6);
    resp.classification.origin_code = text_of(row, 7);
    resp.classification.nature_code = text_of(row, 8);
    resp.classification.treatment_code = text_of(row, 9);
    resp.provenance.source_system = text_of(row, 10);
    resp.provenance.license = text_of(row, 11);
    resp.provenance.coding_scheme = text_of(row, 12);
    resp.provenance.upstream_dataset_code = text_of(row, 13);
    resp.provenance.lineage_depth = static_cast<int>(number_of(row, 14));
    resp.provenance.as_of_date = text_of(row, 15);
    resp.provenance.ingestion_timestamp = text_of(row, 16);
    resp.audit.version = static_cast<int>(number_of(row, 17));
    resp.audit.modified_by = text_of(row, 18);
    resp.audit.recorded_at = text_of(row, 19);
    resp.audit.change_reason_code = text_of(row, 20);
    resp.audit.change_commentary = text_of(row, 21);
    resp.methodology.id = text_of(row, 22);
    resp.methodology.name = text_of(row, 23);
    resp.methodology.version = static_cast<int>(number_of(row, 24));
    resp.methodology.description = text_of(row, 25);
    resp.methodology.logic_reference = text_of(row, 26);
    resp.methodology.implementation_details = text_of(row, 27);
    resp.success = true;
    return resp;
}

std::optional<std::string> publish_service::bundle_of_dataset(const std::string& dataset_code) {
    // No tenant predicate on purpose: a world or platform bundle's membership
    // rows sit in the system tenant, and the read policy admits them. A dataset
    // may be carried by several bundles; the answer names the lowest code, so the
    // page states which bundle it read rather than drawing a different one each
    // time.
    const auto sql = "SELECT bundle_code FROM ores_dq_dataset_bundle_members_tbl "
                     "WHERE dataset_code = $1 AND valid_to = ores_utility_infinity_timestamp_fn() "
                     "ORDER BY bundle_code LIMIT 1";
    auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {dataset_code},
        lg(),
        std::format("Reading the bundle that carries dataset {}", dataset_code));
    if (rows.empty() || rows.front().empty() || !rows.front().front().has_value())
        return std::nullopt;
    return *rows.front().front();
}

std::optional<std::string> publish_service::bundle_level(const std::string& bundle_code) {
    const auto sql = "SELECT level FROM ores_dq_dataset_bundles_tbl "
                     "WHERE code = $1 AND valid_to = ores_utility_infinity_timestamp_fn()";
    auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_, sql, {bundle_code}, lg(), std::format("Reading the level of bundle {}", bundle_code));
    if (rows.empty() || rows.front().empty() || !rows.front().front().has_value())
        return std::nullopt;
    return *rows.front().front();
}

std::vector<publish_service::bundle_member_ref>
publish_service::bundle_member_refs(const std::string& bundle_code) {
    // ores_dq_bundle_datasets_list_fn already does the dataset_code -> dataset_id
    // lookup and skips a code with no matching dataset record, so this is the
    // direct members that resolve to a row, in the bundle's own order.
    const auto sql = "SELECT dataset_id, optional FROM ores_dq_bundle_datasets_list_fn($1) "
                     "WHERE dataset_id IS NOT NULL ORDER BY display_order";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {bundle_code},
        lg(),
        std::format("Listing the member IDs of bundle {}", bundle_code));

    std::vector<bundle_member_ref> refs;
    refs.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() < 2 || !row[0].has_value())
            continue;
        try {
            refs.push_back({boost::lexical_cast<boost::uuids::uuid>(*row[0]),
                            database::repository::text_to_bool(row[1])});
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "Invalid dataset_id in bundle " << bundle_code << ": " << e.what();
        }
    }
    return refs;
}

std::vector<std::string>
publish_service::unresolved_bundle_members(const std::string& bundle_code) {
    const auto sql = "SELECT dataset_code FROM ores_dq_bundle_datasets_list_fn($1) "
                     "WHERE NOT has_dataset ORDER BY display_order";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {bundle_code},
        lg(),
        std::format("Listing unresolved bundle members for {}", bundle_code));

    std::vector<std::string> codes;
    codes.reserve(rows.size());
    for (const auto& row : rows) {
        if (!row.empty() && row.front().has_value())
            codes.push_back(*row.front());
    }
    return codes;
}

std::vector<bundle_publishable_dataset>
publish_service::list_bundle_publishable_datasets(const std::string& bundle_code,
                                                  bool resolve_dependencies) {

    ORES_LOG_SEV(lg(), debug) << "Listing publishable datasets for bundle: " << bundle_code
                              << ", resolve_dependencies=" << resolve_dependencies;

    // The dependency closure and target_subject/is_publishable filtering both
    // happen in list_publishable_datasets() below, the same core the ID-based
    // publish path uses. It has no notion of "optional" -- that is
    // bundle-membership metadata, not a dataset property -- so the flag is merged
    // back in afterwards by dataset ID.
    const auto refs = bundle_member_refs(bundle_code);

    // A member whose code names no dataset row is refused rather than skipped:
    // a silently smaller publish reports success, and the caller has no way to
    // learn that part of the bundle never ran.
    const auto unresolved = unresolved_bundle_members(bundle_code);
    if (!unresolved.empty())
        throw std::runtime_error(std::format(
            "Bundle {} names a dataset that does not exist: {}", bundle_code, unresolved.front()));

    std::vector<boost::uuids::uuid> member_ids;
    std::map<boost::uuids::uuid, bool> optional_by_id;
    member_ids.reserve(refs.size());
    for (const auto& ref : refs) {
        member_ids.push_back(ref.id);
        optional_by_id[ref.id] = ref.optional;
    }

    auto result = list_publishable_datasets(member_ids, resolve_dependencies);
    for (auto& entry : result) {
        try {
            auto it =
                optional_by_id.find(boost::lexical_cast<boost::uuids::uuid>(entry.dataset_id));
            entry.optional = it != optional_by_id.end() && it->second;
        } catch (const std::exception&) {
            entry.optional = false;
        }
    }

    ORES_LOG_SEV(lg(), debug) << "Found " << result.size() << " publishable datasets in bundle "
                              << bundle_code << " (" << member_ids.size() << " direct member(s))";

    return result;
}

publish_service::dataset_facts
publish_service::read_dataset_facts(const std::string& dataset_code) {
    dataset_facts facts;
    const auto sql = "SELECT d.name, d.artefact_type, coalesce(at.code, '') "
                     "FROM ores_dq_datasets_tbl d "
                     "LEFT JOIN ores_dq_artefact_types_tbl at ON at.code = d.artefact_type "
                     "WHERE d.code = $1 AND d.valid_to = ores_utility_infinity_timestamp_fn() "
                     "ORDER BY (d.tenant_id = ores_iam_current_tenant_id_fn()) DESC LIMIT 1";
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        sql,
        {dataset_code},
        lg(),
        std::format("Reading the facts of dataset {}", dataset_code));
    if (rows.empty()) {
        return facts;
    }
    facts.has_dataset = true;
    facts.name = text_of(rows.front(), 0);
    facts.artefact_type = text_of(rows.front(), 1);
    facts.has_artefact_type = !text_of(rows.front(), 2).empty();

    // The store states what a dataset has staged in one place, and it sums a
    // family of tables the same way the roster does, so the plan asks it rather
    // than counting a table of its own.
    const auto staged = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT coalesce(sum(staged_count), 0) FROM ores_dq_dataset_tables_fn($1)",
        {dataset_code},
        lg(),
        std::format("Counting the staged rows of dataset {}", dataset_code));
    if (!staged.empty())
        facts.staged_count = number_of(staged.front(), 0);
    return facts;
}

messaging::bundle_publish_plan_response
publish_service::bundle_publish_plan(const std::string& bundle_code,
                                     const std::vector<std::string>& opted_in_datasets) {
    messaging::bundle_publish_plan_response resp;

    const auto level = bundle_level(bundle_code);
    if (!level) {
        resp.error_message = std::format("No such bundle: {}", bundle_code);
        return resp;
    }
    resp.level = *level;

    // A bundle that names a dataset no dataset row answers is refused by the
    // publish, and the plan states the same refusal in the same words: a plan
    // that drew the rest of the run would promise a workflow the publish never
    // starts.
    const auto unresolved = unresolved_bundle_members(bundle_code);
    if (!unresolved.empty()) {
        resp.error_message = std::format(
            "Bundle {} names a dataset that does not exist: {}", bundle_code, unresolved.front());
        return resp;
    }

    const auto members = list_bundle_members(bundle_code);
    // One code may name more than one dataset row -- the same dataset staged in
    // two tenants -- and the rows disagree about the artefact type. The plan
    // states the member that can run, because that is the one the closure
    // dispatches; the other is a copy the publish never sees.
    std::map<std::string, const messaging::bundle_roster_member*> member_by_code;
    for (const auto& member : members) {
        const auto found = member_by_code.find(member.dataset_code);
        if (found == member_by_code.end() ||
            (!found->second->is_publishable && member.is_publishable))
            member_by_code[member.dataset_code] = &member;
    }

    // Every member resolved above, so the closure the publish resolves is the
    // one the plan draws.
    const auto refs = bundle_member_refs(bundle_code);
    std::vector<boost::uuids::uuid> member_ids;
    member_ids.reserve(refs.size());
    for (const auto& ref : refs)
        member_ids.push_back(ref.id);
    const auto closure = list_publishable_datasets(member_ids, true);

    /*
     * The facts a plan entry states, which the roster and the dataset read word
     * differently: one names the dataset field by field, the other aggregates.
     * Copying them in one place keeps the two sources from drifting apart.
     */
    const auto state_facts = [](messaging::bundle_publish_plan_entry& planned,
                                const std::string& name,
                                const std::string& artefact_type,
                                bool has_dataset,
                                bool has_artefact_type,
                                int staged_count) {
        planned.dataset_name = name;
        planned.artefact_type = artefact_type;
        planned.has_dataset = has_dataset;
        planned.has_artefact_type = has_artefact_type;
        planned.staged_count = staged_count;
    };

    std::vector<messaging::bundle_publish_plan_entry> planned_entries;
    std::set<std::string> seen;
    int run_position = 0;
    planned_entries.reserve(closure.size() + members.size());
    for (const auto& entry : closure) {
        messaging::bundle_publish_plan_entry planned;
        planned.dataset_code = entry.dataset_code;
        planned.target_subject = entry.target_subject;

        const auto member = member_by_code.find(entry.dataset_code);
        if (member != member_by_code.end()) {
            const auto& facts = *member->second;
            state_facts(planned,
                        facts.dataset_name,
                        facts.artefact_type,
                        facts.has_dataset,
                        facts.has_artefact_type,
                        facts.staged_count);
            planned.is_member = true;
            planned.optional = facts.optional;
        } else {
            // A dataset the bundle does not list, pulled in because a member needs
            // it. It is never optional: a prerequisite is not something a caller
            // opts in or out of.
            const auto facts = read_dataset_facts(entry.dataset_code);
            state_facts(planned,
                        facts.name,
                        facts.artefact_type,
                        facts.has_dataset,
                        facts.has_artefact_type,
                        facts.staged_count);
        }

        const auto included =
            !planned.optional ||
            std::find(opted_in_datasets.begin(), opted_in_datasets.end(), planned.dataset_code) !=
                opted_in_datasets.end();
        planned.in_run = included;
        // The position counts the run's own steps and not the closure's rows: a
        // member nobody opted in to is not a step, so it takes no number and
        // leaves none behind it.
        if (included)
            planned.position = ++run_position;
        seen.insert(planned.dataset_code);
        planned_entries.push_back(std::move(planned));
    }

    // A member the closure left out is still a member, and a run that dropped it
    // silently reports a smaller publish as the whole of it. The roster's order
    // lists them, because the run's order has no place for a dataset it does not
    // dispatch.
    for (const auto& member : members) {
        if (seen.count(member.dataset_code) != 0)
            continue;
        messaging::bundle_publish_plan_entry planned;
        planned.dataset_code = member.dataset_code;
        planned.target_subject = member.target_subject;
        state_facts(planned,
                    member.dataset_name,
                    member.artefact_type,
                    member.has_dataset,
                    member.has_artefact_type,
                    member.staged_count);
        planned.is_member = true;
        planned.optional = member.optional;
        planned.in_run = false;
        planned.position = 0;
        planned_entries.push_back(std::move(planned));
    }

    const auto in_run = std::count_if(
        planned_entries.begin(), planned_entries.end(), [](const auto& one) { return one.in_run; });
    resp.entries = std::move(planned_entries);
    resp.success = true;

    ORES_LOG_SEV(lg(), debug) << "Planned bundle " << bundle_code << ": " << in_run
                              << " dataset(s) in the run, " << resp.entries.size() - in_run
                              << " left out";
    return resp;
}

}
