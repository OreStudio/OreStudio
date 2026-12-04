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
#include "ores.dq.core/messaging/publish_from_dq_handler.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.dq.api/messaging/publish_from_dq_protocol.hpp"
#include "ores.dq.api/messaging/record_publication.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <algorithm>
#include <array>
#include <format>
#include <string>

namespace ores::dq::messaging {

using namespace ores::logging;
using namespace ores::database::repository;
using ores::service::messaging::workflow_step_context;

namespace {

inline std::string_view logger_name = "ores.dq.messaging.publish_from_dq_handler";
auto& lg() {
    static auto instance = make_logger(logger_name);
    return instance;
}

/**
 * @brief Derives the SQL function name from the NATS subject.
 *
 * Converts "dq.v1.ops.publish_coding_schemes_from_dq" to
 * "ores_dq_coding_schemes_publish_fn". Any namespace prefix, such as
 * "ores.dev.local3.", is ignored.
 */
std::string subject_to_fn(std::string_view subject) {
    // The operation is the last segment of a reserved-namespace subject:
    // dq.v1.ops.publish_coding_schemes_from_dq names
    // ores_dq_coding_schemes_publish_fn.
    constexpr std::string_view ops = "v1.ops.";
    const auto pos = subject.find(ops);
    if (pos == std::string_view::npos)
        return {};
    auto operation = std::string(subject.substr(pos + ops.size()));
    constexpr std::string_view lead = "publish_";
    constexpr std::string_view tail = "_from_dq";
    if (operation.rfind(lead, 0) != 0 || operation.size() <= lead.size() + tail.size())
        return {};
    operation = operation.substr(lead.size(), operation.size() - lead.size() - tail.size());
    return "ores_dq_" + operation + "_publish_fn";
}

/**
 * @brief Allow-list of SQL functions subject_to_fn() may resolve to.
 *
 * Each entry corresponds to one literal queue_subscribe subject in
 * registrar.cpp, so subject_to_fn() can only ever produce one of the
 * entries below. It is written generically, though, so a future wildcard
 * subscription (e.g. "dq.v1.*.publish-from-dq") would make fn_name
 * publisher-influenced and interpolated directly into raw SQL. Check
 * against this allow-list before use so that remains safe if such a
 * subscription is ever added — extend the list, not just the subscription,
 * when a new entity is wired up.
 */
bool is_known_fn(std::string_view fn_name) {
    static constexpr std::array<std::string_view, 6> known = {
        "ores_dq_ip2country_publish_fn",
        "ores_dq_coding_schemes_publish_fn",
        "ores_dq_badge_severities_publish_fn",
        "ores_dq_badge_definitions_publish_fn",
        "ores_dq_code_domains_publish_fn",
        "ores_dq_badge_mappings_publish_fn"};
    return std::find(known.begin(), known.end(), fn_name) != known.end();
}

} // namespace

publish_from_dq_handler::publish_from_dq_handler(ores::nats::service::client& nats,
                                                 const ores::database::context& ctx)
    : nats_(nats)
    , ctx_(ctx) {}

void publish_from_dq_handler::handle(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();

    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        // Not a step command at all, so there is no step to fail and nothing
        // a second delivery would achieve.
        std::move(delivery).reject();
        return;
    }

    const std::string_view sv(reinterpret_cast<const char*>(msg.data.data()), msg.data.size());
    auto parsed =
        ores::utility::codec::json::read_expected<ores::dq::messaging::publish_from_dq_command>(sv);
    if (!parsed) {
        wf->fail("Failed to decode publish_from_dq_command: " + std::string(parsed.error()));
        std::move(delivery).commit();
        return;
    }
    const auto& cmd = *parsed;

    const auto fn_name = subject_to_fn(msg.subject);
    if (fn_name.empty() || !is_known_fn(fn_name)) {
        wf->fail("Unknown DQ publish-from-dq subject: " + std::string(msg.subject));
        std::move(delivery).commit();
        return;
    }

    ORES_LOG_SEV(lg(), info) << "publish_from_dq: fn=" << fn_name << " dataset=" << cmd.dataset_id
                             << " mode=" << cmd.mode << " step=" << wf->step_id;

    // Bound before the attempt, so a run that fails is recorded under the tenant
    // it was to write for.
    auto tenant_ctx = ores::database::service::tenant_context::with_tenant(ctx_, wf->tenant_id);

    try {

        // A dataset names the licences its values come under, and the store holds no
        // acceptance of its own: it reads the one provisioning records and raises before a row
        // is written, naming the licence, its terms page and the code to accept. This is the
        // step both the single-dataset install and the bundle install run, so neither can skip
        // the check, and a dataset the catalogue does not hold has no licence to read.
        ores::database::query_builder::execute_parameterized_multi_column_query(
            tenant_ctx,
            "SELECT ores_dq_refuse_unaccepted_licences_fn(d.code) FROM ores_dq_datasets_tbl d "
            "WHERE d.id = $1::uuid AND d.valid_to = ores_utility_infinity_timestamp_fn()",
            {cmd.dataset_id},
            lg(),
            "Refusing an install whose licences are not accepted");

        const auto sql = std::format(
            "SELECT action, record_count FROM {}($1::uuid, $2::uuid, $3::text, $4::jsonb)",
            fn_name);
        const std::string params_json = cmd.params_json.empty() ? "{}" : cmd.params_json;

        auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            tenant_ctx, sql, {cmd.dataset_id, cmd.tenant_id, cmd.mode, params_json}, lg(), fn_name);

        ores::dq::messaging::publish_from_dq_result result;
        result.success = true;
        for (const auto& row : rows) {
            if (row.size() >= 2 && row[0].has_value() && row[1].has_value()) {
                const auto count = static_cast<std::uint64_t>(std::stoll(*row[1]));
                if (*row[0] == "inserted")
                    result.records_inserted += count;
                else if (*row[0] == "updated")
                    result.records_updated += count;
                else if (*row[0] == "skipped")
                    result.records_skipped += count;
                else if (*row[0] == "deleted")
                    result.records_deleted += count;
            }
        }

        ORES_LOG_SEV(lg(), info) << "publish_from_dq complete: fn=" << fn_name
                                 << " inserted=" << result.records_inserted
                                 << " updated=" << result.records_updated;

        std::vector<ores::dq::messaging::publication_note> notes;
        auto outcome = std::string("published");
        if (result.records_skipped > 0) {
            outcome = "published_with_warnings";
            notes.push_back(
                {.severity = "warning",
                 .text = std::format("{} row(s) were skipped.", result.records_skipped)});
        }
        wf->complete(ores::utility::codec::json::write(result));
        ores::dq::messaging::record_publication(tenant_ctx,
                                                cmd.dataset_id,
                                                wf->instance_id,
                                                cmd.mode,
                                                static_cast<std::int64_t>(result.records_inserted),
                                                static_cast<std::int64_t>(result.records_updated),
                                                static_cast<std::int64_t>(result.records_skipped),
                                                static_cast<std::int64_t>(result.records_deleted),
                                                outcome,
                                                notes,
                                                lg());
        std::move(delivery).commit();

    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "publish_from_dq failed: fn=" << fn_name
                                  << " error=" << e.what();
        ores::dq::messaging::record_publication(
            tenant_ctx,
            cmd.dataset_id,
            wf->instance_id,
            cmd.mode,
            0,
            0,
            0,
            0,
            "failed",
            std::vector<ores::dq::messaging::publication_note>{
                ores::dq::messaging::publication_note{.severity = "error", .text = e.what()}},
            lg());
        wf->fail(e.what());
        // The failure reaches the engine, so the delivery is done with.
        std::move(delivery).commit();
    }
}

}
