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
#ifndef ORES_DQ_CORE_MESSAGING_PUBLISH_HANDLER_HPP
#define ORES_DQ_CORE_MESSAGING_PUBLISH_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.dq.api/messaging/publish_bundle_protocol.hpp"
#include "ores.dq.api/messaging/publish_datasets_protocol.hpp"
#include "ores.dq.api/messaging/publish_params.hpp"
#include "ores.dq.api/workflow/bundle_publish_workflow.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/correlation.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.workflow.api/messaging/workflow_protocol.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <format>
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::dq::messaging {

using ores::service::messaging::reply;
using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using namespace ores::logging;

namespace {
inline auto& publish_handler_lg() {
    static auto instance = ores::logging::make_logger("ores.dq.messaging.publish_handler");
    return instance;
}
} // namespace

/**
 * @brief The two publication verbs: a named set of datasets, and a bundle.
 *
 * Both verbs resolve their datasets to the same publishable entries and then
 * dispatch the same bundle-publish workflow, so they share one class and one
 * dispatch helper. Neither is a CRUD verb over an entity, so neither can be
 * derived from an entity model; the handler stays hand-written beside the
 * =publish_bundle= and =publish_datasets= operation models that declare its
 * messages.
 *
 * The seam the official adapter crosses when it installs a public-history cache
 * is stated once, on the task that owns it: who calls the verb, with which
 * identity, what a refusal leaves behind, and what the adapter reads next.
 * See [[id:980B665E-8E1F-4F7F-B7D3-D943594DFC41][Load the snapshot into the
 * tenant before the first fetch]], section *The install contract, in one place*.
 */
class publish_handler {
public:
    publish_handler(ores::nats::service::client& nats,
                    const ores::database::context& ctx,
                    std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void publish_datasets(ores::nats::message msg) {
        ORES_LOG_SEV(publish_handler_lg(), debug) << "Handling " << msg.subject;
        const auto correlation_id = ores::nats::extract_or_generate_correlation_id(msg);

        auto req = decode<publish_datasets_request>(msg);
        if (!req) {
            ORES_LOG_SEV(publish_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "dq::datasets:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        try {
            const bool by_code = !req->dataset_code.empty();
            if (by_code && !req->dataset_ids.empty()) {
                publish_datasets_response resp;
                resp.success = false;
                resp.message =
                    "Name the dataset by its code or by its id, not both: " + req->dataset_code;
                reply(nats_, msg, resp);
                return;
            }
            if (!by_code && req->dataset_ids.empty()) {
                publish_datasets_response resp;
                resp.success = false;
                resp.message = "No dataset named: state a dataset_code or dataset_ids.";
                reply(nats_, msg, resp);
                return;
            }

            service::publish_service svc(ctx);

            // A caller that holds no roster names the dataset by code: an adapter
            // knows the name the catalogue gives the history it installs and would
            // otherwise read every dataset to turn one code into an id.
            std::vector<std::string> dataset_ids = req->dataset_ids;
            if (by_code) {
                const auto dataset = svc.dataset_by_code(req->dataset_code);
                if (!dataset) {
                    const auto nearest = service::publish_service::suggest_dataset_code(
                        req->dataset_code, svc.dataset_codes());
                    publish_datasets_response resp;
                    resp.success = false;
                    resp.message = nearest ? "No such dataset: " + req->dataset_code +
                                                 ". The nearest code is " + *nearest + "." :
                                             "No such dataset: " + req->dataset_code +
                                                 ", and the catalogue is empty.";
                    reply(nats_, msg, resp);
                    return;
                }
                dataset_ids.push_back(boost::uuids::to_string(dataset->id));
            }

            boost::uuids::string_generator str_gen;
            std::vector<boost::uuids::uuid> uuids;
            uuids.reserve(dataset_ids.size());
            for (const auto& id : dataset_ids)
                uuids.push_back(str_gen(id));

            const auto entries = svc.list_publishable_datasets(uuids, req->resolve_dependencies);

            // The level decides the tenant a publish writes into. A platform or
            // world dataset belongs to the system tenant and is published by it
            // alone, because a tenant that published one would hold a second copy
            // of rows the model forbids from existing twice. The level is read
            // from the bundle that carries each dataset and never from the
            // caller: a caller who could state their own level would publish the
            // system tenant's rows into their own tenant by claiming 'tenant'.
            //
            // The verdict comes from the level read rather than from a second
            // comparison here, so the preview a screen reads and this refusal are
            // the same decision and cannot drift apart.
            for (const auto& entry : entries) {
                const auto level = svc.dataset_level(entry.dataset_code);

                // A dataset the level cannot be read for is not published: an
                // unreadable level is not a permissive one, and the verb states
                // what it could not read rather than starting a run blind.
                if (!level.has_dataset) {
                    publish_datasets_response resp;
                    resp.success = false;
                    resp.message = "No such dataset: " + entry.dataset_code;
                    reply(nats_, msg, resp);
                    return;
                }
                if (level.caller_may_publish)
                    continue;
                ORES_LOG_SEV(publish_handler_lg(), warn)
                    << "Refused dataset publish: dataset=" << entry.dataset_code
                    << " level=" << level.level
                    << " caller_is_system_tenant=" << level.caller_is_system_tenant
                    << " caller=" << ctx.tenant_id().to_string();
                publish_datasets_response resp;
                resp.success = false;
                resp.message =
                    level.level.empty() ?
                        std::format("Dataset {} holds the system tenant's rows, and only the "
                                    "system tenant may publish it. A tenant reads these rows "
                                    "where they lie.",
                                    entry.dataset_code) :
                        std::format("Dataset {} publishes into the system tenant, and a {} "
                                    "dataset is published only by it. A tenant reads these rows "
                                    "where they lie.",
                                    entry.dataset_code,
                                    level.level);
                reply(nats_, msg, resp);
                return;
            }

            if (auto refusal = refusal_of(svc, entries)) {
                ORES_LOG_SEV(publish_handler_lg(), warn) << "Refused dataset publish: " << *refusal;
                publish_datasets_response resp;
                resp.success = false;
                resp.message = *refusal;
                reply(nats_, msg, resp);
                return;
            }

            if (entries.empty()) {
                publish_datasets_response resp;
                resp.success = false;
                resp.message = "No publishable datasets found";
                reply(nats_, msg, resp);
                return;
            }

            dataset_publish_params params;
            if (ctx.party_id())
                params.party_id = boost::uuids::to_string(*ctx.party_id());

            const auto instance_id = start_publish_workflow(entries,
                                                            std::string{},
                                                            req->published_by,
                                                            req->mode,
                                                            build_params_json(params),
                                                            correlation_id,
                                                            ctx,
                                                            msg);

            publish_datasets_response resp;
            resp.success = true;
            resp.instance_id = instance_id;
            resp.datasets_dispatched = static_cast<int>(entries.size());
            ORES_LOG_SEV(publish_handler_lg(), info)
                << "Datasets publish workflow started: instance=" << instance_id
                << " datasets=" << entries.size();
            reply(nats_, msg, resp);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(publish_handler_lg(), error) << msg.subject << " failed: " << e.what();
            publish_datasets_response resp;
            resp.success = false;
            resp.message = e.what();
            reply(nats_, msg, resp);
        }
    }

    void publish_bundle(ores::nats::message msg) {
        ORES_LOG_SEV(publish_handler_lg(), debug) << "Handling " << msg.subject;
        const auto correlation_id = ores::nats::extract_or_generate_correlation_id(msg);

        auto req = decode<publish_bundle_request>(msg);
        if (!req) {
            ORES_LOG_SEV(publish_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            return;
        }
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "dq::datasets:write")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        try {
            service::publish_service svc(ctx);

            // The level decides the target tenant. A platform or world bundle
            // writes into the system tenant once, and a tenant reads those rows
            // where they lie, so admitting only the system tenant keeps the
            // second copy the model forbids from ever existing. A tenant bundle
            // writes into the tenant that asked, which is the caller's.
            const auto level = svc.bundle_level(req->bundle_code);
            if (!level) {
                publish_bundle_response resp;
                resp.success = false;
                resp.error_message = "No such bundle: " + req->bundle_code;
                reply(nats_, msg, resp);
                return;
            }
            const bool shared = *level == "platform" || *level == "world";
            if (!shared && *level != "tenant") {
                publish_bundle_response resp;
                resp.success = false;
                resp.error_message =
                    "Bundle " + req->bundle_code + " states an unknown level: " + *level;
                reply(nats_, msg, resp);
                return;
            }
            if (shared) {
                // Compared as a uuid, not as text: the constant is written for
                // SQL and the caller's tenant arrives as a value.
                static const auto system_tenant = boost::uuids::string_generator{}(
                    ores::database::service::tenant_context::system_tenant_id);
                const auto caller = ctx.tenant_id().to_uuid();
                if (caller != system_tenant) {
                    ORES_LOG_SEV(publish_handler_lg(), warn)
                        << "Refused bundle publish: bundle=" << req->bundle_code
                        << " level=" << *level << " caller=" << caller;
                    publish_bundle_response resp;
                    resp.success = false;
                    resp.error_message = "Bundle " + req->bundle_code +
                                         " publishes into the system tenant, and a " + *level +
                                         " bundle is published only by it. A tenant reads these "
                                         "rows where they lie.";
                    reply(nats_, msg, resp);
                    return;
                }
            }

            auto entries = svc.list_bundle_publishable_datasets(req->bundle_code);

            // A bundle's optional members never publish by default -- only its
            // always-included (non-optional) members do. opted_in_datasets names
            // which optional members to additively pull in on top of those; it is
            // not a whitelist over the whole bundle, so a caller opting in to one
            // large GLEIF dataset still gets every non-optional member (badges,
            // fpml.* codes, countries, calendars, ...) alongside it.
            // The caller's parameters, with the party the session knows and the
            // request does not: a step whose target publishes for a party would
            // otherwise be refused for want of a value this handler already has.
            const auto params = build_params_json(
                req->params_json,
                ctx.party_id() ? std::optional(boost::uuids::to_string(*ctx.party_id())) :
                                 std::nullopt);

            // The filter reads the parameters the steps will carry, so what is
            // opted in to and what is published cannot be two different lists.
            std::vector<std::string> allowed;
            if (auto parsed =
                    ores::utility::codec::json::read_expected<publish_bundle_params>(params))
                allowed = parsed->opted_in_datasets;
            entries.erase(std::remove_if(entries.begin(),
                                         entries.end(),
                                         [&](const auto& e) {
                                             return e.optional &&
                                                    std::find(allowed.begin(),
                                                              allowed.end(),
                                                              e.dataset_code) == allowed.end();
                                         }),
                          entries.end());
            ORES_LOG_SEV(publish_handler_lg(), debug)
                << "optional-member filter applied: " << entries.size() << " datasets retained";

            if (auto refusal = refusal_of(svc, entries)) {
                ORES_LOG_SEV(publish_handler_lg(), warn)
                    << "Refused bundle publish: bundle=" << req->bundle_code << " " << *refusal;
                publish_bundle_response resp;
                resp.success = false;
                resp.error_message = *refusal;
                reply(nats_, msg, resp);
                return;
            }

            if (entries.empty()) {
                publish_bundle_response resp;
                resp.success = false;
                resp.error_message = "No publishable datasets in bundle: " + req->bundle_code;
                reply(nats_, msg, resp);
                return;
            }

            const auto instance_id = start_publish_workflow(entries,
                                                            req->bundle_code,
                                                            req->published_by,
                                                            req->mode,
                                                            params,
                                                            correlation_id,
                                                            ctx,
                                                            msg);

            publish_bundle_response resp;
            resp.success = true;
            resp.instance_id = instance_id;
            resp.datasets_dispatched = static_cast<int>(entries.size());
            ORES_LOG_SEV(publish_handler_lg(), info)
                << "Bundle publish workflow started: bundle=" << req->bundle_code
                << " instance=" << instance_id << " datasets=" << entries.size();
            reply(nats_, msg, resp);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(publish_handler_lg(), error) << msg.subject << " failed: " << e.what();
            publish_bundle_response resp;
            resp.success = false;
            resp.error_message = e.what();
            reply(nats_, msg, resp);
        }
    }

private:
    /**
     * @brief The first entry whose licences are not accepted, or nothing where all are.
     *
     * Both verbs resolve their own set and dispatch it, so the check lives here rather than
     * in each loop: a dataset is installed only where the terms of every licence it names
     * have been accepted.
     */
    std::optional<std::string>
    refusal_of(service::publish_service& svc,
               const std::vector<service::bundle_publishable_dataset>& entries) {
        for (const auto& entry : entries)
            if (auto accepted = svc.refuse_unaccepted_licences(entry.dataset_code); !accepted)
                return accepted.error();
        return std::nullopt;
    }

    /**
     * @brief Starts the bundle-publish workflow for resolved datasets.
     *
     * The workflow is shared by both verbs: each resolves its own dataset set,
     * and both dispatch the same per-dataset publish_from_dq_command. A direct
     * publication leaves =bundle_code= empty, because it names no bundle.
     *
     * @return The workflow instance id the caller reports back.
     */
    std::string
    start_publish_workflow(const std::vector<service::bundle_publishable_dataset>& entries,
                           const std::string& bundle_code,
                           const std::string& published_by,
                           const std::string& mode,
                           const std::string& params_json,
                           const std::string& correlation_id,
                           const ores::database::context& ctx,
                           const ores::nats::message& msg) {
        const auto tenant_id = boost::uuids::to_string(ctx.tenant_id().to_uuid());

        ores::dq::workflow::bundle_publish_workflow_request wf_req;
        wf_req.bundle_code = bundle_code;
        wf_req.tenant_id = tenant_id;
        wf_req.published_by = published_by;
        for (const auto& entry : entries) {
            ores::dq::workflow::bundle_publish_workflow_dataset ds;
            ds.dataset_id = entry.dataset_id;
            ds.dataset_code = entry.dataset_code;
            ds.target_subject = entry.target_subject;
            ds.mode = mode;
            ds.params_json = params_json;
            wf_req.datasets.push_back(std::move(ds));
        }

        boost::uuids::random_generator rng;
        const auto instance_id = boost::uuids::to_string(rng());

        ores::workflow::messaging::start_workflow_message start_msg;
        start_msg.type = "bundle_publish_workflow";
        start_msg.tenant_id = tenant_id;
        start_msg.request_json = ores::utility::codec::json::write(wf_req);
        start_msg.correlation_id = correlation_id;
        start_msg.instance_id = instance_id;

        nats_.js_publish(
            ores::workflow::messaging::start_workflow_message::nats_subject,
            ores::nats::default_wire_codec().encode(start_msg),
            ores::nats::headers::with_publish_identity(
                ores::nats::service::forwarded_caller_headers(msg), start_msg.instance_id));
        return instance_id;
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

} // namespace ores::dq::messaging

#endif
