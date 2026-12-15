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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_PROVISIONING_STEP_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_PROVISIONING_STEP_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/pq/store_error.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.iam.api/workflow/provision_step_arguments.hpp"
#include "ores.iam.api/workflow/provision_tenant_workflow.hpp"
#include "ores.iam.client/client/service_token_provider.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/datum/schema.hpp"
#include "ores.marketdata.api/messaging/curve_publish_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/feed_protocol.hpp"
#include "ores.marketdata.api/messaging/fx_forward_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.api/messaging/published_curves_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/route_protocol.hpp"
#include "ores.marketdata.api/messaging/subscription_protocol.hpp"
#include "ores.marketdata.core/messaging/party_curve_blueprints.hpp"
#include "ores.marketdata.core/messaging/party_forward_blueprints.hpp"
#include "ores.marketdata.core/messaging/party_ir_vol_surface_blueprints.hpp"
#include "ores.marketdata.core/messaging/party_surface_blueprints.hpp"
#include "ores.marketdata.core/messaging/surface_findings.hpp"
#include "ores.marketdata.core/repository/feed_repository.hpp"
#include "ores.marketdata.core/repository/feed_scope_repository.hpp"
#include "ores.marketdata.core/repository/market_data_mapping_repository.hpp"
#include "ores.marketdata.core/repository/market_data_vendor_instrument_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/route_repository.hpp"
#include "ores.marketdata.core/repository/subscription_repository.hpp"
#include "ores.marketdata.core/service/route_service.hpp"
#include "ores.marketdata.core/service/subscription_service.hpp"
#include "ores.marketdata.service/app/curve_candidate_service.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/app/fx_forward_publication_kind.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_calibration_service.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_publication_kind.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_service.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_publication_kind.hpp"
#include "ores.marketdata.service/app/named_by.hpp"
#include "ores.marketdata.service/app/publication_kind_codes.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.marketdata.service/messaging/approval_gated_curve_publish_handler.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.platform/concurrency/backoff.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.api/messaging/fx_forward_blueprint_protocol.hpp"
#include "ores.refdata.api/messaging/fx_vol_surface_blueprint_protocol.hpp"
#include "ores.refdata.api/messaging/fx_vol_surface_pillar_protocol.hpp"
#include "ores.refdata.api/messaging/fx_vol_surface_pillar_source_protocol.hpp"
#include "ores.refdata.api/messaging/ir_curve_bootstrap_config_protocol.hpp"
#include "ores.refdata.api/messaging/ir_curve_bootstrap_pillar_protocol.hpp"
#include "ores.refdata.api/messaging/ir_vol_surface_blueprint_protocol.hpp"
#include "ores.refdata.api/messaging/party_protocol.hpp"
#include "ores.refdata.core/repository/fx_forward_blueprint_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_repository.hpp"
#include "ores.refdata.core/repository/fx_vol_surface_pillar_source_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_pillar_repository.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdint>
#include <exception>
#include <functional>
#include <iterator>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <thread>
#include <type_traits>
#include <utility>
#include <vector>

namespace ores::marketdata::service::messaging {

/**
 * @brief The result a marketdata step reports, so the run's record says what it
 * acted on.
 */
struct provision_step_result {
    std::string kind;
    /// The parties the step gave a subscription and a route.
    std::vector<std::string> parties;
    /// The curves a publish_party_curves step published, and the ones it could
    /// not, each with the reason it was last refused.
    std::vector<std::string> curves;
    std::vector<std::string> curves_not_published;
    /// The forward sets a publish_party_forwards step published, the ones a
    /// party already held, the pairs the service refused to build, and the sets
    /// it raised and did not publish.
    std::vector<std::string> forwards;
    std::vector<std::string> forwards_already_published;
    std::vector<std::string> forwards_skipped;
    std::vector<std::string> forwards_not_published;
    /// The surfaces a publish_party_surfaces step published, the ones a party
    /// already held, the ones held back for a decider, and the ones it could not
    /// publish.
    std::vector<std::string> surfaces;
    std::vector<std::string> surfaces_already_published;
    std::vector<std::string> surfaces_held_back;
    std::vector<std::string> surfaces_not_published;
    /// The parties that hold surface blueprints and no volatility quote to
    /// calibrate any of them from, which is the absence a run states rather
    /// than passing over.
    std::vector<std::string> surfaces_without_quotes;
};

/**
 * @brief The members of provision_step_result, in the order it declares them.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<provision_step_result>) {
    using ::ores::utility::codec::field;
    return ::ores::utility::codec::field_list{
        field{"kind", &provision_step_result::kind},
        field{"parties", &provision_step_result::parties},
        field{"curves", &provision_step_result::curves},
        field{"curves_not_published", &provision_step_result::curves_not_published},
        field{"forwards", &provision_step_result::forwards},
        field{"forwards_already_published", &provision_step_result::forwards_already_published},
        field{"forwards_skipped", &provision_step_result::forwards_skipped},
        field{"forwards_not_published", &provision_step_result::forwards_not_published},
        field{"surfaces", &provision_step_result::surfaces},
        field{"surfaces_already_published", &provision_step_result::surfaces_already_published},
        field{"surfaces_held_back", &provision_step_result::surfaces_held_back},
        field{"surfaces_not_published", &provision_step_result::surfaces_not_published},
        field{"surfaces_without_quotes", &provision_step_result::surfaces_without_quotes}};
}

static_assert(::ores::utility::codec::names_every_member<provision_step_result>(),
              "provision_step_result gained a member its wire_fields does not name.");

/**
 * @brief The wait between asks for a party's quotes.
 *
 * A quote that is moments late should cost moments, and one that is minutes late should not
 * cost a hundred asks: a second doubling to thirty answers both, and stops a fifteen minute
 * wait writing ninety lines into the run's record. The rule is the platform's, so this step
 * and the retries elsewhere read the same policy.
 */
inline const ores::platform::concurrency::exponential_backoff quote_backoff{
    std::chrono::seconds{1}, std::chrono::seconds{30}};

/**
 * @brief The curve blueprints a step names, in the catalogue's own order.
 *
 * A step that names no curve keeps the catalogue whole. A name the system tenant
 * does not hold is left out rather than refused: a profile that states a curve
 * the installation dropped keeps working, and the run's record says which curves
 * were copied.
 */
/**
 * @brief Answers the provisioning steps whose work ores.marketdata owns.
 *
 * A provisioning run is one workflow whose steps act on different services'
 * data. The subscriptions and routes belong to marketdata, so the step that
 * writes them is dispatched here and reaches the reference data and its own
 * catalogue over NATS. The command is the same payload every step of the run
 * carries; the kind says which work it is, and a kind this service does not
 * own is refused rather than worked wrongly.
 *
 * The run acts for a tenant and not for a person. The step therefore holds one
 * session inside the tenant the command names, entered as the service account,
 * and makes every lookup through it. A subscription and a route are stamped
 * with the party they belong to, so each party the step subscribes gets a
 * session scoped to itself, and the session names no person.
 */
class provisioning_step_handler {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.marketdata.messaging.provisioning_step_handler");
        return instance;
    }

public:
    /**
     * @param nats           The service's raw client, which signs the request to
     *                       enter the tenant and carries every scoped request.
     * @param service_token  Supplies the service's own token, which the tenant
     *                       session is entered with.
     */
    /// What the adapters refuse to send, read each time a step asks; see refused_series().
    using refused_source = std::function<ores::marketdata::messaging::refused_series()>;

    provisioning_step_handler(ores::nats::service::client& nats,
                              const ores::database::context& ctx,
                              ores::nats::service::nats_client::token_provider service_token,
                              refused_source refused = {})
        : nats_(nats)
        , ctx_(ctx)
        , service_token_(std::move(service_token))
        , refused_(std::move(refused)) {}

    /**
     * @brief Serves marketdata.v1.ops.provision_tenant_step.
     *
     * The step states, for each party it names, the provider and the source
     * that party subscribes to. A party named twice takes both; a party the
     * step does not name takes the step's own provider and source; and a party
     * the tenant does not hold is refused, so a profile that names a wrong one
     * fails rather than leaving a party unsubscribed. The generators a
     * subscription reaches belong to the system, so nothing of the party's own
     * data is created by this step.
     */

    void step(ores::nats::delivery delivery) {
        const auto& msg = delivery.msg();

        auto wf = ores::service::messaging::workflow_step_context::from_message(nats_, msg);
        if (!wf) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "Ignored a command with no workflow headers: " << msg.subject;
            std::move(delivery).reject();
            return;
        }
        try {
            // A step the engine already holds a terminal record of is answered
            // from that record, so a redelivery writes no second subscription.
            if (const auto cached = ores::service::messaging::check_step_idempotency(
                    nats_, wf->step_id, wf->tenant_id)) {
                ores::service::messaging::publish_step_completion(nats_,
                                                                  wf->step_id,
                                                                  wf->instance_id,
                                                                  cached->outcome,
                                                                  cached->result_json,
                                                                  cached->error_message,
                                                                  cached->log);
                std::move(delivery).commit();
                return;
            }

            const std::string_view payload(reinterpret_cast<const char*>(msg.data.data()),
                                           msg.data.size());
            auto command = ores::utility::codec::json::read_expected<
                ores::iam::workflow::provision_tenant_step_command>(payload);
            if (!command) {
                wf->fail("The provisioning step command could not be read: " +
                         std::string(command.error()));
                std::move(delivery).commit();
                return;
            }
            run(*wf, *command);
        } catch (const std::exception& e) {
            // The work could not be done, and nothing here says it never will
            // be. The step fails, which stops the run or starts its
            // compensation; a person or a resume decides whether to try again.
            ORES_LOG_SEV(lg(), ores::logging::error)
                << "Step " << wf->step_id << " failed: " << e.what();
            wf->fail(e.what());
        }
        std::move(delivery).commit();
    }

private:
    /// One request over a scoped session, refused loudly when the server
    /// rejects it at the protocol level.
    template <typename Request>
    static typename Request::response_type
    ask(ores::nats::service::nats_client& nats,
        const Request& req,
        std::chrono::milliseconds patience = ores::nats::service::default_request_timeout) {
        const auto& codec = ores::nats::default_wire_codec();
        const auto bytes = codec.encode(req);
        const auto reply = nats.authenticated_request(
            Request::nats_subject, std::span<const std::byte>(bytes), patience);
        if (const auto it = reply.headers.find(std::string(ores::nats::headers::x_error));
            it != reply.headers.end())
            throw std::runtime_error("Request to " + std::string(Request::nats_subject) +
                                     " rejected by server: " + it->second);

        auto result = codec.decode<typename Request::response_type>(reply.data);
        if (!result)
            throw std::runtime_error("Failed to parse response to " +
                                     std::string(Request::nats_subject) + ": " +
                                     result.error().what());
        return *result;
    }

    void run(ores::service::messaging::workflow_step_context& wf,
             const ores::iam::workflow::provision_tenant_step_command& command) {
        using ores::iam::workflow::give_party_surface_blueprints_step_kind;
        using ores::iam::workflow::publish_party_curves_step_kind;
        using ores::iam::workflow::publish_party_forwards_step_kind;
        using ores::iam::workflow::publish_party_surfaces_step_kind;
        using ores::iam::workflow::subscribe_market_data_step_kind;
        if (command.kind == subscribe_market_data_step_kind) {
            subscribe_market_data(wf, command);
            return;
        }
        if (command.kind == publish_party_curves_step_kind) {
            publish_party_curves(wf, command);
            return;
        }
        if (command.kind == give_party_surface_blueprints_step_kind) {
            give_party_surface_blueprints(wf, command);
            return;
        }
        if (command.kind == publish_party_forwards_step_kind) {
            publish_party_forwards(wf, command);
            return;
        }
        if (command.kind == publish_party_surfaces_step_kind) {
            publish_party_surfaces(wf, command);
            return;
        }
        wf.fail("The step kind '" + command.kind +
                "' is not one ores.marketdata executes; its work belongs to another service.");
    }

    void subscribe_market_data(ores::service::messaging::workflow_step_context& wf,
                               const ores::iam::workflow::provision_tenant_step_command& command) {
        const auto arguments =
            ores::iam::workflow::parse_market_data_arguments(command.arguments_json);

        // The step acts in the tenant as its own service account, and then in
        // each party it names.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, command.tenant_id);
        const auto service_ctx =
            tenant_ctx.with_tenant(tenant_ctx.tenant_id(), ctx_.service_account());

        // The feeds are the catalogue's, read once: a party on another feed
        // costs no more reads than the parties on the step's own.
        const auto feeds = ores::marketdata::repository::feed_repository{}.read_latest(service_ctx);
        const auto source_of = [&feeds](const std::string& provider, const std::string& source) {
            for (const auto& candidate : feeds)
                if (candidate.name == source && candidate.publisher_code == provider)
                    return candidate.id;
            throw std::runtime_error("The catalogue holds no feed '" + source +
                                     "' of the provider '" + provider + "'.");
        };
        // The step's own source is looked up first, so a profile that names a
        // wrong one fails before any party is subscribed.
        source_of(arguments.provider, arguments.source);

        // A party named as a fixing subscriber takes every fixing publisher,
        // with no route: it reads the fixings the system party acquires through
        // its subscription.
        const auto publishers =
            arguments.fixing_subscribers.empty() ?
                std::set<std::string>{} :
                fixing_publishers(
                    ores::database::service::tenant_context::with_system_tenant(ctx_));

        std::vector<std::string> subscribed;
        std::set<std::string> matched;
        std::set<std::string> matched_fixing_subscribers;
        for (const auto& party :
             ores::refdata::repository::party_repository{}.read_latest(service_ctx)) {
            const auto id_text = boost::uuids::to_string(party.id);
            for (const auto& assignment : arguments.parties)
                if (assignment.party == id_text || assignment.party == party.full_name)
                    matched.insert(assignment.party);
            bool takes_fixings = false;
            for (const auto& name : arguments.fixing_subscribers)
                if (name == id_text || name == party.full_name) {
                    matched_fixing_subscribers.insert(name);
                    takes_fixings = true;
                }
            const auto party_feeds =
                ores::iam::workflow::feeds_of_party(arguments, id_text, party.full_name);
            // A subscription and a route name the party they belong to, so they
            // are written in a context scoped to that party. A party with no
            // feed is given no context.
            if (!party_feeds.empty()) {
                const auto party_ctx = context_for_party(service_ctx, party.id);
                std::string named;
                for (const auto& feed : party_feeds) {
                    const auto feed_id = source_of(feed.provider, feed.source);
                    subscribe_party(party_ctx, party.id, feed.provider, feed_id);
                    named += (named.empty() ? "" : ", ") + feed.provider;
                }
                wf.record(party.full_name + ": subscribed to " + named);
                if (takes_fixings) {
                    for (const auto& publisher : publishers)
                        ensure_subscription(party_ctx, party.id, publisher);
                    wf.record(party.full_name + ": subscribed to " +
                              std::to_string(publishers.size()) + " fixing publishers");
                }
            }
            subscribed.push_back(id_text);
        }

        for (const auto& assignment : arguments.parties)
            if (!matched.contains(assignment.party))
                throw std::runtime_error("The tenant holds no party the market data step names: '" +
                                         assignment.party + "'.");
        for (const auto& name : arguments.fixing_subscribers)
            if (!matched_fixing_subscribers.contains(name))
                throw std::runtime_error("The tenant holds no party the market data step names: '" +
                                         name + "'.");

        ORES_LOG_SEV(lg(), ores::logging::info) << "subscribe_market_data: " << subscribed.size()
                                                << " part(y/ies) subscribed; completing the step";
        // The result states the kind and the parties subscribed: nothing else of
        // the shared result shape is filled for this kind, and no reader of it
        // expects more.
        wf.complete(ores::utility::codec::json::write(
            provision_step_result{.kind = command.kind, .parties = subscribed}));
    }

    /// The providers whose catalogue maps an instrument to a fixing index.
    static std::set<std::string> fixing_publishers(const ores::database::context& ctx) {
        std::set<boost::uuids::uuid> fixing_instruments;
        for (const auto& m :
             ores::marketdata::repository::market_data_mapping_repository{}.read_latest(ctx))
            if (ores::marketdata::datum::oresmd_uri_codec::read_index(m.oresmd_uri))
                fixing_instruments.insert(m.vendor_instrument_id);
        std::set<std::string> out;
        for (const auto& v :
             ores::marketdata::repository::market_data_vendor_instrument_repository{}.read_latest(
                 ctx))
            if (fixing_instruments.contains(v.id))
                out.insert(v.provider_code);
        return out;
    }

    /// Gives one party a subscription to a provider, unless it already holds one.
    ///
    /// The row is marketdata's own, so it is read and written where the step
    /// stands, in a context scoped to the party: the service stamps the party
    /// from that context. A subscription the party already holds is left as it
    /// is, so the step can run again.
    static void ensure_subscription(const ores::database::context& party_ctx,
                                    const boost::uuids::uuid& party_id,
                                    const std::string& provider) {
        const auto subscriptions =
            ores::marketdata::repository::subscription_repository{}.read_latest(party_ctx);
        // The context of a parent party also sees the rows of its child parties,
        // so the check names the party and a child's subscription does not count
        // as the parent's.
        const bool has_subscription = std::ranges::any_of(subscriptions, [&](const auto& s) {
            return s.party_id == party_id && s.provider_code == provider;
        });
        if (has_subscription)
            return;

        boost::uuids::random_generator uuid_gen;
        ores::marketdata::messaging::put_subscription_request put;
        put.change.write.id = uuid_gen();
        put.change.write.party_id = party_id;
        put.change.write.provider_code = provider;
        put.change.write.display = true;
        put.change.write.non_display = true;
        put.change.write.derived = true;
        put.change.precondition = {.kind = ores::utility::domain::precondition_kind::any};
        put.intent.reason_code = "system.new_record";
        put.intent.commentary = "Created by provisioning: the party takes the shared market data";
        const auto saved =
            ores::marketdata::service::subscription_service{party_ctx}.put_subscription(put);
        if (saved.result.outcome != ores::utility::domain::outcome::ok)
            throw std::runtime_error("The subscription of party " +
                                     boost::uuids::to_string(party_id) + " to '" + provider +
                                     "' was not saved: " + saved.result.message);
    }

    /// Gives one party a subscription to a provider and a route to a source.
    ///
    /// A route the party already holds is left as it is, so the step can run
    /// again.
    static void subscribe_party(const ores::database::context& party_ctx,
                                const boost::uuids::uuid& party_id,
                                const std::string& provider,
                                const boost::uuids::uuid& source_id) {
        ensure_subscription(party_ctx, party_id, provider);

        const auto party_text = boost::uuids::to_string(party_id);
        boost::uuids::random_generator uuid_gen;
        constexpr std::string_view commentary =
            "Created by provisioning: the party takes the shared market data";
        const ores::utility::domain::precondition any{
            .kind = ores::utility::domain::precondition_kind::any};

        // One route for each feed, because a route records that the party takes
        // that feed and nothing about the classes the feed serves.
        const auto routes = ores::marketdata::repository::route_repository{}.read_latest(party_ctx);
        const bool has_route = std::ranges::any_of(routes, [&](const auto& r) {
            return r.party_id == party_id && r.feed_id == source_id;
        });
        if (has_route)
            return;

        ores::marketdata::messaging::put_route_request put;
        put.change.write.id = uuid_gen();
        put.change.write.party_id = party_id;
        put.change.write.publisher_code = provider;
        put.change.write.feed_id = source_id;
        put.change.precondition = any;
        put.intent.reason_code = "system.new_record";
        put.intent.commentary = std::string(commentary);
        const auto saved = ores::marketdata::service::route_service{party_ctx}.put_route(put);
        if (saved.result.outcome != ores::utility::domain::outcome::ok)
            throw std::runtime_error("The route of party " + party_text + " to '" + provider +
                                     "' was not saved: " + saved.result.message);
    }

    /**
     * @brief The curve blueprints the installation keeps, with every series they
     * name.
     *
     * The blueprints are the system tenant's, and this reads them as the service
     * in that tenant, where they live: no session inside the system tenant is
     * entered and no person is impersonated. A tenant's own copies are not in
     * this read, so a second run copies the template and never a copy of a copy.
     */
    ores::marketdata::messaging::curve_blueprints read_curve_catalogue() {
        const auto system = ores::database::service::tenant_context::with_system_tenant(ctx_);
        ores::marketdata::messaging::curve_blueprints catalogue;
        catalogue.configs =
            ores::refdata::repository::ir_curve_bootstrap_config_repository{}.read_latest(system);
        if (catalogue.configs.empty())
            return catalogue;

        std::set<boost::uuids::uuid> config_ids;
        std::vector<std::string> series_ids;
        for (const auto& c : catalogue.configs) {
            config_ids.insert(c.id);
            series_ids.push_back(boost::uuids::to_string(c.output_series_id));
        }
        // The system tenant holds the catalogue and nothing else of these two
        // tables, so the pillars are read whole and kept by their blueprint.
        for (auto& p :
             ores::refdata::repository::ir_curve_bootstrap_pillar_repository{}.read_latest(
                 system)) {
            if (!config_ids.contains(p.bootstrap_config_id))
                continue;
            series_ids.push_back(boost::uuids::to_string(p.market_series_id));
            catalogue.pillars.push_back(std::move(p));
        }
        std::ranges::sort(series_ids);
        series_ids.erase(std::unique(series_ids.begin(), series_ids.end()), series_ids.end());
        catalogue.series = ores::marketdata::repository::market_series_repository{}.read_latest(
            system, series_ids);
        return catalogue;
    }

    /// The series and curve configs one party holds, read where the step stands.
    ///
    /// The context is the tenant narrowed to the party the step serves, so the
    /// rows a read returns are that party's own: one statement for each table,
    /// rather than a request for each page of each of them. A holding mistaken
    /// for absent would be written a second time under new ids, so the read is
    /// whole and never a page.
    static ores::marketdata::messaging::party_curve_holdings
    read_party_curve_holdings(const ores::database::context& ctx,
                              const boost::uuids::uuid& party_id) {
        ores::marketdata::messaging::party_curve_holdings holdings;
        holdings.party_id = party_id;
        holdings.series = ores::marketdata::repository::market_series_repository{}.read_latest(ctx);
        for (const auto& c :
             ores::refdata::repository::ir_curve_bootstrap_config_repository{}.read_latest(ctx))
            if (c.party_id == party_id)
                holdings.config_ids.insert(c.id);
        return holdings;
    }

    /// The most rows one write request may carry.
    ///
    /// A party's plan is one act and may hold more rows than a request does, so
    /// the rows go in as many requests as the store needs rather than being
    /// refused for the size of the plan.
    static constexpr std::size_t max_rows_per_write = 1000;

    /// Sends @p changes in batches, @p what naming them in a failure.
    ///
    /// A party's plan is one act and may hold more rows than a request does, so
    /// the rows go in as many requests as the store needs rather than being
    /// refused for the size of the plan.
    template <typename Request, typename Change>
    static void write_in_batches(ores::nats::service::nats_client& client,
                                 const std::vector<Change>& changes,
                                 std::string_view reason,
                                 std::string_view commentary,
                                 std::string_view what,
                                 const std::string& party_name) {
        for (std::size_t from = 0; from < changes.size(); from += max_rows_per_write) {
            const auto to = std::min(from + max_rows_per_write, changes.size());
            Request put;
            put.changes.assign(changes.begin() + static_cast<std::ptrdiff_t>(from),
                               changes.begin() + static_cast<std::ptrdiff_t>(to));
            put.intent.reason_code = std::string(reason);
            put.intent.commentary = std::string(commentary);
            const auto saved = ask(client, put);
            if (saved.result.outcome != ores::utility::domain::outcome::ok)
                throw std::runtime_error("The " + std::string(what) + " of '" + party_name +
                                         "' were not saved: " + saved.result.message);
        }
    }

    /// Writes the rows a curve plan names, series first, because a config names
    /// its output series and a pillar names its config.
    ///
    /// The write is asked of refdata and not made here, though the rows are the
    /// step's own copy of its blueprints: the configuration and its pillars are
    /// refdata's tables, and the service that owns a table is the one that
    /// writes it. This process holds the read privilege on them and no more, so
    /// a plan written where the step stands would be refused by the store.
    static void write_party_curve_plan(ores::nats::service::nats_client& client,
                                       const ores::marketdata::messaging::party_curve_plan& plan,
                                       const std::string& party_name) {
        constexpr std::string_view commentary =
            "Created by provisioning: the party's own copy of the system's curve blueprint";
        constexpr std::string_view reason = "system.new_record";
        const ores::utility::domain::precondition any{
            .kind = ores::utility::domain::precondition_kind::any};

        std::vector<ores::marketdata::messaging::market_series_change> series;
        for (const auto& s : plan.series_to_write)
            series.push_back({.write = {.id = s.id,
                                        .party_id = s.party_id,
                                        .oresmd_uri = s.oresmd_uri,
                                        .provider_code = s.provider_code,
                                        .series_subclass = s.series_subclass,
                                        .probability_measure = s.probability_measure,
                                        .derivation_kind = s.derivation_kind,
                                        .derivation_config_id = s.derivation_config_id,
                                        .derivation_config_version = s.derivation_config_version},
                              .precondition = any});
        write_in_batches<ores::marketdata::messaging::put_many_market_series_request>(
            client, series, reason, commentary, "output series", party_name);

        std::vector<ores::refdata::messaging::ir_curve_bootstrap_config_change> configs;
        for (const auto& c : plan.configs_to_write)
            configs.push_back({.write = {.id = c.id,
                                         .output_series_id = c.output_series_id,
                                         .name = c.name,
                                         .currency_code = c.currency_code,
                                         .index_tenor = c.index_tenor,
                                         .curve_family_role = c.curve_family_role,
                                         .funding_basis_code = c.funding_basis_code,
                                         .discount_curve_config_id = c.discount_curve_config_id,
                                         .foreign_anchor_config_id = c.foreign_anchor_config_id,
                                         .index_curve_config_id = c.index_curve_config_id,
                                         .interpolation_method = c.interpolation_method,
                                         .day_count_convention = c.day_count_convention,
                                         .tenor_convention_code = c.tenor_convention_code,
                                         .split_tenor_code = c.split_tenor_code},
                               .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_ir_curve_bootstrap_configs_request>(
            client, configs, reason, commentary, "curve configs", party_name);

        std::vector<ores::refdata::messaging::ir_curve_bootstrap_pillar_change> pillars;
        for (const auto& p : plan.pillars_to_write)
            pillars.push_back({.write = {.id = p.id,
                                         .party_id = p.party_id,
                                         .bootstrap_config_id = p.bootstrap_config_id,
                                         .sequence_index = p.sequence_index,
                                         .start_tenor_code = p.start_tenor_code,
                                         .end_tenor_code = p.end_tenor_code,
                                         .curve_role_code = p.curve_role_code,
                                         .market_series_id = p.market_series_id},
                               .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_ir_curve_bootstrap_pillars_request>(
            client, pillars, reason, commentary, "curve pillars", party_name);
    }

    /// The bootstrap configs a party already has a current published curve for.
    ///
    /// The read is the published curves' own, made where the step stands rather
    /// than asked of the service: a party's sets cost a statement, not a request.
    static std::set<std::string> published_configs_of(const ores::database::context& ctx,
                                                      const boost::uuids::uuid& party_id) {
        constexpr std::uint32_t page_size = 1000;
        const auto party_text = boost::uuids::to_string(party_id);
        std::set<std::string> out;
        for (std::uint32_t offset = 0;; offset += page_size) {
            ores::marketdata::messaging::list_published_curves_request request;
            request.party_id = party_text;
            request.offset = offset;
            request.limit = page_size;
            const auto page = ores::marketdata::service::app::list_published_curves(ctx, request);
            // A read that failed would make every curve look unpublished, and a
            // curve published twice is a second act for one set.
            if (!page.success)
                throw std::runtime_error("The published curves of party " + party_text +
                                         " were not read: " + page.message);
            for (const auto& set : page.sets)
                out.insert(set.derivation.config_id);
            if (page.sets.size() < page_size)
                break;
        }
        return out;
    }

    /// What one curve of a party came to, in the step's own terms.
    struct curve_outcome {
        enum class state { published, waiting_approval, not_published } how;
        /// The curve's name, as the party reads it.
        std::string name;
        /// The detail a person reads for the state, when the state has one.
        std::string detail;
    };

    /// The most attempts one curve gets when the store makes it wait for a
    /// connection, on the same terms as a surface.
    ///
    /// The wait between attempts is the surface's, a fifth of a second and
    /// rising, because a busy store is the thing being waited on. The ten
    /// seconds a deferred curve waits are a different thing: they wait for a
    /// feed to tick, which no second attempt makes sooner.
    static constexpr int curve_attempts = 3;

    /// One curve the party's set can carry, as the raise needs it.
    struct curve_member {
        ores::marketdata::service::app::publication_subject subject;
        std::string config_id;
        std::string name;
    };

    /**
     * @brief Computes one curve at the party's instant and stores its candidate.
     *
     * The candidate is what the set's raise names, so it is stored before the
     * raise and published only by the apply. The compute also decides whether
     * the curve joins the party's set: a curve whose quotes have not arrived is
     * deferred and named, and a curve the bootstrap refuses is refused and
     * named, so neither takes the set with it.
     */
    static std::optional<curve_member>
    preview_curve(const ores::database::context& ctx,
                  const ores::marketdata::messaging::party_curve& curve,
                  std::chrono::system_clock::time_point as_of,
                  std::string& refusal) {
        const auto config_id = boost::uuids::to_string(curve.config_id);
        try {
            using ores::marketdata::service::app::prepared_state;
            const auto computed = ores::marketdata::service::app::curve_candidate_service::compute(
                ctx, curve.config_id, as_of);
            if (computed.state == prepared_state::deferred) {
                refusal = "Deferred. " + computed.reason;
                return std::nullopt;
            }
            if (computed.state == prepared_state::failed) {
                refusal = computed.reason;
                return std::nullopt;
            }
        } catch (const std::exception& e) {
            refusal = e.what();
            return std::nullopt;
        }
        return curve_member{
            .subject = ores::marketdata::service::app::resolve_publication_subject(
                ctx, ores::marketdata::service::app::derived_kind::curve, config_id, as_of),
            .config_id = config_id,
            .name = curve.name};
    }

    /// The same, offered twice more when the store made it wait.
    static std::optional<curve_member>
    preview_curve_with_retry(const ores::database::context& ctx,
                             const ores::marketdata::messaging::party_curve& curve,
                             std::chrono::system_clock::time_point as_of,
                             std::string& refusal) {
        for (int attempt = 1;; ++attempt) {
            try {
                return preview_curve(ctx, curve, as_of, refusal);
            } catch (const ores::database::pq::store_error& e) {
                if (!e.retryable() || attempt >= curve_attempts)
                    throw;
                std::this_thread::sleep_for(std::chrono::milliseconds{200 * attempt});
            }
        }
    }

    /// What a party's preview came to: the members its set can carry, and the
    /// curves it cannot, each named with its reason.
    struct party_curve_preview {
        std::vector<curve_member> members;
        std::vector<std::string> left_out;
        std::chrono::system_clock::time_point as_of{};
    };

    /**
     * @brief Computes a party's curves at one instant, several at a time.
     *
     * A curve is the party's own work and no curve reads another's output, so
     * the preview runs in lanes: the party costs the slowest lane and not the
     * sum of them. Each lane reports the progress the engine reads as the
     * step's heartbeat, and a lane that throws is one curve left out.
     */
    party_curve_preview
    preview_party_curves(ores::service::messaging::workflow_step_context& wf,
                         const ores::database::context& ctx,
                         const std::vector<ores::marketdata::messaging::party_curve>& curves,
                         const std::string& party_name) const {
        party_curve_preview preview;
        preview.as_of = std::chrono::system_clock::now();
        constexpr std::size_t lanes = 4;
        const auto lane_count = std::min(lanes, curves.size());
        const auto total = static_cast<std::int64_t>(curves.size());
        std::vector<std::optional<curve_member>> members(curves.size());
        std::vector<std::string> refusals(curves.size());
        std::atomic<std::size_t> next{0};
        std::atomic<std::int64_t> done{0};

        const auto lane = [&] {
            for (;;) {
                const auto i = next.fetch_add(1);
                if (i >= curves.size())
                    return;
                try {
                    members[i] =
                        preview_curve_with_retry(ctx, curves[i], preview.as_of, refusals[i]);
                } catch (const std::exception& e) {
                    refusals[i] = e.what();
                }
                const auto finished = done.fetch_add(1) + 1;
                wf.progress(party_name + ": " + curves[i].name, finished, total);
            }
        };

        std::vector<std::thread> workers;
        workers.reserve(lane_count);
        for (std::size_t l = 0; l < lane_count; ++l)
            workers.emplace_back(lane);
        for (auto& worker : workers)
            worker.join();

        for (std::size_t i = 0; i < curves.size(); ++i)
            if (members[i])
                preview.members.push_back(std::move(*members[i]));
            else
                preview.left_out.push_back(party_name + ": " + curves[i].name + ": " + refusals[i]);
        return preview;
    }

    /**
     * @brief Publishes the members of an approved set, one act each.
     *
     * The set is one request the decider answered; each member is still its own
     * publish, and each answers in the words the publish path uses, so a member
     * the gate refuses is reported without taking its neighbours with it.
     */
    std::vector<curve_outcome> publish_party_curve_set(const ores::database::context& ctx,
                                                       const party_curve_preview& preview,
                                                       const std::string& request_id,
                                                       std::string_view publish_reason) const {
        std::vector<curve_outcome> outcomes;
        outcomes.reserve(preview.members.size());
        for (const auto& member : preview.members) {
            ores::marketdata::messaging::publish_curve_request publish;
            publish.bootstrap_config_id = member.config_id;
            publish.as_of = preview.as_of;
            publish.reason = std::string(publish_reason);
            publish.approval_request_id = request_id;
            ores::marketdata::messaging::publish_curve_response answer;
            ores::marketdata::messaging::approval_gated_curve_publish_handler::answer(
                ctx, publish, answer);
            if (answer.success && answer.published_at) {
                outcomes.push_back(
                    {.how = curve_outcome::state::published,
                     .name = member.name,
                     .detail =
                         "as of " + ores::platform::time::datetime::to_iso8601_utc(preview.as_of)});
            } else if (answer.status == ores::marketdata::service::app::publish_status_raised) {
                outcomes.push_back({.how = curve_outcome::state::waiting_approval,
                                    .name = member.name,
                                    .detail = "the request " + answer.approval_request_id + " is " +
                                              answer.state_code +
                                              " and no person has answered it"});
            } else {
                outcomes.push_back({.how = curve_outcome::state::not_published,
                                    .name = member.name,
                                    .detail = answer.message});
            }
        }
        return outcomes;
    }

    /**
     * @brief Gives each party the step names its own copy of the curve
     * blueprints, and publishes the curves it can bootstrap.
     *
     * A curve is derived data, so it belongs to the party that bootstraps it and
     * not to the system. The party copies every blueprint the catalogue holds,
     * and each pillar reads the party's own series of the same item from the
     * same provider. The step waits up to three minutes for a party's quotes to
     * reach its series, then publishes each curve the party has not published
     * yet. Under the tenant's auto-approval the publish closes at once.
     *
     * The step does the work itself rather than asking its own service for it:
     * the holds, the plan and the publish act on the context it already holds,
     * and the party's curves run in lanes beside each other. A request to itself
     * would queue behind the tick ingest and the due-curve sweep, which is what
     * the step spent most of its time doing.
     *
     * A curve that does not publish fails the step, named with its party. A
     * second run writes no row twice and publishes only the curves that are
     * still missing.
     */
    void publish_party_curves(ores::service::messaging::workflow_step_context& wf,
                              const ores::iam::workflow::provision_tenant_step_command& command) {
        // A curve is given the quotes it waits for, and then the quotes it has
        // published from: the two waits are separate because the second is the
        // curve's own.
        constexpr auto quote_patience = std::chrono::minutes{3};
        constexpr auto curve_quote_patience = std::chrono::minutes{2};
        constexpr std::string_view publish_reason =
            "Provisioning bootstraps the party's own funding curve from the quotes its "
            "subscriptions deliver.";

        const auto arguments =
            ores::iam::workflow::parse_party_curves_arguments(command.arguments_json);
        const auto& parties = arguments.parties;

        // The step acts in the tenant as its own service account, and then in
        // each party it names.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, command.tenant_id);
        const auto service_ctx =
            tenant_ctx.with_tenant(tenant_ctx.tenant_id(), ctx_.service_account());

        auto catalogue = read_curve_catalogue();
        if (catalogue.configs.empty()) {
            wf.fail("The system tenant holds no curve blueprint to copy.");
            return;
        }
        if (!arguments.curves.empty())
            catalogue.configs = app::named_by(std::move(catalogue.configs),
                                              arguments.curves,
                                              [](const auto& config) { return config.name; });

        provision_step_result result;
        result.kind = command.kind;
        std::vector<ores::workflow::messaging::step_log_entry> step_log;
        for (const auto& party_name : parties) {
            const auto party = read_party_named(service_ctx, party_name);
            if (!party)
                throw std::runtime_error("The tenant holds no party named '" + party_name + "'.");

            // A curve is the party's own work, so it is read, written and
            // published in a context scoped to that party.
            const auto party_text = boost::uuids::to_string(party->id);
            ores::nats::service::nats_client party_nats(
                nats_,
                ores::iam::client::make_tenant_session_provider(nats_,
                                                                service_token_,
                                                                command.tenant_id,
                                                                std::chrono::seconds{60},
                                                                party_text));
            const auto party_ctx = context_for_party(service_ctx, party->id);

            const auto started = std::chrono::steady_clock::now();
            std::size_t waits = 0;
            auto plan = ores::marketdata::messaging::plan_party_curves(
                catalogue, read_party_curve_holdings(party_ctx, party->id));
            while (!plan.waiting.empty() &&
                   std::chrono::steady_clock::now() < started + quote_patience) {
                const auto wait = quote_backoff.after(++waits);
                const auto wait_seconds =
                    std::chrono::duration_cast<std::chrono::seconds>(wait).count();
                const auto line = party_name + ": " + std::to_string(plan.waiting.size()) +
                                  " curve(s) wait for their quotes, asking again in " +
                                  std::to_string(wait_seconds) + "s";
                ORES_LOG_SEV(lg(), ores::logging::info) << "publish_party_curves: " << line;
                // The count ready moves only as quotes arrive, so waiting is
                // seen to progress or to stand still.
                wf.progress(party_name + ": curves with their quotes",
                            static_cast<std::int64_t>(plan.ready.size()),
                            static_cast<std::int64_t>(plan.ready.size() + plan.waiting.size()));
                step_log.push_back({.level = ores::workflow::messaging::step_log_level::info,
                                    .message = line,
                                    .context = {}});
                std::this_thread::sleep_for(wait);
                plan = ores::marketdata::messaging::plan_party_curves(
                    catalogue, read_party_curve_holdings(party_ctx, party->id));
            }
            write_party_curve_plan(party_nats, plan, party_name);
            for (const auto& waiting : plan.waiting)
                result.curves_not_published.push_back(party_name + ": " + waiting);

            // A curve an earlier run published is read once for the party, so a
            // rerun raises no second request for a set that is already there.
            const auto published = published_configs_of(party_ctx, party->id);
            std::vector<ores::marketdata::messaging::party_curve> curves;
            for (const auto& curve : plan.ready)
                if (!published.contains(boost::uuids::to_string(curve.config_id)))
                    curves.push_back(curve);

            const auto already_published = plan.ready.size() - curves.size();

            // A curve reads the published points of the curves it names: the
            // funding curve a projection discounts off, and the curves a USD or
            // onshore anchor is placed against. This step publishes them all, so
            // the party's set goes out in dependency order, one pass per level,
            // until a pass moves nothing. One pass would hold a reader back as
            // deferred, and the party would then hold a curve it cannot bootstrap
            // and a market it cannot price.
            std::map<std::string, std::vector<std::string>> inputs_of;
            for (const auto& config : catalogue.configs) {
                auto& inputs =
                    inputs_of[boost::uuids::to_string(ores::marketdata::messaging::party_copy_id(
                        party->id, "ir_curve_bootstrap_config", config.id))];
                for (const auto& input : ores::marketdata::messaging::curve_inputs_of(config))
                    inputs.push_back(
                        boost::uuids::to_string(ores::marketdata::messaging::party_copy_id(
                            party->id, "ir_curve_bootstrap_config", input)));
            }

            auto held = published;
            std::vector<ores::marketdata::messaging::party_curve> pending = curves;
            std::vector<curve_outcome> outcomes;
            std::size_t published_now = 0;
            while (!pending.empty()) {
                std::vector<ores::marketdata::messaging::party_curve> batch;
                std::vector<ores::marketdata::messaging::party_curve> rest;
                for (const auto& curve : pending) {
                    const auto inputs = inputs_of.find(boost::uuids::to_string(curve.config_id));
                    const bool reads_an_unpublished_curve =
                        inputs != inputs_of.end() &&
                        std::ranges::any_of(inputs->second, [&](const auto& input) {
                            return !held.contains(input);
                        });
                    (reads_an_unpublished_curve ? rest : batch).push_back(curve);
                }
                // Nothing in the pass can move, which only happens when a curve
                // the party holds is not on the catalogue this run read.
                if (batch.empty())
                    break;
                pending = std::move(rest);

                // One request for the pass's set: a decider answers once for the
                // curves the party can bootstrap, and each member is published
                // under it.
                auto preview = preview_party_curves(wf, party_ctx, batch, party_name);
                // A curve whose quotes have not arrived is previewed again, whole
                // set and all, so the set raised is one reading of the market at
                // one instant rather than a mixture of rounds.
                const auto preview_started = std::chrono::steady_clock::now();
                std::size_t preview_waits = 0;
                while (!preview.left_out.empty() && !preview.members.empty() &&
                       std::chrono::steady_clock::now() < preview_started + curve_quote_patience) {
                    const auto wait = quote_backoff.after(++preview_waits);
                    const auto wait_seconds =
                        std::chrono::duration_cast<std::chrono::seconds>(wait).count();
                    const auto waiting = std::to_string(preview.left_out.size()) +
                                         " curve(s) have no quotes yet, "
                                         "asking again in " +
                                         std::to_string(wait_seconds) + "s";
                    ORES_LOG_SEV(lg(), ores::logging::info)
                        << "publish_party_curves: " << party_name << ": " << waiting;
                    step_log.push_back({.level = ores::workflow::messaging::step_log_level::info,
                                        .message = party_name + ": " + waiting,
                                        .context = {}});
                    std::this_thread::sleep_for(wait);
                    preview = preview_party_curves(wf, party_ctx, batch, party_name);
                }
                for (const auto& left_out : preview.left_out)
                    result.curves_not_published.push_back(left_out);

                if (!preview.members.empty()) {
                    std::vector<ores::marketdata::service::app::publication_request> requests;
                    requests.reserve(preview.members.size());
                    for (const auto& member : preview.members)
                        requests.push_back(
                            {.subject_key = boost::uuids::to_string(member.subject.subject_id),
                             .as_of = member.subject.as_of});
                    const auto raised = ores::marketdata::service::app::raise_publication(
                        party_ctx,
                        ores::marketdata::service::app::derived_kind::curve,
                        requests,
                        std::string(publish_reason),
                        preview.members.front().subject.party_id,
                        ores::marketdata::service::app::set_raise::whole_set);
                    auto published_outcomes = publish_party_curve_set(
                        party_ctx, preview, raised.request_id, publish_reason);
                    for (auto& outcome : published_outcomes) {
                        const auto line = party_name + ": " + outcome.name;
                        switch (outcome.how) {
                            case curve_outcome::state::published:
                                ++published_now;
                                result.curves.push_back(line + ": " + outcome.detail);
                                break;
                            case curve_outcome::state::waiting_approval:
                            case curve_outcome::state::not_published:
                                result.curves_not_published.push_back(line + ": " + outcome.detail);
                                break;
                        }
                        outcomes.push_back(std::move(outcome));
                    }
                }
                // What the store now holds decides the next pass, so a curve this
                // pass published is what the projection behind it waits for.
                held = published_configs_of(party_ctx, party->id);
            }
            // A curve still pending waited on a curve the party does not hold,
            // which no further pass can fix, so it is named among the ones not
            // published rather than dropped.
            for (const auto& curve : pending)
                result.curves_not_published.push_back(
                    party_name + ": " + curve.name + ": waits for a curve the party does not hold");

            const auto not_published_now = outcomes.size() - published_now;
            ORES_LOG_SEV(lg(), ores::logging::info)
                << "publish_party_curves: " << party_name << ": published " << published_now
                << ", already published " << already_published << ", not published "
                << not_published_now + plan.waiting.size();
            result.parties.push_back(party_text);
        }

        for (const auto& not_published : result.curves_not_published)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::warn,
                                .message = not_published,
                                .context = {}});
        if (!result.curves_not_published.empty()) {
            std::string reason = std::to_string(result.curves_not_published.size()) +
                                 " party curve(s) were not published. A rerun is safe: it "
                                 "writes no row twice and publishes only the missing curves:";
            for (const auto& line : result.curves_not_published)
                reason += " " + line + ";";
            wf.fail(reason, step_log);
            return;
        }
        wf.complete(ores::utility::codec::json::write(result), step_log);
    }

    /// The forward blueprints the installation keeps, read as the service in
    /// the system tenant, where the catalogue lives.
    std::vector<ores::refdata::domain::fx_forward_blueprint> read_forward_catalogue() {
        const auto system = ores::database::service::tenant_context::with_system_tenant(ctx_);
        return ores::refdata::repository::fx_forward_blueprint_repository{}.read_latest(system);
    }

    /// Writes the forward blueprints a plan found the party does not hold.
    ///
    /// The write is asked of refdata and not made here, on the same terms as the
    /// surface plan: the blueprints are refdata's table, and this process holds
    /// the read privilege on it and no more.
    static void
    write_party_forward_plan(ores::nats::service::nats_client& client,
                             const ores::marketdata::messaging::party_forward_plan& plan,
                             const std::string& party_name) {
        constexpr std::string_view commentary =
            "Created by provisioning: the party's own copy of the system's forward blueprint";
        constexpr std::string_view reason = "system.new_record";
        const ores::utility::domain::precondition any{
            .kind = ores::utility::domain::precondition_kind::any};

        std::vector<ores::refdata::messaging::fx_forward_blueprint_change> blueprints;
        for (const auto& b : plan.blueprints_to_write)
            blueprints.push_back({.write = {.id = b.id,
                                            .party_id = b.party_id,
                                            .base_currency_code = b.base_currency_code,
                                            .quote_currency_code = b.quote_currency_code,
                                            .name = b.name,
                                            .method = b.method},
                                  .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_fx_forward_blueprints_request>(
            client, blueprints, reason, commentary, "forward blueprints", party_name);
    }

    /// What one pair of a party's forward work came to.
    struct forward_outcome {
        enum class state { published, already_published, skipped, not_published } how;
        /// The pair code, as the tenant reads it.
        std::string pair;
        /// The detail a person reads for the state, when the state has one.
        std::string detail;
    };

    /// Publishes one pair's forward set where the step stands, asking the store
    /// again when it was only busy.
    ///
    /// A repeat never raises a second request for one set: the read before the
    /// publish answers whether an earlier attempt already published it.
    static forward_outcome fit_and_publish_forward(const ores::database::context& ctx,
                                                   const std::string& pair,
                                                   std::string_view publish_reason) {
        const auto as_of = std::chrono::system_clock::now();
        ores::marketdata::messaging::get_published_fx_forward_request published_before;
        published_before.pair_code = pair;
        published_before.as_of = as_of;
        if (ores::marketdata::service::app::fx_forward_published_reader::read(ctx, published_before)
                .success)
            return {.how = forward_outcome::state::already_published, .pair = pair, .detail = {}};

        const auto party = ores::service::messaging::session_party(ctx, "A forward set");
        try {
            const auto raised = ores::marketdata::service::app::raise_publication(
                ctx,
                ores::marketdata::service::app::derived_kind::fx_forward,
                {{.subject_key = pair, .as_of = as_of}},
                std::string(publish_reason),
                party);
            if (raised.state_code != "approved")
                return {.how = forward_outcome::state::not_published,
                        .pair = pair,
                        .detail = "the request " + raised.request_id + " is " + raised.state_code +
                                  " and no person has answered it"};
            const auto applied = ores::marketdata::service::app::apply_publication(
                ctx,
                ores::marketdata::service::app::derived_kind::fx_forward,
                raised.request_id,
                raised.raised.front());
            if (applied.status == ores::marketdata::service::app::publication_status::published)
                return {.how = forward_outcome::state::published,
                        .pair = pair,
                        .detail = "as of " + ores::platform::time::datetime::to_iso8601_utc(as_of)};
            return {.how = forward_outcome::state::not_published,
                    .pair = pair,
                    .detail = applied.message};
        } catch (const ores::database::pq::store_error&) {
            // A busy store is the wrapper's to retry, not this call's to report.
            throw;
        } catch (const std::exception& e) {
            // A raise the service refuses leaves the set unpublished this run.
            return {.how = forward_outcome::state::skipped, .pair = pair, .detail = e.what()};
        }
    }

    /// The same, offered twice more when the store made it wait.
    static forward_outcome fit_and_publish_forward_with_retry(const ores::database::context& ctx,
                                                              const std::string& pair,
                                                              std::string_view publish_reason) {
        for (int attempt = 1;; ++attempt) {
            try {
                return fit_and_publish_forward(ctx, pair, publish_reason);
            } catch (const ores::database::pq::store_error& e) {
                if (!e.retryable() || attempt >= surface_attempts)
                    throw;
                std::this_thread::sleep_for(std::chrono::milliseconds{200 * attempt});
            }
        }
    }

    /// Publishes a party's forward sets, several pairs at a time.
    std::vector<forward_outcome>
    run_party_forwards(ores::service::messaging::workflow_step_context& wf,
                       const ores::database::context& party_ctx,
                       const std::vector<std::string>& pairs,
                       std::string_view publish_reason,
                       const std::string& party_name) const {
        constexpr std::size_t lanes = 4;
        const auto lane_count = std::min(lanes, pairs.size());
        const auto total = static_cast<std::int64_t>(pairs.size());
        std::vector<forward_outcome> outcomes(pairs.size());
        std::atomic<std::size_t> next{0};
        std::atomic<std::int64_t> done{0};

        const auto lane = [&] {
            for (;;) {
                const auto i = next.fetch_add(1);
                if (i >= pairs.size())
                    return;
                try {
                    outcomes[i] =
                        fit_and_publish_forward_with_retry(party_ctx, pairs[i], publish_reason);
                } catch (const std::exception& e) {
                    outcomes[i] = {.how = forward_outcome::state::not_published,
                                   .pair = pairs[i],
                                   .detail = e.what()};
                }
                const auto finished = done.fetch_add(1) + 1;
                wf.progress(party_name + ": " + pairs[i], finished, total);
            }
        };

        std::vector<std::thread> workers;
        workers.reserve(lane_count);
        for (std::size_t l = 0; l < lane_count; ++l)
            workers.emplace_back(lane);
        for (auto& worker : workers)
            worker.join();
        return outcomes;
    }

    /**
     * @brief Publishes each party's FX forward sets.
     *
     * A forward set is derived data, so it belongs to the party whose spot and
     * funding curves it reads. The party copies every forward blueprint the
     * catalogue holds, and its forward sets are the pairs its blueprints name:
     * no other pair is built for it. A pair the forward service refuses before
     * raising a request is skipped, with its reason, and the party's health
     * shows it as a set that was never built. Under the tenant's auto-approval
     * the raise closes and the set publishes at once.
     *
     * A set raised and not published fails the step, named with its party. A
     * second run publishes only the pairs that are still missing.
     */
    void publish_party_forwards(ores::service::messaging::workflow_step_context& wf,
                                const ores::iam::workflow::provision_tenant_step_command& command) {
        constexpr std::string_view publish_reason =
            "Provisioning publishes the party's FX forward set from its spot and its published "
            "funding curves.";

        const auto parties =
            ores::iam::workflow::parse_party_forwards_arguments(command.arguments_json);

        // The step acts in the tenant as its own service account, and then in
        // each party it names.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, command.tenant_id);
        const auto service_ctx =
            tenant_ctx.with_tenant(tenant_ctx.tenant_id(), ctx_.service_account());

        const auto catalogue = read_forward_catalogue();
        if (catalogue.empty()) {
            wf.fail("The system tenant holds no forward blueprint to copy.");
            return;
        }

        provision_step_result result;
        result.kind = command.kind;
        std::vector<ores::workflow::messaging::step_log_entry> step_log;
        for (const auto& party_name : parties) {
            const auto party = read_party_named(service_ctx, party_name);
            if (!party)
                throw std::runtime_error("The tenant holds no party named '" + party_name + "'.");

            const auto party_text = boost::uuids::to_string(party->id);
            result.parties.push_back(party_text);
            ores::nats::service::nats_client party_nats(
                nats_,
                ores::iam::client::make_tenant_session_provider(nats_,
                                                                service_token_,
                                                                command.tenant_id,
                                                                std::chrono::seconds{60},
                                                                party_text));
            const auto party_ctx = context_for_party(service_ctx, party->id);

            const auto plan = ores::marketdata::messaging::plan_party_forwards(
                catalogue,
                party->id,
                ores::refdata::repository::fx_forward_blueprint_repository{}.read_latest(
                    party_ctx));
            write_party_forward_plan(party_nats, plan, party_name);
            const auto& pairs = plan.pairs;

            const auto outcomes =
                run_party_forwards(wf, party_ctx, pairs, publish_reason, party_name);
            std::size_t published = 0;
            std::size_t held = 0;
            for (const auto& outcome : outcomes) {
                const auto line = party_name + ": " + outcome.pair;
                switch (outcome.how) {
                    case forward_outcome::state::published:
                        ++published;
                        result.forwards.push_back(line + ": " + outcome.detail);
                        break;
                    case forward_outcome::state::already_published:
                        ++held;
                        result.forwards_already_published.push_back(line);
                        break;
                    case forward_outcome::state::skipped:
                        result.forwards_skipped.push_back(line + ": " + outcome.detail);
                        break;
                    case forward_outcome::state::not_published:
                        result.forwards_not_published.push_back(line + ": " + outcome.detail);
                        break;
                }
            }
            ORES_LOG_SEV(lg(), ores::logging::info)
                << "publish_party_forwards: " << party_name << ": published " << published << " of "
                << pairs.size() << " pair(s)";
            wf.record(party_name + ": published forward sets for " + std::to_string(published) +
                      " of " + std::to_string(pairs.size()) + " pair(s)");
            // A refusal reads as a skip, so a service that refuses every pair
            // for a reason of its own, such as a permission, would otherwise
            // pass the step with nothing published.
            if (published == 0 && held == 0)
                result.forwards_not_published.push_back(
                    party_name + ": no pair could be built, and the party holds no forward set");
        }

        for (const auto& skipped : result.forwards_skipped)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::info,
                                .message = "skipped " + skipped,
                                .context = {}});
        for (const auto& not_published : result.forwards_not_published)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::warn,
                                .message = not_published,
                                .context = {}});
        if (!result.forwards_not_published.empty()) {
            std::string reason = std::to_string(result.forwards_not_published.size()) +
                                 " forward set(s) were not published. A rerun is safe: it "
                                 "publishes only the missing pairs:";
            for (const auto& line : result.forwards_not_published)
                reason += " " + line + ";";
            wf.fail(reason, step_log);
            return;
        }
        wf.complete(ores::utility::codec::json::write(result), step_log);
    }


    /**
     * @brief The surface blueprints the installation keeps, with every series
     * they name.
     *
     * Read as the service in the system tenant, where the catalogue lives, on
     * the same terms as the curve blueprints: no session inside that tenant, and
     * no tenant copy among the rows.
     */
    ores::marketdata::messaging::surface_blueprints read_surface_catalogue() {
        const auto system = ores::database::service::tenant_context::with_system_tenant(ctx_);
        ores::marketdata::messaging::surface_blueprints catalogue;
        catalogue.blueprints =
            ores::refdata::repository::fx_vol_surface_blueprint_repository{}.read_latest(system);
        if (catalogue.blueprints.empty())
            return catalogue;

        std::set<boost::uuids::uuid> blueprint_ids;
        std::vector<std::string> series_ids;
        for (const auto& b : catalogue.blueprints) {
            blueprint_ids.insert(b.id);
            series_ids.push_back(boost::uuids::to_string(b.output_series_id));
        }
        for (auto& p :
             ores::refdata::repository::fx_vol_surface_pillar_repository{}.read_latest(system)) {
            if (!blueprint_ids.contains(p.blueprint_id))
                continue;
            catalogue.pillars.push_back(std::move(p));
        }
        std::set<boost::uuids::uuid> pillar_ids;
        for (const auto& p : catalogue.pillars)
            pillar_ids.insert(p.id);
        for (auto& s :
             ores::refdata::repository::fx_vol_surface_pillar_source_repository{}.read_latest(
                 system)) {
            if (!pillar_ids.contains(s.pillar_id))
                continue;
            series_ids.push_back(boost::uuids::to_string(s.market_series_id));
            catalogue.sources.push_back(std::move(s));
        }
        std::ranges::sort(series_ids);
        series_ids.erase(std::unique(series_ids.begin(), series_ids.end()), series_ids.end());
        catalogue.series = ores::marketdata::repository::market_series_repository{}.read_latest(
            system, series_ids);
        return catalogue;
    }

    /// The series and surface blueprints one party holds, read where the step
    /// stands, on the same terms as the curve holdings.
    static ores::marketdata::messaging::party_surface_holdings
    read_party_surface_holdings(const ores::database::context& ctx,
                                const boost::uuids::uuid& party_id) {
        ores::marketdata::messaging::party_surface_holdings holdings;
        holdings.party_id = party_id;
        holdings.series = ores::marketdata::repository::market_series_repository{}.read_latest(ctx);
        for (const auto& b :
             ores::refdata::repository::fx_vol_surface_blueprint_repository{}.read_latest(ctx))
            if (b.party_id == party_id)
                holdings.blueprint_ids.insert(b.id);
        return holdings;
    }

    /// Writes the rows a surface plan names: the output series, then the
    /// blueprints, their pillars and the pillars' sources, each of which names
    /// the row before it.
    ///
    /// The write is asked of refdata and not made here, on the same terms as the
    /// curve plan: the blueprints, their pillars and their sources are refdata's
    /// tables, and this process holds the read privilege on them and no more.
    static void
    write_party_surface_plan(ores::nats::service::nats_client& client,
                             const ores::marketdata::messaging::party_surface_plan& plan,
                             const std::string& party_name) {
        constexpr std::string_view commentary =
            "Created by provisioning: the party's own copy of the system's surface blueprint";
        constexpr std::string_view reason = "system.new_record";
        const ores::utility::domain::precondition any{
            .kind = ores::utility::domain::precondition_kind::any};

        std::vector<ores::marketdata::messaging::market_series_change> series;
        for (const auto& s : plan.series_to_write)
            series.push_back({.write = {.id = s.id,
                                        .party_id = s.party_id,
                                        .oresmd_uri = s.oresmd_uri,
                                        .provider_code = s.provider_code,
                                        .series_subclass = s.series_subclass,
                                        .probability_measure = s.probability_measure,
                                        .derivation_kind = s.derivation_kind,
                                        .derivation_config_id = s.derivation_config_id,
                                        .derivation_config_version = s.derivation_config_version},
                              .precondition = any});
        write_in_batches<ores::marketdata::messaging::put_many_market_series_request>(
            client, series, reason, commentary, "output series", party_name);

        std::vector<ores::refdata::messaging::fx_vol_surface_blueprint_change> blueprints;
        for (const auto& b : plan.blueprints_to_write)
            blueprints.push_back({.write = {.id = b.id,
                                            .output_series_id = b.output_series_id,
                                            .name = b.name,
                                            .base_currency_code = b.base_currency_code,
                                            .quote_currency_code = b.quote_currency_code,
                                            .fx_option_convention_id = b.fx_option_convention_id,
                                            .smile_model = b.smile_model,
                                            .expiry_interpolation = b.expiry_interpolation,
                                            .output_expiries = b.output_expiries,
                                            .output_strikes = b.output_strikes},
                                  .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_fx_vol_surface_blueprints_request>(
            client, blueprints, reason, commentary, "blueprints", party_name);

        std::vector<ores::refdata::messaging::fx_vol_surface_pillar_change> pillars;
        for (const auto& p : plan.pillars_to_write)
            pillars.push_back({.write = {.id = p.id,
                                         .party_id = p.party_id,
                                         .blueprint_id = p.blueprint_id,
                                         .expiry_code = p.expiry_code,
                                         .strike_label = p.strike_label},
                               .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_fx_vol_surface_pillars_request>(
            client, pillars, reason, commentary, "pillars", party_name);

        std::vector<ores::refdata::messaging::fx_vol_surface_pillar_source_change> sources;
        for (const auto& s : plan.sources_to_write)
            sources.push_back({.write = {.id = s.id,
                                         .party_id = s.party_id,
                                         .pillar_id = s.pillar_id,
                                         .market_series_id = s.market_series_id,
                                         .contributor_code = s.contributor_code,
                                         .weight = s.weight},
                               .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_fx_vol_surface_pillar_sources_request>(
            client, sources, reason, commentary, "pillar sources", party_name);
    }

    /**
     * @brief Gives each party the step names its own FX volatility surface
     * blueprints.
     *
     * A surface is derived data, so it belongs to the party that calibrates it.
     * The party copies every blueprint the catalogue holds, and each pillar
     * source reads the party's own series of the same item from the same
     * provider, which its subscription to the derived source fills. The step
     * waits up to fifteen minutes in all for those series, writes the rows, and
     * fails naming each blueprint still waiting. A blueprint whose series its
     * source refuses, such as a pair no fixing publisher of the source can
     * express, is asked again for three minutes and then named with the
     * refusal: a source refuses a pair whose fixings have not all arrived,
     * and the service learns that it no longer does only at the source's
     * next announce. The source sets the time between two announces, a
     * minute for the derived source today, and the three minutes are not
     * read from it. A second run writes no row twice.
     *
     * The deadline is the step's and not each party's: what every party waits
     * for is the derived source's first send, which follows the public FX
     * backfill, a fetch whose length the network sets. The first party named
     * bears that wait, and the parties after it find their series filled.
     * Fifteen minutes sits inside the step's own budget of twenty,
     * orchestrating_step_timeout, so the step names the blueprints still
     * waiting before the workflow engine gives up on it.
     */
    void give_party_surface_blueprints(
        ores::service::messaging::workflow_step_context& wf,
        const ores::iam::workflow::provision_tenant_step_command& command) {
        constexpr auto quote_patience = std::chrono::minutes{15};
        constexpr auto refusal_patience = std::chrono::minutes{3};

        const auto arguments =
            ores::iam::workflow::parse_surface_blueprint_arguments(command.arguments_json);

        // The step acts in the tenant as its own service account, and then in
        // each party it names.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, command.tenant_id);
        const auto service_ctx =
            tenant_ctx.with_tenant(tenant_ctx.tenant_id(), ctx_.service_account());
        const auto parties = parties_of(service_ctx, arguments.parties);

        auto catalogue = read_surface_catalogue();
        if (catalogue.blueprints.empty()) {
            wf.fail("The system tenant holds no surface blueprint to copy.");
            return;
        }
        if (!arguments.pairs.empty())
            catalogue.blueprints = app::named_by(
                std::move(catalogue.blueprints), arguments.pairs, [](const auto& blueprint) {
                    return blueprint.base_currency_code + blueprint.quote_currency_code;
                });

        provision_step_result result;
        result.kind = command.kind;
        std::vector<ores::workflow::messaging::step_log_entry> step_log;
        std::vector<std::string> waiting;
        const auto deadline = std::chrono::steady_clock::now() + quote_patience;
        for (const auto& party_name : parties) {
            const auto party = read_party_named(service_ctx, party_name);
            if (!party)
                throw std::runtime_error("The tenant holds no party named '" + party_name + "'.");

            const auto party_text = boost::uuids::to_string(party->id);
            ores::nats::service::nats_client party_nats(
                nats_,
                ores::iam::client::make_tenant_session_provider(nats_,
                                                                service_token_,
                                                                command.tenant_id,
                                                                std::chrono::seconds{60},
                                                                party_text));
            const auto party_ctx = context_for_party(service_ctx, party->id);

            auto plan = ores::marketdata::messaging::plan_party_surfaces(
                catalogue, read_party_surface_holdings(party_ctx, party->id), refused_series());
            std::size_t waits = 0;
            // The time a refusal is asked again runs from the instant this party first met one:
            // it measures the source's next announce, which a wait of the party before it does
            // not bring nearer. A wait that ends past it is followed by one more plan, so the
            // freshest answer of the source decides.
            std::optional<std::chrono::steady_clock::time_point> refusal_deadline;
            const auto worth_another = [&] {
                const auto now = std::chrono::steady_clock::now();
                if (!refusal_deadline && !plan.refused.empty())
                    refusal_deadline = now + refusal_patience;
                return ores::marketdata::messaging::worth_planning_again(
                    plan, now, refusal_deadline.value_or(deadline), deadline);
            };
            while (worth_another()) {
                const auto wait = quote_backoff.after(++waits);
                const auto wait_seconds =
                    std::chrono::duration_cast<std::chrono::seconds>(wait).count();
                const auto line = party_name + ": " + std::to_string(plan.waiting.size()) +
                                  " surface blueprint(s) wait for their quotes and " +
                                  std::to_string(plan.refused.size()) +
                                  " for a source that refuses, asking again in " +
                                  std::to_string(wait_seconds) + "s";
                ORES_LOG_SEV(lg(), ores::logging::info)
                    << "give_party_surface_blueprints: " << line;
                wf.progress(party_name + ": surface blueprints with their quotes",
                            static_cast<std::int64_t>(plan.ready.size()),
                            static_cast<std::int64_t>(plan.ready.size() + plan.waiting.size() +
                                                      plan.refused.size()));
                step_log.push_back({.level = ores::workflow::messaging::step_log_level::info,
                                    .message = line,
                                    .context = {}});
                std::this_thread::sleep_for(wait);
                plan = ores::marketdata::messaging::plan_party_surfaces(
                    catalogue, read_party_surface_holdings(party_ctx, party->id), refused_series());
            }
            write_party_surface_plan(party_nats, plan, party_name);
            ORES_LOG_SEV(lg(), ores::logging::info)
                << "give_party_surface_blueprints: " << party_name << ": "
                << plan.blueprints_to_write.size() << " written, " << plan.ready.size() << " held, "
                << plan.waiting.size() << " waiting, " << plan.refused.size() << " refused";
            for (const auto& w : plan.waiting)
                waiting.push_back(party_name + ": " + w);
            for (const auto& r : plan.refused)
                waiting.push_back(party_name + ": " + r);
            result.parties.push_back(party_text);
        }
        if (!waiting.empty()) {
            std::string reason = std::to_string(waiting.size()) +
                                 " surface blueprint(s) were not given. A rerun is safe:";
            for (const auto& line : waiting)
                reason += " " + line + ";";
            wf.fail(reason, step_log);
            return;
        }
        wf.complete(ores::utility::codec::json::write(result), step_log);
    }

    /**
     * @brief The context one party's own work runs in.
     *
     * The step acts as the service and never as a person, so its context is the
     * tenant's, narrowed to one party and to the parties that party sees: the
     * same scope the session a request carried gave it, without a token. The
     * policy refuses a read for anything outside it, so the narrowing is the
     * authority and not a convention.
     */
    ores::database::context context_for_party(const ores::database::context& tenant_ctx,
                                              const boost::uuids::uuid& party_id) const {
        const auto visible = ores::database::query_builder::execute_parameterized_string_query(
            tenant_ctx,
            "SELECT unnest(ores_refdata_visible_party_ids_fn($1::uuid, $2::uuid))::text",
            {tenant_ctx.tenant_id().to_string(), boost::uuids::to_string(party_id)},
            lg(),
            "Reading the parties the party the step serves sees");
        std::vector<boost::uuids::uuid> visible_ids;
        visible_ids.reserve(visible.size());
        boost::uuids::string_generator parse;
        for (const auto& text : visible)
            visible_ids.push_back(parse(text));
        return tenant_ctx.with_party(
            tenant_ctx.tenant_id(), party_id, std::move(visible_ids), tenant_ctx.service_account());
    }

    /// The party the step names, by its exact full name, one page at a time,
    /// read in the tenant rather than asked of refdata.
    static std::optional<ores::refdata::domain::party>
    read_party_named(const ores::database::context& ctx, const std::string& full_name) {
        constexpr std::uint32_t page_size = 1000;
        for (std::uint32_t offset = 0;; offset += page_size) {
            const auto page =
                ores::refdata::repository::party_repository{}.read_latest(ctx, offset, page_size);
            for (const auto& party : page)
                if (party.full_name == full_name)
                    return party;
            if (page.size() < page_size)
                return std::nullopt;
        }
    }

    /// What one surface of a party came to, in the step's own terms.
    struct surface_outcome {
        enum class state { published, already_published, held_back, not_published } how;
        /// The blueprint's name, as the party reads it.
        std::string name;
        /// The detail a person reads for the state, when the state has one.
        std::string detail;
    };

    /// The most attempts one surface gets when the store makes it wait for a
    /// connection. A pool that is full for a moment is not a surface that
    /// cannot be published, and lanes share the pool with the ingest.
    static constexpr int surface_attempts = 3;

    /// One surface the party's set can carry: the subject the raise names, and
    /// the names a person reads.
    struct surface_member {
        boost::uuids::uuid blueprint_id{};
        std::string name;
        std::chrono::system_clock::time_point as_of{};
        std::string forward_publish_id;
        /// The soft findings the run signs off by publishing the surface, or empty.
        std::string signed_off;
    };

    /// The reason a run raises a set under, with every soft finding it signs off by name.
    ///
    /// A run has no person to decide, so its rule is the approver: it signs a soft finding off
    /// and says so on the request, where a person reading the publish later finds it.
    static std::string reason_with_sign_offs(std::string_view reason,
                                             const std::vector<surface_member>& members) {
        std::string out(reason);
        for (const auto& member : members)
            if (!member.signed_off.empty())
                out += " The run signs off " + member.name + ": " + member.signed_off + ".";
        return out;
    }

    /// The detail of a published surface, naming what the run signed off when it signed any.
    static std::string published_detail(std::string detail, const surface_member& member) {
        if (!member.signed_off.empty())
            detail += "; signed off: " + member.signed_off;
        return detail;
    }

    /// What a party's preview came to: the members its set can carry, and the
    /// surfaces already decided, each with its reason.
    struct party_surface_preview {
        std::vector<surface_member> members;
        std::vector<surface_outcome> decided;
    };

    /// Whether an earlier run published the blueprint's surface at or before the as-of, asked
    /// twice more when the store made the read wait.
    static bool
    published_before(const ores::database::context& ctx,
                     const ores::marketdata::service::app::surface_calibration_recipe& recipe,
                     std::chrono::system_clock::time_point as_of) {
        ores::marketdata::messaging::get_published_fx_vol_surface_request request;
        request.blueprint_id = boost::uuids::to_string(recipe.blueprint.id);
        request.as_of = as_of;
        for (int attempt = 1;; ++attempt) {
            try {
                return ores::marketdata::service::app::fx_vol_surface_published_reader::
                    read_published(ctx, request)
                        .success;
            } catch (const ores::database::pq::store_error& e) {
                if (!e.retryable() || attempt >= surface_attempts)
                    throw;
                std::this_thread::sleep_for(std::chrono::milliseconds{200 * attempt});
            }
        }
    }

    /**
     * @brief Calibrates a party's surfaces at one instant, as one batch, without publishing
     * them.
     *
     * The calibration is the service's own work, so it is called rather than asked for: a
     * request to itself would queue behind the tick ingest and the sweep. A surface an earlier
     * run published is decided before the batch and never joins it, so a rerun raises no request
     * for a set that is already there. The read answers the newest published surface at or
     * before the as-of, so a surface an earlier run published is found by a later one even when
     * a newer publish has since superseded it. The rest are calibrated together: every fit ends
     * before the first row is written, and the candidates are written as one set. A surface held
     * back for a decider is named and left out, because provisioning has no decider to weigh it,
     * and a surface that could not be calibrated is named with its reason.
     */
    party_surface_preview preview_party_surfaces(
        ores::service::messaging::workflow_step_context& wf,
        const ores::database::context& ctx,
        const std::vector<ores::marketdata::service::app::surface_calibration_recipe>& recipes,
        const std::map<boost::uuids::uuid, ores::marketdata::service::app::surface_series_quotes>&
            quotes,
        std::chrono::system_clock::time_point as_of,
        const std::string& party_name) const {
        party_surface_preview preview;
        const auto total = static_cast<std::int64_t>(recipes.size());
        std::vector<const ores::marketdata::service::app::surface_calibration_recipe*> batch;
        batch.reserve(recipes.size());
        for (const auto& recipe : recipes) {
            try {
                if (published_before(ctx, recipe, as_of)) {
                    preview.decided.push_back({.how = surface_outcome::state::already_published,
                                               .name = recipe.blueprint.name,
                                               .detail = {}});
                    continue;
                }
            } catch (const std::exception& e) {
                preview.decided.push_back({.how = surface_outcome::state::not_published,
                                           .name = recipe.blueprint.name,
                                           .detail = e.what()});
                continue;
            }
            batch.push_back(&recipe);
        }
        wf.progress(party_name + ": calibrating " + std::to_string(batch.size()) + " surface(s)",
                    total - static_cast<std::int64_t>(batch.size()),
                    total);

        const auto calibrated =
            ores::marketdata::service::app::fx_vol_surface_calibration_service::calibrate_batch(
                ctx, batch, quotes, as_of);
        for (std::size_t i = 0; i < batch.size(); ++i) {
            const auto& blueprint = batch[i]->blueprint;
            if (!calibrated[i].success) {
                preview.decided.push_back({.how = surface_outcome::state::not_published,
                                           .name = blueprint.name,
                                           .detail = calibrated[i].message});
                continue;
            }
            const auto findings = ores::marketdata::messaging::findings_of(calibrated[i]);
            if (const auto reason = findings.held_back()) {
                preview.decided.push_back({.how = surface_outcome::state::held_back,
                                           .name = blueprint.name,
                                           .detail = *reason});
            } else {
                preview.members.push_back({.blueprint_id = blueprint.id,
                                           .name = blueprint.name,
                                           .as_of = calibrated[i].as_of,
                                           .forward_publish_id = calibrated[i].forward_publish_id,
                                           .signed_off = findings.to_sign_off().value_or("")});
            }
        }
        wf.progress(party_name + ": calibrated", total, total);
        return preview;
    }

    /**
     * @brief Publishes the members of an approved set, one act each.
     *
     * The set is one request the decider answered; each member is still its own
     * publish, and each answers in the words the publish path uses, so a member
     * the gate refuses is reported without taking its neighbours with it.
     */
    std::vector<surface_outcome> publish_party_surface_set(const ores::database::context& ctx,
                                                           const party_surface_preview& preview,
                                                           const std::string& request_id) const {
        std::vector<surface_outcome> outcomes;
        outcomes.reserve(preview.members.size());
        for (const auto& member : preview.members) {
            ores::marketdata::messaging::publish_fx_vol_surface_response answer;
            try {
                const auto attempted = ores::marketdata::service::app::resolve_publication_subject(
                    ctx,
                    ores::marketdata::service::app::derived_kind::fx_vol_surface,
                    boost::uuids::to_string(member.blueprint_id),
                    member.as_of);
                const auto applied = ores::marketdata::service::app::apply_publication(
                    ctx,
                    ores::marketdata::service::app::derived_kind::fx_vol_surface,
                    request_id,
                    attempted);
                answer.approval_request_id = request_id;
                answer.state_code = applied.state_code;
                if (applied.status ==
                    ores::marketdata::service::app::publication_status::published) {
                    answer.success = true;
                    answer.message = "Published.";
                    answer.published_at = applied.facts.published_at;
                    answer.published_by = applied.facts.published_by;
                } else {
                    answer.message = applied.message;
                }
            } catch (const std::exception& e) {
                answer.success = false;
                answer.message = e.what();
            }
            if (answer.success && answer.published_at) {
                outcomes.push_back(
                    {.how = surface_outcome::state::published,
                     .name = member.name,
                     .detail = published_detail(
                         "as of " + ores::platform::time::datetime::to_iso8601_utc(member.as_of) +
                             ", from forward set " + member.forward_publish_id,
                         member)});
            } else if (answer.success) {
                outcomes.push_back({.how = surface_outcome::state::not_published,
                                    .name = member.name,
                                    .detail = "the request " + answer.approval_request_id + " is " +
                                              answer.state_code +
                                              " and no person has answered it"});
            } else {
                outcomes.push_back({.how = surface_outcome::state::not_published,
                                    .name = member.name,
                                    .detail = answer.message});
            }
        }
        return outcomes;
    }

    /**
     * @brief The interest rate surface blueprints the installation keeps, with the series they
     * name.
     *
     * The catalogue is the system party's, on the same terms as the FX one: the blueprint a party
     * copies is the one the installation states, and a party's copy is never copied again, which
     * a catalogue holding every visible blueprint would plan.
     */
    ores::marketdata::messaging::ir_surface_blueprints read_ir_surface_catalogue() {
        const auto system = ores::database::service::tenant_context::with_system_tenant(ctx_);
        ores::marketdata::messaging::ir_surface_blueprints catalogue;
        const auto system_party = ores::database::query_builder::execute_parameterized_string_query(
            system,
            "SELECT ores_iam_account_parties_system_party_id_fn($1::uuid)::text",
            {system.tenant_id().to_string()},
            lg(),
            "Reading the installation's system party");
        const auto system_party_id = boost::uuids::string_generator{}(system_party.at(0));
        for (auto& blueprint :
             ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(system))
            if (blueprint.party_id == system_party_id)
                catalogue.blueprints.push_back(std::move(blueprint));
        if (catalogue.blueprints.empty())
            return catalogue;

        std::vector<std::string> series_ids;
        for (const auto& b : catalogue.blueprints) {
            series_ids.push_back(boost::uuids::to_string(b.output_series_id));
            series_ids.push_back(boost::uuids::to_string(b.source_series_id));
        }
        std::ranges::sort(series_ids);
        series_ids.erase(std::unique(series_ids.begin(), series_ids.end()), series_ids.end());
        catalogue.series = ores::marketdata::repository::market_series_repository{}.read_latest(
            system, series_ids);
        return catalogue;
    }

    /// The series and interest rate blueprints one party holds, read where the step stands.
    static ores::marketdata::messaging::party_ir_surface_holdings
    read_party_ir_surface_holdings(const ores::database::context& ctx,
                                   const boost::uuids::uuid& party_id) {
        ores::marketdata::messaging::party_ir_surface_holdings holdings;
        holdings.party_id = party_id;
        holdings.series = ores::marketdata::repository::market_series_repository{}.read_latest(ctx);
        const auto blueprints =
            ores::refdata::repository::ir_vol_surface_blueprint_repository{}.read_latest(ctx);
        for (const auto& b : blueprints)
            if (b.party_id == party_id)
                holdings.blueprint_ids.insert(b.id);
        return holdings;
    }

    /// Writes the rows an interest rate plan names: the party's surface series, then its
    /// blueprint, which names it.
    static void
    write_party_ir_surface_plan(ores::nats::service::nats_client& client,
                                const ores::marketdata::messaging::party_ir_surface_plan& plan,
                                const std::string& party_name) {
        constexpr std::string_view commentary =
            "Created by provisioning: the party's own copy of the system's interest rate "
            "volatility surface blueprint";
        constexpr std::string_view reason = "system.new_record";
        const ores::utility::domain::precondition any{
            .kind = ores::utility::domain::precondition_kind::any};

        std::vector<ores::marketdata::messaging::market_series_change> series;
        for (const auto& s : plan.series_to_write)
            series.push_back({.write = {.id = s.id,
                                        .party_id = s.party_id,
                                        .oresmd_uri = s.oresmd_uri,
                                        .provider_code = s.provider_code,
                                        .series_subclass = s.series_subclass,
                                        .probability_measure = s.probability_measure,
                                        .derivation_kind = s.derivation_kind,
                                        .derivation_config_id = s.derivation_config_id,
                                        .derivation_config_version = s.derivation_config_version},
                              .precondition = any});
        write_in_batches<ores::marketdata::messaging::put_many_market_series_request>(
            client, series, reason, commentary, "surface series", party_name);

        std::vector<ores::refdata::messaging::ir_vol_surface_blueprint_change> blueprints;
        for (const auto& b : plan.blueprints_to_write)
            blueprints.push_back({.write = {.id = b.id,
                                            .output_series_id = b.output_series_id,
                                            .name = b.name,
                                            .currency_code = b.currency_code,
                                            .volatility_type = b.volatility_type,
                                            .shift = b.shift,
                                            .smile_model = b.smile_model,
                                            .expiry_interpolation = b.expiry_interpolation,
                                            .source_series_id = b.source_series_id,
                                            .output_expiries = b.output_expiries,
                                            .output_terms = b.output_terms,
                                            .output_strike_levels = b.output_strike_levels},
                                  .precondition = any});
        write_in_batches<ores::refdata::messaging::put_many_ir_vol_surface_blueprints_request>(
            client, blueprints, reason, commentary, "interest rate blueprints", party_name);
    }

    /// What a run states as its reason for raising a party's FX surfaces.
    static constexpr std::string_view fx_publish_reason =
        "Provisioning calibrates the party's surface from its volatility quotes and its published "
        "forward sets.";
    /// What a run states as its reason for raising a party's interest rate surfaces.
    static constexpr std::string_view ir_publish_reason =
        "Provisioning calibrates the party's interest rate surface from the volatility quotes its "
        "subscription delivered, through the blueprint the installation states.";

    /// What one pass over a party's surfaces came to, in the step's own terms.
    ///
    /// Each line names its party, so the step merges the passes of every party into one record
    /// without knowing which kind said what.
    struct surface_pass {
        /// How many surfaces the party states, which is what its pass is measured against.
        std::size_t considered = 0;
        std::vector<std::string> published;
        std::vector<std::string> already_published;
        std::vector<std::string> held_back;
        std::vector<std::string> not_published;
        std::vector<std::string> without_quotes;
    };

    /**
     * @brief Calibrates and publishes a party's FX volatility surfaces.
     *
     * A surface is derived data, so it belongs to the party whose blueprint,
     * quotes and forward sets it reads. Each blueprint the party holds is
     * calibrated at the present instant and published under the tenant's
     * auto-approval.
     *
     * The step does the work itself rather than asking its own service for it:
     * the context is the tenant's, narrowed to the party, and the party's
     * surfaces run in lanes beside each other.
     *
     * A surface with arbitrage, a fit that did not converge or a pillar beyond
     * the tolerance is held back and named: a decider would weigh it, and
     * provisioning has none. A surface that cannot be calibrated, or is raised
     * and not published, fails the step, named with its party. A second run
     * publishes only the surfaces that are still missing.
     */
    surface_pass publish_party_fx_surfaces(ores::service::messaging::workflow_step_context& wf,
                                           const ores::database::context& party_ctx,
                                           const boost::uuids::uuid& party_id,
                                           std::chrono::system_clock::time_point as_of,
                                           const std::string& party_name) {
        surface_pass pass;
        const auto recipes =
            ores::marketdata::service::app::fx_vol_surface_calibration_service::read_party_recipes(
                party_ctx);
        pass.considered = recipes.size();
        if (recipes.empty()) {
            pass.not_published.push_back(party_name + ": the party holds no surface blueprint");
            return pass;
        }

        const auto quotes =
            ores::marketdata::service::app::fx_vol_surface_calibration_service::read_party_quotes(
                party_ctx, as_of);

        // One request for the party's set: a decider answers once for the
        // surfaces the party can calibrate, and each member is published
        // under it.
        auto preview = preview_party_surfaces(wf, party_ctx, recipes, quotes, as_of, party_name);
        std::vector<surface_outcome> outcomes;
        if (!preview.members.empty()) {
            std::vector<ores::marketdata::service::app::publication_request> requests;
            requests.reserve(preview.members.size());
            for (const auto& member : preview.members)
                requests.push_back({.subject_key = boost::uuids::to_string(member.blueprint_id),
                                    .as_of = member.as_of});
            const auto raised = ores::marketdata::service::app::raise_publication(
                party_ctx,
                ores::marketdata::service::app::derived_kind::fx_vol_surface,
                requests,
                reason_with_sign_offs(fx_publish_reason, preview.members),
                party_id,
                ores::marketdata::service::app::set_raise::keep_acceptable);
            for (const auto& refused : raised.refused)
                pass.not_published.push_back(party_name + ": " + refused.first + ": " +
                                             refused.second);
            outcomes = publish_party_surface_set(party_ctx, preview, raised.request_id);
        }
        for (auto& decided : preview.decided)
            outcomes.push_back(std::move(decided));

        for (const auto& outcome : outcomes) {
            const auto line = party_name + ": " + outcome.name;
            switch (outcome.how) {
                case surface_outcome::state::published:
                    pass.published.push_back(line + ": " + outcome.detail);
                    break;
                case surface_outcome::state::already_published:
                    pass.already_published.push_back(line);
                    break;
                case surface_outcome::state::held_back:
                    pass.held_back.push_back(line + ": " + outcome.detail);
                    break;
                case surface_outcome::state::not_published:
                    pass.not_published.push_back(line + ": " + outcome.detail);
                    break;
            }
        }
        if (outcomes.empty()) {
            // The party holds blueprints and the step found nothing to say about any of
            // them, which is the case of a party with no volatility quote: the plan is
            // empty, so no surface is published, held back or refused. A run that stays
            // silent here reads as one that published, and the party's read is empty with
            // no statement of why.
            pass.without_quotes.push_back(
                party_name + ": 0 of " + std::to_string(recipes.size()) +
                " surface(s) published: the party holds no volatility quote");
        }
        return pass;
    }

    /**
     * @brief Calibrates and publishes a party's interest rate volatility surfaces.
     *
     * The party's blueprint is the system's, copied under the party by this step, so what it
     * reads is the party's own series of the same item from the same provider and what it writes
     * is the party's own surface series. That is the same rule the FX pass follows, and the same
     * lifecycle publishes it.
     *
     * A blueprint waits for its quotes until quote_deadline. A swaption surface reads the derived
     * source, which states a day's rates once, so its quotes are there or are not coming; a cap
     * and floor surface reads a vendor feed, whose first tick can land after the run reaches this
     * pass. The deadline is the run's, shared by its parties, so a quote that never comes costs
     * the wait once. A party still without its quotes at the deadline is named as one that holds
     * no quote, which is the absence the run must not pass over, and the copy is written by the
     * run that finds them.
     */
    surface_pass
    publish_party_ir_surfaces(const ores::marketdata::messaging::ir_surface_blueprints& catalogue,
                              const ores::database::context& blueprint_ctx,
                              const ores::database::context& party_ctx,
                              const boost::uuids::uuid& party_id,
                              std::chrono::system_clock::time_point as_of,
                              const std::string& party_name,
                              std::chrono::steady_clock::time_point quote_deadline) {
        surface_pass pass;
        auto plan = ores::marketdata::messaging::plan_party_ir_vol_surfaces(
            catalogue, read_party_ir_surface_holdings(party_ctx, party_id));
        std::size_t waits = 0;
        while (!plan.waiting.empty() && std::chrono::steady_clock::now() < quote_deadline) {
            const auto wait = quote_backoff.after(++waits);
            ORES_LOG_SEV(lg(), ores::logging::info)
                << "publish_party_surfaces: " << party_name << ": " << plan.waiting.size()
                << " interest rate surface(s) wait for their quotes, asking again in "
                << std::chrono::duration_cast<std::chrono::seconds>(wait).count() << "s";
            std::this_thread::sleep_for(wait);
            plan = ores::marketdata::messaging::plan_party_ir_vol_surfaces(
                catalogue, read_party_ir_surface_holdings(party_ctx, party_id));
        }
        // A quote that arrived during the wait is newer than the run's as-of, so the surface is
        // read at the instant the wait ended.
        if (waits > 0)
            as_of = std::chrono::system_clock::now();
        pass.considered = plan.ready.size() + plan.waiting.size();
        // The kind is new and the pass states what it found before it states what it did: a run
        // that holds no interest rate blueprint at all and a run whose blueprint it cannot copy
        // both publish nothing, and this line is what tells them apart.
        ORES_LOG_SEV(lg(), ores::logging::info)
            << "publish_party_surfaces: " << party_name << ": " << plan.ready.size()
            << " interest rate surface(s) it can calibrate, " << plan.waiting.size()
            << " without their quotes";
        for (const auto& waiting : plan.waiting)
            pass.without_quotes.push_back(party_name + ": " + waiting);

        if (!plan.series_to_write.empty() || !plan.blueprints_to_write.empty()) {
            ores::nats::service::nats_client party_nats(
                nats_,
                ores::iam::client::make_tenant_session_provider(nats_,
                                                                service_token_,
                                                                party_ctx.tenant_id().to_string(),
                                                                std::chrono::seconds{60},
                                                                boost::uuids::to_string(party_id)));
            write_party_ir_surface_plan(party_nats, plan, party_name);
        }

        std::vector<surface_outcome> outcomes;
        std::vector<surface_member> members;
        for (const auto& held : plan.ready) {
            // The read answers the newest published surface at or before the as-of, so a
            // surface an earlier run published is found by a later one and no second request
            // is raised for a set that is already there.
            ores::marketdata::messaging::get_published_ir_vol_surface_request published_before;
            published_before.blueprint_id = boost::uuids::to_string(held.blueprint_id);
            published_before.as_of = as_of;
            if (ores::marketdata::service::app::ir_vol_surface_published_reader::read_published(
                    party_ctx, blueprint_ctx, published_before)
                    .success) {
                outcomes.push_back({.how = surface_outcome::state::already_published,
                                    .name = held.name,
                                    .detail = {}});
                continue;
            }

            // The series is read once to tell an absence from a refusal. A party that holds the
            // series and no quote in it has not received its quotes yet, which is the absence a
            // run states as a warning; a calibration asked anyway answers that the series holds
            // no quote, and the step would count it among the surfaces it could not publish.
            const auto quotes =
                ores::marketdata::repository::market_observation_repository{}.read_as_of(
                    party_ctx, held.quote_series_id, as_of);
            if (quotes.empty()) {
                pass.without_quotes.push_back(party_name + ": " + held.name +
                                              ": its series holds no quote at the as-of");
                continue;
            }

            ores::marketdata::messaging::calibrate_ir_vol_surface_request calibrate;
            calibrate.blueprint_id = boost::uuids::to_string(held.blueprint_id);
            calibrate.as_of = as_of;
            auto calibrated =
                ores::marketdata::service::app::ir_vol_surface_calibration_service::calibrate(
                    party_ctx, calibrate);
            // A contributor drops quotes at random, and a cell its first tick dropped arrives on
            // the next. A pricer refuses a surface whose money is missing at a cell, so while the
            // run's patience lasts the surface is fitted again after the next tick rather than
            // published without it. A cap surface states no money, and its pricer reads the
            // strikes it has.
            const auto lacks_money = [](const auto& fitted) {
                return std::ranges::any_of(fitted.missing, [](const auto& cell) {
                    return std::ranges::find(cell.missing_levels, "ATM") !=
                           cell.missing_levels.end();
                });
            };
            std::size_t gaps = 0;
            while (calibrated.success && lacks_money(calibrated) &&
                   std::chrono::steady_clock::now() < quote_deadline) {
                const auto wait = quote_backoff.after(++gaps);
                ORES_LOG_SEV(lg(), ores::logging::info)
                    << "publish_party_surfaces: " << party_name << ": " << held.name
                    << " lacks the money at " << calibrated.missing.size()
                    << " cell(s), fitting it again in "
                    << std::chrono::duration_cast<std::chrono::seconds>(wait).count() << "s";
                std::this_thread::sleep_for(wait);
                calibrate.as_of = std::chrono::system_clock::now();
                calibrated =
                    ores::marketdata::service::app::ir_vol_surface_calibration_service::calibrate(
                        party_ctx, calibrate);
            }
            if (calibrated.success && lacks_money(calibrated))
                pass.without_quotes.push_back(
                    party_name + ": " + held.name + ": published without the money at " +
                    std::to_string(calibrated.missing.size()) +
                    " cell(s) its quotes never stated within the run's patience");
            if (!calibrated.success) {
                outcomes.push_back({.how = surface_outcome::state::not_published,
                                    .name = held.name,
                                    .detail = calibrated.message});
                continue;
            }
            const auto findings = ores::marketdata::messaging::findings_of(calibrated);
            if (const auto reason = findings.held_back()) {
                outcomes.push_back({.how = surface_outcome::state::held_back,
                                    .name = held.name,
                                    .detail = *reason});
                continue;
            }
            members.push_back({.blueprint_id = held.blueprint_id,
                               .name = held.name,
                               .as_of = calibrated.as_of,
                               .signed_off = findings.to_sign_off().value_or("")});
        }

        if (!members.empty()) {
            std::map<std::string, std::string> name_of;
            std::vector<ores::marketdata::service::app::publication_request> requests;
            requests.reserve(members.size());
            for (const auto& member : members) {
                const auto key = boost::uuids::to_string(member.blueprint_id);
                name_of.emplace(key, member.name);
                requests.push_back({.subject_key = key, .as_of = member.as_of});
            }
            const auto raised = ores::marketdata::service::app::raise_publication(
                party_ctx,
                ores::marketdata::service::app::derived_kind::ir_vol_surface,
                requests,
                reason_with_sign_offs(ir_publish_reason, members),
                party_id,
                ores::marketdata::service::app::set_raise::keep_acceptable);
            std::set<std::string> refused_keys;
            for (const auto& refused : raised.refused) {
                refused_keys.insert(refused.first);
                const auto named = name_of.find(refused.first);
                pass.not_published.push_back(
                    party_name + ": " + (named == name_of.end() ? refused.first : named->second) +
                    ": " + refused.second);
            }
            for (const auto& member : members) {
                // A member the raise refused has been named, and applying it would name it
                // twice.
                if (refused_keys.contains(boost::uuids::to_string(member.blueprint_id)))
                    continue;
                try {
                    const auto attempted =
                        ores::marketdata::service::app::resolve_publication_subject(
                            party_ctx,
                            ores::marketdata::service::app::derived_kind::ir_vol_surface,
                            boost::uuids::to_string(member.blueprint_id),
                            member.as_of);
                    const auto applied = ores::marketdata::service::app::apply_publication(
                        party_ctx,
                        ores::marketdata::service::app::derived_kind::ir_vol_surface,
                        raised.request_id,
                        attempted);
                    if (applied.status ==
                        ores::marketdata::service::app::publication_status::published) {
                        outcomes.push_back(
                            {.how = surface_outcome::state::published,
                             .name = member.name,
                             .detail = published_detail(
                                 "as of " +
                                     ores::platform::time::datetime::to_iso8601_utc(member.as_of),
                                 member)});
                    } else {
                        outcomes.push_back({.how = surface_outcome::state::not_published,
                                            .name = member.name,
                                            .detail = applied.message});
                    }
                } catch (const std::exception& e) {
                    outcomes.push_back({.how = surface_outcome::state::not_published,
                                        .name = member.name,
                                        .detail = e.what()});
                }
            }
        }

        for (const auto& outcome : outcomes) {
            const auto line = party_name + ": " + outcome.name;
            switch (outcome.how) {
                case surface_outcome::state::published:
                    pass.published.push_back(line + ": " + outcome.detail);
                    break;
                case surface_outcome::state::already_published:
                    pass.already_published.push_back(line);
                    break;
                case surface_outcome::state::held_back:
                    pass.held_back.push_back(line + ": " + outcome.detail);
                    break;
                case surface_outcome::state::not_published:
                    pass.not_published.push_back(line + ": " + outcome.detail);
                    break;
            }
        }
        return pass;
    }

    /**
     * @brief The parties a step names, or every party of the tenant when it names
     * none.
     *
     * A starting point that is not one tenant's demonstration cannot name a
     * party: the party is minted from the tenant's own code, so the same profile
     * serves any tenant only if it can say "the tenant's own". An empty list is
     * that sentence, and a step that names parties still means exactly them.
     *
     * The names are the parties' full names, which is the name the step resolves
     * a party by.
     */
    std::vector<std::string> parties_of(const ores::database::context& ctx,
                                        std::vector<std::string> named) {
        if (!named.empty())
            return named;

        constexpr std::uint32_t page_size = 1000;
        std::vector<std::string> names;
        for (std::uint32_t offset = 0;; offset += page_size) {
            const auto page =
                ores::refdata::repository::party_repository{}.read_latest(ctx, offset, page_size);
            for (const auto& party : page)
                names.push_back(party.full_name);
            if (page.size() < page_size)
                return names;
        }
    }

    /**
     * @brief Calibrates and publishes each party's volatility surfaces, of both kinds.
     *
     * A surface is derived data, so it belongs to the party whose blueprint, quotes and forward
     * sets it reads. The party's FX surfaces and its interest rate surfaces are each one pass,
     * and each pass raises one request for its kind's set.
     *
     * A surface with arbitrage, a fit that did not converge or a cell beyond the tolerance is
     * held back and named: a decider would weigh it, and provisioning has none. A surface that
     * cannot be calibrated, or is raised and not published, fails the step, named with its party.
     * A party that holds a blueprint and no quote is a warning, because the run must not read as
     * one that published it. A second run publishes only the surfaces that are still missing.
     */
    void publish_party_surfaces(ores::service::messaging::workflow_step_context& wf,
                                const ores::iam::workflow::provision_tenant_step_command& command) {
        // The step acts in the tenant as its own service account, and then in
        // each party it names.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, command.tenant_id);
        const auto service_ctx =
            tenant_ctx.with_tenant(tenant_ctx.tenant_id(), ctx_.service_account());
        const auto parties =
            parties_of(service_ctx,
                       ores::iam::workflow::parse_party_surfaces_arguments(command.arguments_json));

        // The installation states its interest rate blueprint once, so the catalogue is read
        // once for the run and every party copies from it.
        const auto ir_catalogue = read_ir_surface_catalogue();
        // A cap feed and the swaption surface whose state it reads each tick every five minutes
        // from a random phase, and a cap that ticks before that state publishes quotes on its
        // next tick: ten minutes in the worst case. Eleven sees it, and stays inside the step's
        // twenty minute budget beside the FX pass. The deadline is the step's, shared by every
        // party and surface, so the waits of all of them end together.
        constexpr auto ir_quote_patience = std::chrono::minutes{11};
        const auto ir_quote_deadline = std::chrono::steady_clock::now() + ir_quote_patience;

        provision_step_result result;
        result.kind = command.kind;
        std::vector<ores::workflow::messaging::step_log_entry> step_log;
        for (const auto& party_name : parties) {
            const auto party = read_party_named(service_ctx, party_name);
            if (!party)
                throw std::runtime_error("The tenant holds no party named '" + party_name + "'.");

            const auto party_ctx = context_for_party(service_ctx, party->id);
            const auto as_of = std::chrono::system_clock::now();
            result.parties.push_back(boost::uuids::to_string(party->id));

            std::vector<surface_pass> passes;
            passes.push_back(
                publish_party_fx_surfaces(wf, party_ctx, party->id, as_of, party_name));
            passes.push_back(publish_party_ir_surfaces(ir_catalogue,
                                                       service_ctx,
                                                       party_ctx,
                                                       party->id,
                                                       as_of,
                                                       party_name,
                                                       ir_quote_deadline));
            for (const auto& pass : passes) {
                result.surfaces.insert(
                    result.surfaces.end(), pass.published.begin(), pass.published.end());
                result.surfaces_already_published.insert(result.surfaces_already_published.end(),
                                                         pass.already_published.begin(),
                                                         pass.already_published.end());
                result.surfaces_held_back.insert(
                    result.surfaces_held_back.end(), pass.held_back.begin(), pass.held_back.end());
                result.surfaces_not_published.insert(result.surfaces_not_published.end(),
                                                     pass.not_published.begin(),
                                                     pass.not_published.end());
                result.surfaces_without_quotes.insert(result.surfaces_without_quotes.end(),
                                                      pass.without_quotes.begin(),
                                                      pass.without_quotes.end());
            }

            const auto published = std::ranges::fold_left(
                passes, std::size_t{0}, [](std::size_t sum, const surface_pass& pass) {
                    return sum + pass.published.size();
                });
            const auto stated = std::ranges::fold_left(
                passes, std::size_t{0}, [](std::size_t sum, const surface_pass& pass) {
                    return sum + pass.considered;
                });
            ORES_LOG_SEV(lg(), ores::logging::info)
                << "publish_party_surfaces: " << party_name << ": published " << published << " of "
                << stated << " surface(s)";
            wf.record(party_name + ": published " + std::to_string(published) + " of " +
                      std::to_string(stated) + " surface(s)");
        }

        for (const auto& held : result.surfaces_held_back)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::warn,
                                .message = "held back " + held,
                                .context = {}});
        for (const auto& not_published : result.surfaces_not_published)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::warn,
                                .message = not_published,
                                .context = {}});
        // A surface the party holds a blueprint for and no quote is stated with the warnings, so
        // the run's record says what it left out and not only what it refused.
        for (const auto& without_quotes : result.surfaces_without_quotes)
            step_log.push_back({.level = ores::workflow::messaging::step_log_level::warn,
                                .message = without_quotes,
                                .context = {}});
        if (!result.surfaces_not_published.empty()) {
            std::string reason = std::to_string(result.surfaces_not_published.size()) +
                                 " surface(s) were not published. A rerun is safe: it publishes "
                                 "only the missing surfaces:";
            for (const auto& line : result.surfaces_not_published)
                reason += " " + line + ";";
            wf.fail(reason, step_log);
            return;
        }
        // A party with blueprints and no quote is not a failure of the step: a profile may
        // publish the surfaces only after the feeds that write their quotes have run. It is
        // a warning, because the run must not read as one that published them.
        if (!result.surfaces_without_quotes.empty())
            wf.warn(ores::utility::codec::json::write(result), step_log);
        else
            wf.complete(ores::utility::codec::json::write(result), step_log);
    }

    /// What the adapters refuse to send now; nothing when the handler was given no source.
    [[nodiscard]] ores::marketdata::messaging::refused_series refused_series() const {
        return refused_ ? refused_() : ores::marketdata::messaging::refused_series{};
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::nats::service::nats_client::token_provider service_token_;
    refused_source refused_;
};

}

#endif
