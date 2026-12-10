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
#include "ores.database/domain/context.hpp"
#include "ores.database/service/context_factory.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.workflow.api/messaging/workflow_protocol.hpp"
#include "ores.workflow.api/service/workflow_definition.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include "ores.workflow.core/messaging/workflow_handler.hpp"
#include "ores.workflow.core/messaging/workflow_query_handler.hpp"
#include "ores.workflow.core/repository/live_tenant_repository.hpp"
#include "ores.workflow.core/repository/step_claim_repository.hpp"
#include "ores.workflow.core/repository/workflow_instance_repository.hpp"
#include "ores.workflow.core/repository/workflow_step_repository.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include "ores.workflow.core/service/workflow_engine.hpp"
#include "test_suite.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <memory>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <thread>
#include <utility>
#include <vector>

// The engine paths a shell script cannot reach. A script can only start a run
// and watch it, so a start the engine refuses, a completion delivered twice, a
// recovery pass, and a run that belongs to a tenant other than the service's
// own have no configuration that covers them. Here the handlers are called
// directly, with the real store and the real bus either side of them.
//
// The engine is wired the way ores.workflow.service wires it, with one
// difference: the run lives in the test tenant, so a case writes rows nobody
// else reads. The state ids come from the system tenant, where dq seeds them,
// and they carry no foreign key to a machine, so the two halves do not have to
// agree on a tenant.
//
// There are two arrangements, picked per case by the fixture. Most cases run
// the engine in the tenant the run belongs to. The cross-tenant cases run it in
// the system tenant, which is what a deployed service holds, so the run and the
// engine's own context are in different tenants and every read crosses the
// boundary.

namespace {

using namespace ores::logging;

// Both subjects are test-local: nothing in the product subscribes to them, so
// a command the engine publishes here cannot reach a service.
const std::string step_subject("test.workflow.engine.step");
const std::string compensation_subject("test.workflow.engine.compensate");

// Where the query handler's answer lands in the case that calls it directly.
const std::string reply_subject("test.workflow.step-result.reply");

/**
 * @brief Which tenant the engine holds.
 *
 * A deployed service holds the system tenant and drives runs that belong to
 * whoever asked for it; a case that is not about the boundary keeps the engine
 * in the run's own tenant so the two cannot be confused.
 */
enum class engine_tenant { run, service, workflow_service };

using ores::nats::service::client;
using ores::workflow::messaging::start_workflow_message;
using ores::workflow::messaging::step_completed_event;
using ores::workflow::messaging::step_outcome;
using ores::workflow::repository::workflow_instance_repository;
using ores::workflow::repository::workflow_step_repository;
using ores::workflow::service::failure_policy;
using ores::workflow::service::write_step_timeout;
using ores::workflow::service::fsm_state_map;
using ores::workflow::service::load_fsm_states;
using ores::workflow::service::workflow_definition;
using ores::workflow::service::workflow_engine;
using ores::workflow::service::workflow_registry;
using ores::workflow::service::workflow_step_def;
using ores::workflow::service::workflow_step_results;


/**
 * @brief The engine over a test tenant, with the bus and store either side.
 */
struct fixture {
    ores::testing::scoped_database_helper h;
    client nats{ores::testing::make_nats_options()};
    std::shared_ptr<workflow_registry> registry = std::make_shared<workflow_registry>();
    std::shared_ptr<workflow_engine> engine;
    fsm_state_map instance_states;
    fsm_state_map step_states;

    /**
     * @param where Which tenant the engine holds. engine_tenant::service is
     * the arrangement a deployed service runs with: the engine holds the system
     * tenant while the run belongs to whoever asked for it.
     */
    explicit fixture(engine_tenant where = engine_tenant::run) {
        nats.connect();
        // The engine dispatches step commands, and compensation commands when a
        // run rolls back, to a stream. One has to cover both subjects these
        // cases use, exactly as the service ensures at start; without it the
        // publish times out and the engine refuses to dispatch.
        nats.make_admin().ensure_stream(
            nats.make_stream_name("workflow_test"),
            nats.covering_subjects({step_subject, compensation_subject}));
        // The machine's states are dq's seed data, in the system tenant. The
        // run's rows are this case's own, in the test tenant.
        const auto engine_context = [&] {
            switch (where) {
                case engine_tenant::run:
                    return h.context();
                case engine_tenant::service:
                    return service_context();
                case engine_tenant::workflow_service:
                    return as_workflow_service();
            }
            throw std::logic_error("unknown engine tenant");
        }();
        // The states are read through the engine's own context for the service
        // user, which proves it may read dq's state machines, and through the
        // read-write role for every other arrangement.
        const auto states_context =
            where == engine_tenant::workflow_service ? engine_context : service_context();
        instance_states = load_fsm_states(states_context, "workflow_instance");
        step_states = load_fsm_states(states_context, "workflow_step");
        engine = std::make_shared<workflow_engine>(nats,
                                                   engine_context,
                                                   registry,
                                                   instance_states,
                                                   step_states,
                                                   // No key in a test process, which the
                                                   // engine documents as "attribute
                                                   // every record to the service
                                                   // account".
                                                   std::nullopt);
    }

    /** @brief The tenant a run started here belongs to. */
    std::string tenant() {
        return h.context().tenant_id().to_string();
    }

    /**
     * @brief The context the deployed service runs with: the system tenant.
     *
     * A read through it sees every tenant's rows, which is what lets a case
     * tell "the engine wrote this run somewhere" from "the engine can find it
     * again".
     */
    ores::database::context service_context() {
        return ores::database::service::tenant_context::with_system_tenant(h.context());
    }

    /**
     * @brief The context the deployed workflow service runs in: its own
     * database user, in the system tenant, through the fixture the deployment
     * keeps beside that role.
     *
     * The other contexts here sign in under the read-write role, which may do
     * anything, so they cannot say whether the engine's own user holds every
     * right the engine uses.
     */
    ores::database::context as_workflow_service() {
        return h.as_service("ORES_WORKFLOW_SERVICE_DB_USER",
                            ores::database::service::tenant_context::system_tenant_id);
    }

    /** @brief The tenant the service itself runs in: the system tenant. */
    std::string service_tenant_id() {
        return service_context().tenant_id().to_string();
    }

    /**
     * @brief Register a chain of bare steps, each one after the one before it.
     *
     * The order is declared rather than implied by position: a chain whose
     * steps read nothing may run them all at once, so a test that means one
     * step after another has to say so. Use @ref register_chain when the point
     * of the case is which steps read which.
     */
    void register_steps(const std::string& type,
                        const std::vector<std::string>& names,
                        failure_policy on_failure = failure_policy::compensate,
                        std::chrono::seconds timeout = write_step_timeout,
                        std::set<std::string> optional = {}) {
        workflow_definition def;
        def.type_name = type;
        def.description = "engine fixture";
        def.on_failure = on_failure;
        def.build_steps = [names, timeout, optional](
                              const std::string& request, const std::string&, const std::string&) {
            std::vector<workflow_step_def> steps;
            steps.reserve(names.size());
            for (const auto& name : names) {
                workflow_step_def s;
                s.name = name;
                s.description = name;
                s.command_subject = step_subject;
                s.timeout = timeout;
                s.essential = !optional.contains(name);
                s.compensation_subject = compensation_subject;
                if (!steps.empty())
                    s.consumes = {steps.back().name};
                s.build_command = [request](const std::string&, const workflow_step_results&) {
                    return request;
                };
                s.build_compensation =
                    [](const std::string&, const std::string&, const std::string& failure) {
                        return R"({"failure":")" + failure + R"("})";
                    };
                steps.push_back(std::move(s));
            }
            return steps;
        };
        registry->register_definition(std::move(def));
    }

    /**
     * @brief Register a definition whose steps declare the steps they read.
     *
     * register_steps builds a chain of bare steps, which is what most of these
     * tests want. This one exists so a test can state a chain that reads a step
     * it does not contain, or one that comes after it, and watch the engine
     * refuse it.
     */
    void
    register_chain(const std::string& type,
                   const std::vector<std::pair<std::string, std::vector<std::string>>>& steps) {
        workflow_definition def;
        def.type_name = type;
        def.description = "engine fixture";
        def.on_failure = failure_policy::compensate;
        def.build_steps =
            [steps](const std::string& request, const std::string&, const std::string&) {
                std::vector<workflow_step_def> built;
                built.reserve(steps.size());
                for (const auto& [name, consumes] : steps) {
                    workflow_step_def s;
                    s.name = name;
                    s.description = name;
                    s.command_subject = step_subject;
                    s.timeout = write_step_timeout;
                    s.compensation_subject = compensation_subject;
                    s.consumes = consumes;
                    s.build_command = [request](const std::string&, const workflow_step_results&) {
                        return request;
                    };
                    s.build_compensation =
                        [](const std::string& command, const std::string&, const std::string&) {
                            return command;
                        };
                    built.push_back(std::move(s));
                }
                return built;
            };
        registry->register_definition(std::move(def));
    }
};

/**
 * @brief Answers nothing: the tests call the engine directly, with no server
 *        behind the delivery to answer.
 */
class unanswered_settler final : public ores::nats::delivery_settler {
public:
    void ack() noexcept override {}
    void nak() noexcept override {}
    void nak_after(std::chrono::milliseconds) noexcept override {}
    void term() noexcept override {}
    void in_progress() noexcept override {}
};

template <typename T>
ores::nats::delivery as_delivery(const T& payload) {
    ores::nats::message msg;
    msg.data = ores::nats::default_wire_codec().encode(payload);
    return {std::move(msg), std::make_unique<unanswered_settler>()};
}

start_workflow_message
start_for(const std::string& type, const std::string& tenant, const std::string& instance_id) {
    start_workflow_message req;
    req.type = type;
    req.tenant_id = tenant;
    req.request_json = R"({"steps":[]})";
    req.instance_id = instance_id;
    return req;
}

step_completed_event completion_for(const std::string& instance_id,
                                    const std::string& step_id,
                                    step_outcome outcome,
                                    const std::string& error = "") {
    step_completed_event event;
    event.workflow_instance_id = instance_id;
    event.step_id = step_id;
    event.outcome = outcome;
    event.error_message = error;
    return event;
}

/**
 * @brief The commands on @p sub that belong to @p instance_id.
 *
 * Cases share a tenant, so a recovery pass re-dispatches whatever another case
 * left in progress. Counting the subject would count those too, and the count
 * would depend on the order the cases ran in.
 */
std::vector<ores::nats::message> commands_for(ores::nats::service::buffered_subscription& sub,
                                              const std::string& instance_id) {
    const std::string header(ores::workflow::messaging::instance_id_header);
    std::vector<ores::nats::message> mine;
    for (const auto& msg : sub.snapshot()) {
        const auto it = msg.headers.find(header);
        if (it != msg.headers.end() && it->second == instance_id)
            mine.push_back(msg);
    }
    return mine;
}

/**
 * @brief Polls until @p instance_id has @p wanted commands, or time runs out.
 *
 * The engine's publish is asynchronous, so a case that assumed it had already
 * arrived would be asserting the timing rather than the dispatch.
 */
/// The recovery pass re-dispatches every in-progress instance the database
/// holds, and the database is shared: the other test binaries ctest runs
/// beside this one start their own workflows in their own tenants, and the
/// engine reads them all. A subscription that only wants its own instance's
/// commands therefore still needs room for the others -- a ten-message buffer
/// drops the test's own command once the deployment is busy, which is how this
/// case flapped on a loaded runner while passing on a quiet one.
constexpr std::size_t step_command_buffer = 512;

/// The same breadth makes a pass slower than a quiet machine's, so the wait is
/// a ceiling on a loaded runner rather than an expectation.
constexpr auto recovery_wait = std::chrono::seconds(20);

std::vector<ores::nats::message> wait_for_instance(ores::nats::service::buffered_subscription& sub,
                                                   const std::string& instance_id,
                                                   std::size_t wanted,
                                                   std::chrono::milliseconds timeout) {
    const auto deadline = std::chrono::steady_clock::now() + timeout;
    auto mine = commands_for(sub, instance_id);
    while (mine.size() < wanted && std::chrono::steady_clock::now() < deadline) {
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
        mine = commands_for(sub, instance_id);
    }
    return mine;
}

/**
 * @brief Polls for the reply that arrives after @p from messages, or gives up.
 *
 * A handler answers by publishing to the request's reply subject, so a case
 * that calls one directly reads its answer back off the bus.
 */
template <typename Response>
std::optional<Response> await_reply(ores::nats::service::buffered_subscription& sub,
                                    std::size_t from,
                                    std::chrono::milliseconds timeout) {
    const auto deadline = std::chrono::steady_clock::now() + timeout;
    while (std::chrono::steady_clock::now() < deadline) {
        const auto all = sub.snapshot();
        if (all.size() > from) {
            const auto decoded = ores::nats::default_wire_codec().decode<Response>(all.back().data);
            if (decoded)
                return *decoded;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
    }
    return std::nullopt;
}

/**
 * @brief A request a caller in @p tenant signs, with @p roles as its grants.
 *
 * The handlers build their context from the bearer token, so a test that
 * drives one directly signs the token the way the gateway would.
 */
ores::nats::message signed_request(const std::string& secret,
                                   const std::string& tenant,
                                   const std::vector<std::string>& roles) {
    ores::security::jwt::jwt_claims claims;
    claims.subject = boost::uuids::to_string(boost::uuids::random_generator()());
    claims.username = "workflow_handler_test";
    claims.tenant_id = tenant;
    claims.roles = roles;
    claims.issued_at = std::chrono::system_clock::now();
    claims.expires_at = claims.issued_at + std::chrono::hours(1);
    const auto token =
        ores::security::jwt::jwt_authenticator::create_hs256(secret).create_token(claims);
    REQUIRE(token.has_value());
    ores::nats::message msg;
    msg.headers[std::string(ores::nats::headers::authorization)] =
        std::string(ores::nats::headers::bearer_prefix) + *token;
    msg.reply_subject = reply_subject;
    return msg;
}

const std::string handler_secret = "workflow-handler-test-secret";

} // namespace

TEST_CASE("workflow_engine starts nothing for a type it does not know", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_known_workflow", {"one"});
    const auto refused_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_no_such_workflow", f.tenant(), refused_id)));

    // An unregistered type is a refusal, not a run: no instance, and no step
    // command for a service to answer.
    workflow_instance_repository instances;
    CHECK(instances.read_latest(f.h.context(), refused_id).empty());
    CHECK(wait_for_instance(commands, refused_id, 1, std::chrono::milliseconds(300)).empty());

    // The control is the same call, harness and tenant with only the type
    // changed, so the two assertions above are about the refusal and not about
    // a start that could not have worked either way.
    const auto accepted_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(
        as_delivery(start_for("test_known_workflow", f.tenant(), accepted_id)));
    CHECK(instances.read_latest(f.h.context(), accepted_id).size() == 1);
    CHECK(wait_for_instance(commands, accepted_id, 1, std::chrono::seconds(5)).size() == 1);
    ORES_LOG_SEV(lg, debug) << "Unregistered type created nothing.";
}

TEST_CASE("workflow_engine refuses a chain that reads a step it does not contain",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // "two" reads "nowhere", which no earlier step of this chain produces. That
    // is a mistake in the definition and not a state of the run, so the engine
    // must refuse it before it publishes anything: the alternative is a run
    // that discovers the typo after it has done work it then has to roll back.
    f.register_chain("test_unknown_input_workflow", {{"one", {}}, {"two", {"nowhere"}}});
    // "two" reads a step that comes after it, which is the same mistake spelled
    // so that the name does exist in the chain.
    f.register_chain("test_forward_input_workflow", {{"one", {"two"}}, {"two", {}}});
    f.register_steps("test_well_formed_workflow", {"one"});

    const auto unknown_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto forward_id = boost::uuids::to_string(boost::uuids::random_generator()());
    auto commands = f.nats.subscribe_buffered(step_subject, 10);

    f.engine->on_start_workflow(
        as_delivery(start_for("test_unknown_input_workflow", f.tenant(), unknown_id)));
    f.engine->on_start_workflow(
        as_delivery(start_for("test_forward_input_workflow", f.tenant(), forward_id)));

    workflow_instance_repository instances;
    CHECK(instances.read_latest(f.h.context(), unknown_id).empty());
    CHECK(instances.read_latest(f.h.context(), forward_id).empty());
    CHECK(wait_for_instance(commands, unknown_id, 1, std::chrono::milliseconds(300)).empty());
    CHECK(wait_for_instance(commands, forward_id, 1, std::chrono::milliseconds(300)).empty());

    // The control is the same call, harness and tenant with only the
    // declarations changed, so the refusals above are about the declarations
    // and not about a start that could not have worked either way.
    const auto accepted_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(
        as_delivery(start_for("test_well_formed_workflow", f.tenant(), accepted_id)));
    CHECK(instances.read_latest(f.h.context(), accepted_id).size() == 1);
    CHECK(wait_for_instance(commands, accepted_id, 1, std::chrono::seconds(5)).size() == 1);
    ORES_LOG_SEV(lg, debug) << "A chain that cannot deliver its inputs created nothing.";
}

TEST_CASE("workflow_engine starts nothing for a definition with no steps",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_empty_workflow", {});
    f.register_steps("test_one_step_workflow", {"one"});
    const auto empty_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_empty_workflow", f.tenant(), empty_id)));

    // The definition is registered, so the type resolves; it simply declares
    // no work. An instance with no steps could never advance, so the engine
    // must not leave one behind for a caller to wait on.
    workflow_instance_repository instances;
    CHECK(instances.read_latest(f.h.context(), empty_id).empty());
    CHECK(wait_for_instance(commands, empty_id, 1, std::chrono::milliseconds(300)).empty());

    // Same fixture, same tenant, one step declared instead of none.
    const auto accepted_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(
        as_delivery(start_for("test_one_step_workflow", f.tenant(), accepted_id)));
    CHECK(instances.read_latest(f.h.context(), accepted_id).size() == 1);
    CHECK(wait_for_instance(commands, accepted_id, 1, std::chrono::seconds(5)).size() == 1);
    ORES_LOG_SEV(lg, debug) << "Empty definition created nothing.";
}

TEST_CASE("workflow_engine stores the target a start names", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_targeted_workflow", {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto target = boost::uuids::random_generator()();

    auto req = start_for("test_targeted_workflow", f.tenant(), instance_id);
    req.target_kind = "tenant";
    req.target_id = boost::uuids::to_string(target);
    f.engine->on_start_workflow(as_delivery(req));

    // The target is what the run acts on, so a reader finds the run by it
    // without parsing the payload.
    workflow_instance_repository instances;
    const auto rows = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().target_kind == "tenant");
    CHECK(rows.front().target_id == target);

    // A start that names no target stores none.
    const auto untargeted_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(
        as_delivery(start_for("test_targeted_workflow", f.tenant(), untargeted_id)));
    const auto untargeted = instances.read_latest(f.h.context(), untargeted_id);
    REQUIRE(untargeted.size() == 1);
    CHECK(untargeted.front().target_kind.empty());
    CHECK(untargeted.front().target_id == boost::uuids::uuid{});
    ORES_LOG_SEV(lg, debug) << "Target stored as named.";
}

TEST_CASE("a tenant is live while it is active and not once it is gone", "[engine][integration]") {
    fixture f;
    ores::workflow::repository::live_tenant_repository tenants;

    CHECK(tenants.is_live(f.h.context(), boost::lexical_cast<boost::uuids::uuid>(f.tenant())));
    CHECK_FALSE(tenants.is_live(f.h.context(), boost::uuids::random_generator()()));
}

TEST_CASE("workflow_engine drops a start whose tenant is no longer active",
          "[engine][integration]") {
    fixture f;
    f.register_steps("test_stale_tenant_workflow", {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto gone = boost::uuids::to_string(boost::uuids::random_generator()());

    f.engine->on_start_workflow(
        as_delivery(start_for("test_stale_tenant_workflow", gone, instance_id)));

    const auto system_ctx =
        ores::database::service::tenant_context::with_system_tenant(f.h.context());
    CHECK(workflow_instance_repository{}.read_latest(system_ctx, instance_id).empty());
}

TEST_CASE("workflow_engine refuses a start that names half a target", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_half_target_workflow", {"one"});
    workflow_instance_repository instances;

    // A run stored without the target it was given cannot be found by what it
    // acts on, so each half on its own, and an id that is not one, is refused.
    auto kind_only = start_for("test_half_target_workflow",
                               f.tenant(),
                               boost::uuids::to_string(boost::uuids::random_generator()()));
    kind_only.target_kind = "tenant";

    auto id_only = start_for("test_half_target_workflow",
                             f.tenant(),
                             boost::uuids::to_string(boost::uuids::random_generator()()));
    id_only.target_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto bad_id = start_for("test_half_target_workflow",
                            f.tenant(),
                            boost::uuids::to_string(boost::uuids::random_generator()()));
    bad_id.target_kind = "tenant";
    bad_id.target_id = "not-a-uuid";

    for (const auto& req : {kind_only, id_only, bad_id}) {
        f.engine->on_start_workflow(as_delivery(req));
        CHECK(instances.read_latest(f.h.context(), req.instance_id).empty());
    }

    // The control is the same start with both halves, so the refusals above are
    // about the half target and not about a start that could not have worked:
    // an engine that does nothing passes the checks above and fails this one.
    auto whole = start_for("test_half_target_workflow",
                           f.tenant(),
                           boost::uuids::to_string(boost::uuids::random_generator()()));
    whole.target_kind = "tenant";
    whole.target_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(as_delivery(whole));
    CHECK(instances.read_latest(f.h.context(), whole.instance_id).size() == 1);
    ORES_LOG_SEV(lg, debug) << "Half targets refused.";
}

TEST_CASE("workflow_engine advances once when a step completes twice", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_two_step_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_two_step_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    const auto first_step_id = boost::uuids::to_string(rows.front().id);

    // Step one completes, which dispatches step two.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    // The same completion arrives again, as a redelivery would. With two steps
    // declared, a second advance would end the run rather than repeat a step,
    // so the instance's state is what tells the two apart.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));

    workflow_instance_repository instances;
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("in_progress"));

    // Two step rows, not three: the duplicate must not have dispatched again.
    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    CHECK(rows.size() == 2);
    CHECK(wait_for_instance(commands, instance_id, 3, std::chrono::milliseconds(300)).size() == 2);
    ORES_LOG_SEV(lg, debug) << "Duplicate completion advanced nothing.";
}

TEST_CASE("workflow_engine recovery re-dispatches the step that was in progress",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_recovery_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, step_command_buffer);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_recovery_workflow", f.tenant(), instance_id)));
    const auto first = wait_for_instance(commands, instance_id, 1, recovery_wait);
    REQUIRE(first.size() == 1);
    const auto step_id =
        first.front().headers.at(std::string(ores::workflow::messaging::step_id_header));

    // Nothing has answered, which is the state a service restart leaves
    // behind: the instance is in progress and its first step is in progress.
    f.engine->recover_in_progress();

    const auto after = wait_for_instance(commands, instance_id, 2, recovery_wait);
    REQUIRE(after.size() == 2);

    // The re-dispatch carries the same step id, because that is the
    // idempotency key a service deduplicates on: a recovery that minted a new
    // id would ask for the work twice.
    const auto redispatched =
        after.back().headers.at(std::string(ores::workflow::messaging::step_id_header));
    CHECK(redispatched == step_id);

    workflow_step_repository steps;
    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    CHECK(rows.size() == 1);
    ORES_LOG_SEV(lg, debug) << "Recovery re-dispatched step " << step_id;
}

TEST_CASE("a definition that declares stop keeps its completed steps on a failure",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_stop_policy_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_stop_policy_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);

    // Step one answers a result, so the run holds work a rollback would undo.
    auto done = completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::completed);
    done.result_json = R"({"kept":"yes"})";
    f.engine->on_step_completed(as_delivery(done));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    const auto second_step_id = boost::uuids::to_string(rows.back().id);

    f.engine->on_step_completed(as_delivery(
        completion_for(instance_id, second_step_id, step_outcome::failed, "two broke")));

    // The run stops where it is: failed, with the error standing against it.
    auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("failed"));
    CHECK(instance.front().error == "two broke");

    // The failed step keeps its error, and the completed step keeps its result.
    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.front().state_id == f.step_states.require("completed"));
    CHECK(rows.front().response_json == R"({"kept": "yes"})");
    CHECK(rows.back().state_id == f.step_states.require("failed"));
    CHECK(rows.back().error == "two broke");

    // A stop is not a rollback: nothing else was dispatched, which is what
    // tells this policy from the default.
    CHECK(wait_for_instance(commands, instance_id, 3, std::chrono::milliseconds(300)).size() == 2);
    ORES_LOG_SEV(lg, debug) << "Stop policy left the run on its failed step.";
}

TEST_CASE("a retry re-dispatches the failed step under its own identity", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_retry_workflow", {"one", "two", "three"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    auto done = completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::completed);
    done.result_json = R"({"kept":"yes"})";
    f.engine->on_step_completed(as_delivery(done));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    const auto failed_step_id = boost::uuids::to_string(rows.back().id);
    f.engine->on_step_completed(as_delivery(
        completion_for(instance_id, failed_step_id, step_outcome::failed, "two broke")));

    auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    REQUIRE(instance.front().state_id == f.instance_states.require("failed"));

    // The retry names no step, so the step that failed is the one.
    const auto outcome = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    CHECK(outcome.resumed);
    CHECK(outcome.step_index == 1);
    CHECK(outcome.step_name == "two");

    // The command goes out again under the step's own id: that identity is the
    // idempotency key the service deduplicates on, so a retry that minted a
    // new one would ask for the work twice.
    const auto after = wait_for_instance(commands, instance_id, 3, std::chrono::seconds(5));
    REQUIRE(after.size() == 3);
    CHECK(after.back().headers.at(std::string(ores::workflow::messaging::step_id_header)) ==
          failed_step_id);

    // The stream deduplicates on the message id, so the retry goes out as a new
    // attempt under a key of its own; under the failed attempt's key the stream
    // would drop it inside its duplicate window and nothing would claim it.
    const std::string msg_id(ores::nats::headers::nats_msg_id);
    CHECK(after.back().headers.at(msg_id) != after[1].headers.at(msg_id));

    // The run is running again with no error of its own, and the failure that
    // stood against the step is gone: the retry re-runs it.
    instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("in_progress"));
    CHECK(instance.front().error.empty());

    // The completed step is untouched, result and all, and only one command
    // was published: a retry resumes, it does not repeat the run.
    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.front().state_id == f.step_states.require("completed"));
    CHECK(rows.front().response_json == R"({"kept": "yes"})");
    CHECK(rows.back().state_id == f.step_states.require("in_progress"));
    CHECK(rows.back().error.empty());
    CHECK(wait_for_instance(commands, instance_id, 4, std::chrono::milliseconds(300)).size() == 3);

    /*
     * The resumed step is watched, as a freshly dispatched one is. Its clock
     * was restamped by the retry, so a budget that has already passed for the
     * failed attempt does not fail the new one: nothing happens until the
     * resumed attempt itself outlives its deadline.
     */
    CHECK(f.engine->expire_overdue_steps() == 0);

    // The clock the retry restamped is the one the sweep reads, so winding that
    // back is what makes the resumed attempt overdue.
    {
        auto resumed = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
        REQUIRE(!resumed.empty());
        REQUIRE(resumed.back().command_published_at.has_value());
        auto step = resumed.back();
        step.command_published_at = *step.command_published_at - std::chrono::seconds{120};
        steps.write(f.h.context(), step);
    }
    CHECK(f.engine->expire_overdue_steps() == 1);

    ORES_LOG_SEV(lg, debug) << "Retry re-dispatched step " << failed_step_id;
}

TEST_CASE("a retry refuses a run that has not stopped", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_retry_refusal_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_refusal_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // Running, not stopped: there is no failed step to resume.
    const auto refused = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    CHECK_FALSE(refused.resumed);
    CHECK(refused.reason.find("has not stopped") != std::string::npos);

    // And a run that never started is not the caller's to resume either.
    const auto unknown =
        f.engine->retry_instance(boost::uuids::random_generator{}(), "", f.h.context().tenant_id());
    CHECK_FALSE(unknown.resumed);
    CHECK(unknown.reason == "Workflow instance not found.");
    ORES_LOG_SEV(lg, debug) << "Retry refused runs that had not stopped.";
}

TEST_CASE("a retry refuses a step the run does not hold", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_retry_name_workflow", {"one", "two", "three"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_name_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "one broke")));

    // The run stopped at step one, and no step of its chain is named three.
    const auto refused = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "three", f.h.context().tenant_id());
    CHECK_FALSE(refused.resumed);
    CHECK(refused.reason.find("'three'") != std::string::npos);
    ORES_LOG_SEV(lg, debug) << "Retry refused a step the run does not hold.";
}

TEST_CASE("a retry refuses a stopped run that has no failed step", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_retry_no_failed_step_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_no_failed_step_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // A run can rest in failed with no failed step: a stop that left every
    // step complete. The state is written here rather than provoked, because
    // the engine has no product path to it, and what the case pins is the
    // answer a person sees.
    workflow_step_repository steps;
    workflow_instance_repository instances;
    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    const auto instances_before = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instances_before.size() == 1);

    auto stopped = instances_before.front();
    stopped.state_id = f.instance_states.require("failed");
    stopped.error = "The run stopped without failing a step.";
    instances.write(f.h.context(), stopped);

    auto finished = rows.front();
    finished.state_id = f.step_states.require("completed");
    steps.write(f.h.context(), finished);

    const auto refused = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    CHECK_FALSE(refused.resumed);
    CHECK(refused.reason == "The run holds no failed step to resume from.");
    ORES_LOG_SEV(lg, debug) << "Retry refused a stopped run with no failed step.";
}

TEST_CASE("a retry is confined to the caller's own tenant", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    // The engine holds the system tenant, as the deployed service does, while
    // the run belongs to the test tenant.
    fixture f(engine_tenant::service);
    f.register_steps("test_retry_tenant_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto run_tenant = f.tenant();
    REQUIRE(run_tenant != f.service_tenant_id());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_tenant_workflow", run_tenant, instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    const auto rows = steps.read_latest_by_workflow_id(f.service_context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "one broke")));

    // A caller in another tenant is told the run does not exist, not that it
    // exists and is not theirs: the answer must not disclose the run.
    const auto stranger = ores::utility::uuid::tenant_id::from_string(
                              boost::uuids::to_string(boost::uuids::random_generator{}()))
                              .value();
    const auto refused =
        f.engine->retry_instance(boost::uuids::string_generator{}(instance_id), "", stranger);
    CHECK_FALSE(refused.resumed);
    CHECK(refused.reason == "Workflow instance not found.");

    // A retry that reads, mutates and re-dispatches nothing is what the
    // refusal above must leave behind, so the run's own tenant can still
    // resume it.
    const auto accepted = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    CHECK(accepted.resumed);
    CHECK(accepted.step_index == 0);
    ORES_LOG_SEV(lg, debug) << "Retry confined to the caller's tenant.";
}

TEST_CASE("the workflow service user starts and advances a three step apply run",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    // The book apply workflow's shape: recheck, apply, tell, one after another,
    // stopping on a failure. The steps use test subjects so a service running
    // on the same bus cannot answer them.
    fixture f(engine_tenant::workflow_service);
    f.register_steps(
        "test_apply_shaped_workflow", {"recheck", "apply", "tell"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto run_tenant = f.tenant();
    REQUIRE(run_tenant != f.service_tenant_id());

    auto commands = f.nats.subscribe_buffered(step_subject, 1000);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_apply_shaped_workflow", run_tenant, instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // The engine wrote these rows as the workflow service user. They are read
    // back through the read-write role, which is only the check.
    workflow_step_repository steps;
    workflow_instance_repository instances;
    const auto service_ctx = f.service_context();

    for (std::size_t done = 1; done <= 3; ++done) {
        const auto rows = steps.read_latest_by_workflow_id(service_ctx, instance_id, 0, 100);
        REQUIRE(rows.size() == done);
        f.engine->on_step_completed(as_delivery(completion_for(
            instance_id, boost::uuids::to_string(rows.back().id), step_outcome::completed)));
        if (done < 3)
            REQUIRE(wait_for_instance(commands, instance_id, done + 1, std::chrono::seconds(5))
                        .size() == done + 1);
    }

    const auto instance = instances.read_latest(service_ctx, instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("completed"));
    ORES_LOG_SEV(lg, debug) << "The workflow service user ran a run to the end.";
}

TEST_CASE("the workflow service user stops a run on a failure and resumes it",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f(engine_tenant::workflow_service);
    f.register_steps(
        "test_apply_shaped_retry_workflow", {"recheck", "apply", "tell"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 1000);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_apply_shaped_retry_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    const auto service_ctx = f.service_context();
    const auto rows = steps.read_latest_by_workflow_id(service_ctx, instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "down")));

    const auto stopped = instances.read_latest(service_ctx, instance_id);
    REQUIRE(stopped.size() == 1);
    CHECK(stopped.front().state_id == f.instance_states.require("failed"));

    // The inbox's scheduled retry asks from the system tenant.
    const auto resumed = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.service_context().tenant_id());
    CHECK(resumed.resumed);
    CHECK(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);
    ORES_LOG_SEV(lg, debug) << "The workflow service user stopped and resumed a run.";
}

TEST_CASE("a start that names a run the engine holds changes nothing", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_repeated_start_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_repeated_start_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // The scheduled retry of an apply starts the same run on every pass.
    f.engine->on_start_workflow(
        as_delivery(start_for("test_repeated_start_workflow", f.tenant(), instance_id)));
    CHECK(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(1)).size() == 1);

    workflow_step_repository steps;
    CHECK(steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100).size() == 1);
    ORES_LOG_SEV(lg, debug) << "A repeated start dispatched nothing and stored nothing.";
}

TEST_CASE("a retry from the system tenant reaches a run of any tenant", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f(engine_tenant::service);
    f.register_steps("test_retry_system_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto run_tenant = f.tenant();
    REQUIRE(run_tenant != f.service_tenant_id());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_system_workflow", run_tenant, instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    const auto rows = steps.read_latest_by_workflow_id(f.service_context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "one broke")));

    // The scheduled retry of a stopped apply runs as a service in the system
    // tenant and resumes the run of whichever tenant asked for it.
    const auto resumed = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.service_context().tenant_id());
    CHECK(resumed.resumed);
    CHECK(resumed.step_index == 0);
    ORES_LOG_SEV(lg, debug) << "A system tenant caller resumed another tenant's run.";
}

TEST_CASE("a definition that declares compensate still rolls its work back",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // The default, stated: the fixture's steps carry a compensation subject.
    f.register_steps("test_compensate_policy_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    auto compensation = f.nats.subscribe_buffered(compensation_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_compensate_policy_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.back().id), step_outcome::failed, "two broke")));

    // The rollback is the default policy's answer: the run compensates and the
    // completed step's compensation goes out.
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("compensating"));
    CHECK(wait_for_instance(compensation, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // The compensation reads why the run is rolling back, which is the error of
    // the step that failed and not a text fixed by the step it undoes.
    std::string compensation_command;
    for (const auto& s : steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100))
        if (s.step_index < 0)
            compensation_command = s.command_json;
    CHECK(compensation_command == R"({"failure":"two broke"})");
    ORES_LOG_SEV(lg, debug) << "Default policy still compensates.";
}

TEST_CASE("a rollback settles the forward steps it abandoned", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // Three steps the graph is free to start together, so one can fail while
    // the others are still running. A linear chain cannot say this.
    f.register_chain("test_settled_after_rollback_workflow",
                     {{"one", {}}, {"two", {}}, {"three", {}}});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, step_command_buffer);
    auto compensation = f.nats.subscribe_buffered(compensation_subject, step_command_buffer);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_settled_after_rollback_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 3, std::chrono::seconds(5)).size() == 3);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    const auto id_at = [&](int index) {
        for (const auto& s : steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 1000))
            if (s.step_index == index)
                return boost::uuids::to_string(s.id);
        return std::string{};
    };
    const auto state_at = [&](int index) {
        for (const auto& s : steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 1000))
            if (s.step_index == index)
                return s.state_id;
        return boost::uuids::uuid{};
    };
    REQUIRE(!id_at(0).empty());
    REQUIRE(!id_at(2).empty());

    // One step answers, one fails, and the third is still running when the run
    // decides to roll back.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, id_at(0), step_outcome::completed)));
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, id_at(1), step_outcome::failed, "two broke")));

    // The rollback runs to its end, which is where a compensated run is read.
    REQUIRE(wait_for_instance(compensation, instance_id, 1, std::chrono::seconds(5)).size() == 1);
    std::string compensation_id;
    for (const auto& s : steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 1000))
        if (s.step_index < 0)
            compensation_id = boost::uuids::to_string(s.id);
    REQUIRE(!compensation_id.empty());
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, compensation_id, step_outcome::completed)));

    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("compensated"));

    // The run has finished, so no step of it is still running: the step that
    // answered keeps its result, the one that failed keeps its own failure, and
    // the one the rollback abandoned is settled rather than left in flight.
    CHECK(state_at(0) == f.step_states.require("completed"));
    CHECK(state_at(1) == f.step_states.require("failed"));
    CHECK(state_at(2) == f.step_states.require("failed"));
    for (const auto& s : steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 1000))
        CHECK(s.state_id != f.step_states.require("in_progress"));
    ORES_LOG_SEV(lg, debug) << "A compensated run has no step left running.";
}

TEST_CASE("workflow_engine drives a run that belongs to another tenant", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f(engine_tenant::service);
    f.register_steps("test_cross_tenant_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto run_tenant = f.tenant();
    // Without this the case would assert nothing: if the test tenant were the
    // system tenant, the engine and the run would share a tenant and every
    // boundary below would be imaginary.
    REQUIRE(run_tenant != f.service_tenant_id());

    auto commands = f.nats.subscribe_buffered(step_subject, 1000);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_cross_tenant_workflow", run_tenant, instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // The engine holds the system tenant, so the rows it wrote belong to the
    // run's tenant. Reading them back through the engine's own context is what
    // every later step of the run depends on: the published marker, the step
    // progress and the completion.
    const auto service_ctx = f.service_context();
    workflow_instance_repository instances;
    workflow_step_repository steps;

    auto instance_rows = instances.read_latest(service_ctx, instance_id);
    REQUIRE(instance_rows.size() == 1);
    CHECK(instance_rows.front().tenant_id == f.h.context().tenant_id());

    auto step_rows = steps.read_latest_by_workflow_id(service_ctx, instance_id, 0, 100);
    REQUIRE(step_rows.size() == 1);

    // A start is done only once the instance, its first step and the step's
    // published marker are all written.
    CHECK(step_rows.front().command_published_at.has_value());

    const auto first_step_id = boost::uuids::to_string(step_rows.front().id);
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    instance_rows = instances.read_latest(service_ctx, instance_id);
    REQUIRE(instance_rows.size() == 1);
    CHECK(instance_rows.front().state_id == f.instance_states.require("in_progress"));

    step_rows = steps.read_latest_by_workflow_id(service_ctx, instance_id, 0, 100);
    REQUIRE(step_rows.size() == 2);
    CHECK(step_rows.back().state_id == f.step_states.require("in_progress"));

    // The second step is the last, so completing it ends the run.
    const auto second_step_id = boost::uuids::to_string(step_rows.back().id);
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, second_step_id, step_outcome::completed)));

    instance_rows = instances.read_latest(service_ctx, instance_id);
    REQUIRE(instance_rows.size() == 1);
    CHECK(instance_rows.front().state_id == f.instance_states.require("completed"));

    // Two steps, two commands: running to the end must not mean running twice.
    CHECK(wait_for_instance(commands, instance_id, 3, std::chrono::milliseconds(300)).size() == 2);
    ORES_LOG_SEV(lg, debug) << "Cross-tenant run completed.";
}

TEST_CASE("workflow_engine recovery finds a run in another tenant", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f(engine_tenant::service);
    f.register_steps("test_cross_tenant_recovery_workflow", {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    REQUIRE(f.tenant() != f.service_tenant_id());

    // A recovery pass re-dispatches every in-progress step it can see, and the
    // buffer drops the oldest message once it is full, so it has to hold the
    // whole pass rather than the few messages this case is about.
    auto commands = f.nats.subscribe_buffered(step_subject, 1000);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_cross_tenant_recovery_workflow", f.tenant(), instance_id)));
    const auto first = wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5));
    REQUIRE(first.size() == 1);
    const auto step_id =
        first.front().headers.at(std::string(ores::workflow::messaging::step_id_header));

    // Nothing answered the first dispatch, which is the state a service restart
    // leaves behind: the run is in progress and its step is in progress.
    f.engine->recover_in_progress();

    const auto after = wait_for_instance(commands, instance_id, 2, std::chrono::seconds(10));
    REQUIRE(after.size() == 2);

    // The re-dispatch carries the same step id, the idempotency key a service
    // deduplicates on, so the pass re-asked for the same work rather than
    // starting a second one.
    const auto redispatched =
        after.back().headers.at(std::string(ores::workflow::messaging::step_id_header));
    CHECK(redispatched == step_id);

    // The run the pass found is the other tenant's row, read here through the
    // engine's own context.
    workflow_instance_repository instances;
    const auto rows = instances.read_latest(f.service_context(), instance_id);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().tenant_id == f.h.context().tenant_id());
    ORES_LOG_SEV(lg, debug) << "Recovery re-dispatched " << step_id << " in another tenant.";
}

TEST_CASE("workflow_query_handler answers for the tenant a request names",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    using ores::workflow::messaging::get_step_result_request;
    using ores::workflow::messaging::get_step_result_response;
    using ores::workflow::messaging::workflow_query_handler;

    fixture f(engine_tenant::service);
    f.register_steps("test_step_result_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_step_result_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    // Complete the first step, so the run has a terminal step result to find.
    workflow_step_repository steps;
    const auto first = steps.read_latest_by_workflow_id(f.service_context(), instance_id, 0, 100);
    REQUIRE(first.size() == 1);
    const auto step_id = boost::uuids::to_string(first.front().id);
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, step_id, step_outcome::completed)));

    // The handler holds the service's own context, which reaches every tenant's
    // steps. What confines the answer is the tenant the request names, and this
    // case is the one that holds it to that. The handler never reads the
    // verifier on this path, so an unconfigured one is enough to build it.
    auto handler = std::make_shared<workflow_query_handler>(
        f.nats,
        f.service_context(),
        ores::security::jwt::jwt_authenticator::create_hs256(""),
        f.instance_states,
        f.step_states,
        f.registry);

    auto replies = f.nats.subscribe_buffered(reply_subject, 10);
    const auto ask = [&](const std::string& tenant) {
        get_step_result_request req;
        req.step_id = step_id;
        req.tenant_id = tenant;
        const auto before = replies.size();
        ores::nats::message msg;
        msg.data = ores::nats::default_wire_codec().encode(req);
        msg.reply_subject = reply_subject;
        handler->get_step_result(std::move(msg));
        return await_reply<get_step_result_response>(replies, before, std::chrono::seconds(5));
    };

    // The step belongs to the run's tenant, so naming that tenant finds it.
    const auto mine = ask(f.tenant());
    REQUIRE(mine.has_value());
    CHECK(mine->found);
    CHECK(mine->success);
    CHECK(mine->outcome == step_outcome::completed);

    // Naming another tenant must not disclose the step, and naming none at all
    // must not fall back to the service's own.
    const auto other = ask(f.service_tenant_id());
    REQUIRE(other.has_value());
    CHECK_FALSE(other->found);

    const auto unnamed = ask("");
    REQUIRE(unnamed.has_value());
    CHECK_FALSE(unnamed->found);
    ORES_LOG_SEV(lg, debug) << "Step result confined to the requested tenant.";
}

TEST_CASE("workflow_query_handler lists a definition that builds its steps from its request",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    using ores::workflow::messaging::list_workflow_definitions_request;
    using ores::workflow::messaging::list_workflow_definitions_response;
    using ores::workflow::messaging::workflow_query_handler;

    fixture f(engine_tenant::service);
    f.register_steps("test_listed_fixed_workflow", {"one", "two"});

    // Tenant provisioning builds one step per kind its request orders, so it
    // refuses the empty request the definitions read describes it with. One
    // such definition used to fail the whole read for every caller.
    workflow_definition request_built;
    request_built.type_name = "test_listed_request_built_workflow";
    request_built.description = "steps come from the request";
    request_built.steps_depend_on_request = true;
    request_built.build_steps = [](const std::string&,
                                   const std::string&,
                                   const std::string&) -> std::vector<workflow_step_def> {
        throw std::runtime_error("This definition cannot read an empty request.");
    };
    f.registry->register_definition(std::move(request_built));

    // A builder that throws without saying its steps come from the request is
    // a defect. It is listed with no steps and logged, and the read answers.
    workflow_definition broken;
    broken.type_name = "test_listed_broken_workflow";
    broken.description = "a builder with a defect";
    broken.build_steps = [](const std::string&,
                            const std::string&,
                            const std::string&) -> std::vector<workflow_step_def> {
        throw std::runtime_error("A defect in the builder.");
    };
    f.registry->register_definition(std::move(broken));

    auto handler = std::make_shared<workflow_query_handler>(
        f.nats,
        f.service_context(),
        ores::security::jwt::jwt_authenticator::create_hs256(""),
        f.instance_states,
        f.step_states,
        f.registry);

    auto replies = f.nats.subscribe_buffered(reply_subject, 10);
    const auto before = replies.size();
    ores::nats::message msg;
    msg.data = ores::nats::default_wire_codec().encode(list_workflow_definitions_request{});
    msg.reply_subject = reply_subject;
    handler->list_definitions(std::move(msg));
    const auto answer =
        await_reply<list_workflow_definitions_response>(replies, before, std::chrono::seconds(5));

    REQUIRE(answer.has_value());
    CHECK(answer->success);
    const auto find = [&](const std::string& type) {
        return std::ranges::find_if(answer->definitions,
                                    [&](const auto& d) { return d.type_name == type; });
    };
    const auto fixed = find("test_listed_fixed_workflow");
    REQUIRE(fixed != answer->definitions.end());
    CHECK(fixed->step_count == 2);
    const auto built = find("test_listed_request_built_workflow");
    REQUIRE(built != answer->definitions.end());
    CHECK(built->step_count == 0);
    const auto defective = find("test_listed_broken_workflow");
    REQUIRE(defective != answer->definitions.end());
    CHECK(defective->step_count == 0);
    ORES_LOG_SEV(lg, debug) << "Definitions listed: " << answer->definitions.size();
}

TEST_CASE("workflow_query_handler filters runs by type and by target", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    using ores::workflow::messaging::list_workflow_instance_summaries_request;
    using ores::workflow::messaging::list_workflow_instance_summaries_response;
    using ores::workflow::messaging::workflow_query_handler;

    fixture f;
    f.register_steps("test_filter_workflow_a", {"one"});
    f.register_steps("test_filter_workflow_b", {"one"});
    const auto first = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto second = boost::uuids::to_string(boost::uuids::random_generator()());

    // Four runs the filters must tell apart: two of type a acting on two
    // tenants, one of type b acting on a party with the first tenant's id, and
    // one of type a acting on nothing.
    const auto start =
        [&](const std::string& type, const std::string& kind, const std::string& target) {
            auto req = start_for(
                type, f.tenant(), boost::uuids::to_string(boost::uuids::random_generator()()));
            req.target_kind = kind;
            req.target_id = target;
            f.engine->on_start_workflow(as_delivery(req));
            return req.instance_id;
        };
    const auto a_first = start("test_filter_workflow_a", "tenant", first);
    const auto a_second = start("test_filter_workflow_a", "tenant", second);
    const auto b_party = start("test_filter_workflow_b", "party", first);
    const auto a_none = start("test_filter_workflow_a", "", "");

    auto handler = std::make_shared<workflow_query_handler>(
        f.nats,
        f.service_context(),
        ores::security::jwt::jwt_authenticator::create_hs256(handler_secret),
        f.instance_states,
        f.step_states,
        f.registry);

    auto replies = f.nats.subscribe_buffered(reply_subject, 10);
    const auto ask = [&](const list_workflow_instance_summaries_request& req) {
        auto msg = signed_request(handler_secret, f.tenant(), {});
        msg.data = ores::nats::default_wire_codec().encode(req);
        const auto before = replies.size();
        handler->list_instances(std::move(msg));
        const auto answer = await_reply<list_workflow_instance_summaries_response>(
            replies, before, std::chrono::seconds(5));
        REQUIRE(answer.has_value());
        REQUIRE(answer->success);
        std::vector<std::string> ids;
        for (const auto& run : answer->instances)
            ids.push_back(run.id);
        return std::make_pair(ids, answer->instances);
    };
    const auto has = [](const std::vector<std::string>& ids, const std::string& id) {
        return std::ranges::find(ids, id) != ids.end();
    };

    // Kind and identity together name one run.
    list_workflow_instance_summaries_request exact;
    exact.target_kind_filter = "tenant";
    exact.target_id_filter = first;
    const auto [exact_ids, exact_runs] = ask(exact);
    REQUIRE(exact_ids.size() == 1);
    CHECK(exact_ids.front() == a_first);
    CHECK(exact_runs.front().target_kind == "tenant");
    CHECK(exact_runs.front().target_id == first);

    // The identity alone matches across kinds; a run with no target matches none.
    list_workflow_instance_summaries_request by_id;
    by_id.target_id_filter = first;
    const auto [id_ids, id_runs] = ask(by_id);
    CHECK(id_ids.size() == 2);
    CHECK(has(id_ids, a_first));
    CHECK(has(id_ids, b_party));

    // The type alone keeps its own runs, targeted or not, and no other type's.
    list_workflow_instance_summaries_request by_type;
    by_type.type_filter = "test_filter_workflow_a";
    const auto [type_ids, type_runs] = ask(by_type);
    CHECK(has(type_ids, a_first));
    CHECK(has(type_ids, a_second));
    CHECK(has(type_ids, a_none));
    CHECK_FALSE(has(type_ids, b_party));
    ORES_LOG_SEV(lg, debug) << "Filters checked over " << type_runs.size() << " run(s).";
}

TEST_CASE("a listed run says when it last did anything", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    using ores::workflow::messaging::list_workflow_instance_summaries_request;
    using ores::workflow::messaging::list_workflow_instance_summaries_response;
    using ores::workflow::messaging::workflow_query_handler;

    fixture f;
    f.register_steps("test_activity_workflow", {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    // The list handler reads as the system tenant, so it sees every tenant's
    // rows and the type name alone would match the runs earlier cases of this
    // name left behind. The target is new per run, so it names this one run.
    const auto target = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, step_command_buffer);
    auto start = start_for("test_activity_workflow", f.tenant(), instance_id);
    start.target_kind = "tenant";
    start.target_id = target;
    f.engine->on_start_workflow(as_delivery(start));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    auto handler = std::make_shared<workflow_query_handler>(
        f.nats,
        f.service_context(),
        ores::security::jwt::jwt_authenticator::create_hs256(handler_secret),
        f.instance_states,
        f.step_states,
        f.registry);

    auto replies = f.nats.subscribe_buffered(reply_subject, 10);
    const auto ask = [&]() {
        list_workflow_instance_summaries_request req;
        req.target_kind_filter = "tenant";
        req.target_id_filter = target;
        auto msg = signed_request(handler_secret, f.tenant(), {});
        msg.data = ores::nats::default_wire_codec().encode(req);
        const auto before = replies.size();
        handler->list_instances(std::move(msg));
        const auto answer = await_reply<list_workflow_instance_summaries_response>(
            replies, before, std::chrono::seconds(5));
        REQUIRE(answer.has_value());
        REQUIRE(answer->success);
        REQUIRE(answer->instances.size() == 1);
        return answer->instances.front();
    };

    // A run that is still open has no completion, so its activity is the only
    // thing that says whether anything is driving it: that is the timestamp a
    // reader polls to tell a live run from an abandoned one.
    const auto running = ask();
    CHECK_FALSE(running.completed_at.has_value());
    REQUIRE(running.last_event_at.has_value());
    CHECK_FALSE(running.last_event_at->empty());

    // The run finishes, and the list carries both: the completion for a reader
    // that asks whether it finished, and the activity for the one that asks
    // when it was last touched.
    workflow_step_repository steps;
    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 1000);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::completed)));

    const auto finished = ask();
    REQUIRE(finished.completed_at.has_value());
    REQUIRE(finished.last_event_at.has_value());
    CHECK_FALSE(finished.last_event_at->empty());
    ORES_LOG_SEV(lg, debug) << "A listed run carries its activity and its completion.";
}

TEST_CASE("workflow_handler retries a run only for a permitted caller in its tenant",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    using ores::workflow::messaging::retry_workflow_instance_request;
    using ores::workflow::messaging::retry_workflow_instance_response;
    using ores::workflow::messaging::workflow_handler;

    fixture f;
    f.register_steps("test_handler_retry_workflow", {"one"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_handler_retry_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "broke")));

    auto handler = std::make_shared<workflow_handler>(
        f.nats,
        f.service_context(),
        ores::security::jwt::jwt_authenticator::create_hs256(handler_secret),
        f.engine);

    auto replies = f.nats.subscribe_buffered(reply_subject, 10);
    const auto send = [&](const std::string& tenant,
                          const std::vector<std::string>& roles,
                          const std::string& id) {
        auto msg = signed_request(handler_secret, tenant, roles);
        retry_workflow_instance_request req;
        req.workflow_instance_id = id;
        msg.data = ores::nats::default_wire_codec().encode(req);
        const auto before = replies.size();
        handler->retry_instance(std::move(msg));
        const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(5);
        while (replies.size() <= before && std::chrono::steady_clock::now() < deadline)
            std::this_thread::sleep_for(std::chrono::milliseconds(20));
        REQUIRE(replies.size() > before);
        return replies.snapshot().back();
    };
    const auto decode = [](const ores::nats::message& reply) {
        const auto answer =
            ores::nats::default_wire_codec().decode<retry_workflow_instance_response>(reply.data);
        REQUIRE(answer);
        return *answer;
    };

    // A caller whose grants name other permissions is refused before anything.
    const auto forbidden = send(f.tenant(), {"iam::accounts:read"}, instance_id);
    CHECK(forbidden.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");

    // An identifier that is not one is answered, not thrown.
    const auto malformed = decode(send(f.tenant(), {"workflow::*"}, "not-a-uuid"));
    CHECK_FALSE(malformed.success);
    CHECK(malformed.message == "Invalid workflow_instance_id.");

    // Another tenant cannot resume this tenant's run.
    const auto elsewhere = decode(send(
        boost::uuids::to_string(boost::uuids::random_generator{}()), {"workflow::*"}, instance_id));
    CHECK_FALSE(elsewhere.success);

    // The run's own tenant, with the grant, resumes it from the failed step.
    const auto resumed = decode(send(f.tenant(), {"workflow::*"}, instance_id));
    CHECK(resumed.success);
    CHECK(resumed.step_name == "one");
    CHECK(resumed.step_index == 0);
    ORES_LOG_SEV(lg, debug) << "Retry refused twice, then resumed.";
}

TEST_CASE("workflow repositories list one tenant's runs for a tenant and all for the service",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f(engine_tenant::service);
    f.register_steps("test_list_scope_workflow", {"one"});

    // Two runs: one in the test tenant, one in the tenant the service itself
    // holds. The second is what tells the two read scopes apart, because only a
    // system-tenant session can see it.
    const auto run_tenant = f.tenant();
    const auto service_tenant = f.service_tenant_id();
    REQUIRE(run_tenant != service_tenant);
    const auto run_in_tenant = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto run_in_service = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 1000);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_list_scope_workflow", run_tenant, run_in_tenant)));
    f.engine->on_start_workflow(
        as_delivery(start_for("test_list_scope_workflow", service_tenant, run_in_service)));
    REQUIRE(wait_for_instance(commands, run_in_tenant, 1, std::chrono::seconds(5)).size() == 1);
    REQUIRE(wait_for_instance(commands, run_in_service, 1, std::chrono::seconds(5)).size() == 1);

    const auto has = [](const std::vector<ores::workflow::domain::workflow_instance>& rows,
                        const std::string& id) {
        return std::ranges::any_of(
            rows, [&](const auto& row) { return boost::uuids::to_string(row.id) == id; });
    };

    workflow_instance_repository instances;

    // The service's own context is the platform-wide view: the generic list and
    // count that the generated service exposes reach every tenant's runs. This
    // is the widening the shared read scope buys, and it is what the engine
    // needs; nothing else in the component depends on the older, narrower view.
    const auto all = instances.read_latest(f.service_context(), 0, 1000);
    CHECK(has(all, run_in_tenant));
    CHECK(has(all, run_in_service));

    // A tenant's own context still reaches its runs and only its runs. The
    // workflow tables' policy is own-tenant-or-system-*session*, so a tenant
    // never inherits the service's rows the way a shared reference table's
    // rows would be inherited, and a list cannot show a run twice.
    const auto own = instances.read_latest(f.h.context(), 0, 1000);
    CHECK(has(own, run_in_tenant));
    CHECK_FALSE(has(own, run_in_service));

    // The count follows the list, so the wider view is not list-only.
    CHECK(instances.get_total_instance_count(f.service_context()) >
          instances.get_total_instance_count(f.h.context()));
    ORES_LOG_SEV(lg, debug) << "List and count follow the reading tenant.";
}

/**
 * @brief Winds a step's dispatch back so its deadline has passed.
 *
 * The rule is about elapsed time, so a case moves the elapsed time rather than
 * sleeping through it: the alternative is a case that takes a minute to assert
 * a rule about a minute.
 */
void backdate_dispatch(const ores::database::context& ctx,
                       workflow_step_repository& steps,
                       const std::string& instance_id,
                       std::chrono::seconds by) {
    const auto rows = steps.read_latest_by_workflow_id(ctx, instance_id, 0, 100);
    REQUIRE(!rows.empty());
    auto step = rows.front();
    REQUIRE(step.command_published_at.has_value());
    step.command_published_at = *step.command_published_at - by;
    steps.write(ctx, step);
}

TEST_CASE("workflow_engine stops a run whose step outlives its deadline", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // The definition would roll a failure back. A deadline stops regardless,
    // because a step that went silent is a step whose work is unknown.
    f.register_steps(
        "test_deadline_workflow", {"one"}, failure_policy::compensate, std::chrono::seconds{60});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_deadline_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(120));

    CHECK(f.engine->expire_overdue_steps() == 1);

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().state_id == f.step_states.require("failed"));
    // The reason names what never answered and for how long, so a person reads
    // a cause rather than a step that looks like it is still running.
    CHECK(rows.front().error.find("did not answer within 1m") != std::string::npos);
    CHECK(rows.front().error.find(step_subject) != std::string::npos);

    workflow_instance_repository instances;
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("failed"));
    CHECK(instance.front().error.find("did not answer within") != std::string::npos);

    // A second pass finds nothing: the step it failed is no longer running, so
    // a pass that ran twice cannot fail the same step twice.
    CHECK(f.engine->expire_overdue_steps() == 0);
    ORES_LOG_SEV(lg, debug) << "An overdue step stopped its run.";
}

TEST_CASE("a step that is not essential and fails ends with warnings and the run goes on",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_optional_failure_workflow",
                     {"one", "two"},
                     failure_policy::stop,
                     write_step_timeout,
                     {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_optional_failure_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.front().id), step_outcome::failed, "one broke")));

    // The run did not stop: the next step was dispatched.
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);
    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.front().state_id == f.step_states.require("completed_with_warnings"));
    CHECK(rows.front().error.empty());
    CHECK(rows.front().step_log_json.find("one broke") != std::string::npos);

    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(rows.back().id), step_outcome::completed)));
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("completed"));
    ORES_LOG_SEV(lg, debug) << "A failed optional step left the run going.";
}

TEST_CASE("an overdue step that is not essential ends with warnings and the run goes on",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_optional_deadline_workflow",
                     {"one", "two"},
                     failure_policy::compensate,
                     std::chrono::seconds{60},
                     {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_optional_deadline_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(120));
    CHECK(f.engine->expire_overdue_steps() == 1);

    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);
    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.front().state_id == f.step_states.require("completed_with_warnings"));
    CHECK(rows.front().step_log_json.find("did not answer within 1m") != std::string::npos);

    workflow_instance_repository instances;
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id != f.instance_states.require("failed"));
    ORES_LOG_SEV(lg, debug) << "An overdue optional step left the run going.";
}

TEST_CASE("a step of a completed run that ended with warnings runs again as a new attempt",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_rerun_warned_workflow",
                     {"one", "two"},
                     failure_policy::stop,
                     write_step_timeout,
                     {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_rerun_warned_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    workflow_instance_repository instances;
    const auto step_named = [&](const std::string& name) {
        const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
        const auto it = std::ranges::find(rows, name, &ores::workflow::domain::workflow_step::name);
        REQUIRE(it != rows.end());
        return *it;
    };

    const auto one_id = boost::uuids::to_string(step_named("one").id);
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, one_id, step_outcome::failed, "one broke")));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);
    f.engine->on_step_completed(as_delivery(completion_for(
        instance_id, boost::uuids::to_string(step_named("two").id), step_outcome::completed)));
    REQUIRE(instances.read_latest(f.h.context(), instance_id).front().state_id ==
            f.instance_states.require("completed"));
    const auto first_key = step_named("one").idempotency_key;

    const auto outcome = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "one", f.h.context().tenant_id());
    REQUIRE(outcome.resumed);
    CHECK(outcome.step_name == "one");
    REQUIRE(wait_for_instance(commands, instance_id, 3, std::chrono::seconds(5)).size() == 3);

    auto one = step_named("one");
    CHECK(one.state_id == f.step_states.require("in_progress"));
    CHECK(boost::uuids::to_string(one.id) == one_id);
    CHECK(one.idempotency_key != first_key);
    CHECK(one.step_log_json.find("one broke") == std::string::npos);
    CHECK(instances.read_latest(f.h.context(), instance_id).front().state_id ==
          f.instance_states.require("in_progress"));

    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, one_id, step_outcome::completed)));
    one = step_named("one");
    CHECK(one.state_id == f.step_states.require("completed"));
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("completed"));
    CHECK(instance.front().completed_at.has_value());
    ORES_LOG_SEV(lg, debug) << "The warned step ran again and the run completed again.";
}

TEST_CASE("a completed run refuses to run again a step that did not end with warnings or is "
          "essential",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_rerun_refusal_workflow",
                     {"one", "two", "three"},
                     failure_policy::stop,
                     write_step_timeout,
                     {"one"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_rerun_refusal_workflow", f.tenant(), instance_id)));

    workflow_step_repository steps;
    const auto answer = [&](std::size_t dispatched, step_outcome result) {
        REQUIRE(
            wait_for_instance(commands, instance_id, dispatched, std::chrono::seconds(5)).size() ==
            dispatched);
        auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
        std::ranges::sort(rows, {}, &ores::workflow::domain::workflow_step::step_index);
        f.engine->on_step_completed(as_delivery(
            completion_for(instance_id, boost::uuids::to_string(rows.back().id), result)));
    };
    // One is not essential and completes cleanly, two is essential and warns
    // by itself, three completes cleanly.
    answer(1, step_outcome::completed);
    answer(2, step_outcome::completed_with_warnings);
    answer(3, step_outcome::completed);

    const auto id = boost::uuids::string_generator{}(instance_id);
    const auto tenant = f.h.context().tenant_id();
    const auto unnamed = f.engine->retry_instance(id, "", tenant);
    CHECK_FALSE(unnamed.resumed);
    CHECK(unnamed.reason.find("name the step") != std::string::npos);

    const auto clean = f.engine->retry_instance(id, "one", tenant);
    CHECK_FALSE(clean.resumed);
    CHECK(clean.reason.find("did not end with warnings") != std::string::npos);

    const auto essential = f.engine->retry_instance(id, "two", tenant);
    CHECK_FALSE(essential.resumed);
    CHECK(essential.reason.find("is essential") != std::string::npos);

    const auto unknown = f.engine->retry_instance(id, "four", tenant);
    CHECK_FALSE(unknown.resumed);
    CHECK(unknown.reason.find("no step named") != std::string::npos);
    ORES_LOG_SEV(lg, debug) << "A completed run refused every step it may not run again.";
}

TEST_CASE("workflow_engine leaves a queued step alone", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    /*
     * A step whose service is busy is still waiting in a queue, not silent. Its
     * command has not reached a worker -- nothing claims it until one takes it
     * -- so the time it spends there measures the service's load rather than
     * the step, and failing it would fail healthy work.
     */
    fixture f;
    f.register_steps(
        "test_queued_workflow", {"one"}, failure_policy::compensate, std::chrono::seconds{60});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_queued_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(120));

    // The service that owes the answer is reporting, so the command is in its
    // queue rather than lost, and no worker has claimed the step.
    f.engine->note_service_seen("ores.test.service", std::chrono::system_clock::now());

    CHECK(f.engine->expire_overdue_steps() == 0);

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().state_id == f.step_states.require("in_progress"));
}

TEST_CASE("workflow_engine stops a step no worker ever claimed", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    /*
     * Waiting for a queue has to end. A service that is alive and reporting,
     * with nothing bound to the command's stream, would otherwise hold the step
     * for ever and leave the run in progress with no error at all. The cap is a
     * multiple of the budget, and the reason says plainly that nobody took it.
     */
    fixture f(engine_tenant::service);
    f.register_steps(
        "test_unclaimed_workflow", {"one"}, failure_policy::compensate, std::chrono::seconds{60});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_unclaimed_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(700));
    f.engine->note_service_seen("ores.test.service", std::chrono::system_clock::now());

    CHECK(f.engine->expire_overdue_steps() == 1);

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().state_id == f.step_states.require("failed"));
    CHECK(rows.front().error.find("No worker ever claimed it") != std::string::npos);
}

TEST_CASE("workflow_engine gives a claimed step its whole budget", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    /*
     * The clock belongs to the step from the moment a worker takes it. A step
     * that waited two minutes in a queue and is then claimed has not been
     * silent for two minutes -- nobody was running it -- so the deadline must
     * not fail it on the strength of the wait alone.
     */
    // The engine holds the system tenant, as the deployed service does, and the
    // claim is granted to a worker in that same tenant. The claim row belongs to
    // the service's tenant, so an engine in the run's tenant could not see it.
    fixture f(engine_tenant::service);
    f.register_steps(
        "test_claimed_workflow", {"one"}, failure_policy::compensate, std::chrono::seconds{60});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_claimed_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    const auto before = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(before.size() == 1);

    // The command has been waiting for two minutes, and only now does a worker
    // take it.
    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(120));
    ores::workflow::repository::step_claim_repository claims;
    REQUIRE(claims
                .claim(ores::database::service::tenant_context::with_system_tenant(f.h.context()),
                       before.front().id,
                       boost::lexical_cast<boost::uuids::uuid>(f.tenant()),
                       "ores.test.service",
                       std::chrono::seconds{120})
                .has_value());
    f.engine->note_service_seen("ores.test.service", std::chrono::system_clock::now());

    CHECK(f.engine->expire_overdue_steps() == 0);

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().state_id == f.step_states.require("in_progress"));
}

TEST_CASE("workflow_engine keeps a failure when the step answers later", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps(
        "test_late_answer_workflow", {"one"}, failure_policy::stop, std::chrono::seconds{60});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_late_answer_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    workflow_step_repository steps;
    const auto first = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(first.size() == 1);
    const auto step_id = boost::uuids::to_string(first.front().id);

    backdate_dispatch(f.h.context(), steps, instance_id, std::chrono::seconds(120));
    REQUIRE(f.engine->expire_overdue_steps() == 1);

    // The service was slow rather than gone, and finishes after the engine has
    // given up on it. The work it did is real, and the run still says failed:
    // the record is the one a person was already shown, and a late report does
    // not un-say it. The retry that follows is what advances the run.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, step_id, step_outcome::completed)));

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    CHECK(rows.front().state_id == f.step_states.require("failed"));

    workflow_instance_repository instances;
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("failed"));

    // One retry recovers the run, and it recovers it under the step's own
    // identity: that id is the idempotency key the service deduplicates on, so
    // the service that already did the work replays its outcome instead of
    // doing it twice.
    const auto outcome = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    CHECK(outcome.resumed);

    const auto after = wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5));
    REQUIRE(after.size() == 2);
    CHECK(after.back().headers.at(std::string(ores::workflow::messaging::step_id_header)) ==
          step_id);

    const auto retried = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(retried.size() == 1);
    CHECK(retried.front().state_id == f.step_states.require("in_progress"));
    CHECK(retried.front().error.empty());
    ORES_LOG_SEV(lg, debug) << "A late answer left the failure standing, and a retry resumed it.";
}

TEST_CASE("workflow_engine starts nothing for a definition whose step states no deadline",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // Zero is what a definition that forgot to say leaves behind.
    f.register_steps(
        "test_undeadlined_workflow", {"one"}, failure_policy::stop, std::chrono::seconds{0});
    f.register_steps("test_deadlined_workflow", {"one"});
    const auto refused_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_undeadlined_workflow", f.tenant(), refused_id)));

    // A step with no deadline is a command the engine would wait on for ever,
    // so the run is refused rather than left for a person to wait on.
    workflow_instance_repository instances;
    CHECK(instances.read_latest(f.h.context(), refused_id).empty());
    CHECK(wait_for_instance(commands, refused_id, 1, std::chrono::milliseconds(300)).empty());

    // The control is the same fixture and the same call with one number
    // changed, so the assertion above is about the deadline.
    const auto accepted_id = boost::uuids::to_string(boost::uuids::random_generator()());
    f.engine->on_start_workflow(
        as_delivery(start_for("test_deadlined_workflow", f.tenant(), accepted_id)));
    CHECK(instances.read_latest(f.h.context(), accepted_id).size() == 1);
    CHECK(wait_for_instance(commands, accepted_id, 1, std::chrono::seconds(5)).size() == 1);
    ORES_LOG_SEV(lg, debug) << "A definition with no deadline started nothing.";
}

TEST_CASE("a consumer of two producers waits for both while the producers run together",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    // Two steps that read nothing are ready together, and the step that reads
    // both runs only once both have answered. That is the fan-in the gathering
    // redesign needs, and the reason one completion no longer dispatches one
    // step.
    f.register_chain("test_fan_in_workflow",
                     {{"book_a", {}}, {"book_b", {}}, {"combine", {"book_a", "book_b"}}});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_fan_in_workflow", f.tenant(), instance_id)));

    workflow_step_repository steps;
    const auto at_start = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    const auto named = [](const auto& rows, const std::string& name) {
        return std::ranges::any_of(rows, [&](const auto& r) { return r.name == name; });
    };

    // Both producers are dispatched by the one start, and the consumer is not.
    REQUIRE(at_start.size() == 2);
    CHECK(named(at_start, "book_a"));
    CHECK(named(at_start, "book_b"));
    CHECK_FALSE(named(at_start, "combine"));

    const auto id_of = [&](const std::string& name) {
        for (const auto& r : at_start)
            if (r.name == name)
                return boost::uuids::to_string(r.id);
        return std::string{};
    };

    // The first producer answers and the consumer still may not run, because it
    // reads the step that has not answered.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, id_of("book_a"), step_outcome::completed)));
    const auto after_one = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(after_one.size() == 2);
    CHECK_FALSE(named(after_one, "combine"));

    // The second answers, and now the consumer runs.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, id_of("book_b"), step_outcome::completed)));
    const auto after_both = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(after_both.size() == 3);
    REQUIRE(named(after_both, "combine"));

    // Completing the consumer ends the run, because every step has answered.
    for (const auto& r : after_both)
        if (r.name == "combine")
            f.engine->on_step_completed(as_delivery(completion_for(
                instance_id, boost::uuids::to_string(r.id), step_outcome::completed)));

    workflow_instance_repository instances;
    const auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("completed"));
    CHECK(wait_for_instance(commands, instance_id, 3, std::chrono::seconds(5)).size() == 3);
    ORES_LOG_SEV(lg, debug) << "A consumer of two producers waited for both.";
}

TEST_CASE("a finished run carries the times it ran and was last touched", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_stamped_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    workflow_instance_repository instances;
    workflow_step_repository steps;

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_stamped_workflow", f.tenant(), instance_id)));
    const auto dispatched = wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5));
    REQUIRE(dispatched.size() == 1);

    // A run that has just started has been acted on, which is what a reader
    // watching for silence reads: the start is the first event of the run, not
    // a state a run sits in with no time against it.
    const auto started = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(started.size() == 1);
    REQUIRE(started.front().last_event_at.has_value());
    CHECK_FALSE(started.front().completed_at.has_value());
    const auto started_at = *started.front().last_event_at;

    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    REQUIRE(rows.front().started_at.has_value());
    const auto first_step_id = boost::uuids::to_string(rows.front().id);

    // Step one answers, which dispatches step two.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    const auto* const second = [&]() -> const ores::workflow::domain::workflow_step* {
        for (const auto& r : rows)
            if (r.name == "two")
                return &r;
        return nullptr;
    }();
    REQUIRE(second != nullptr);
    const auto second_step_id = boost::uuids::to_string(second->id);

    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, second_step_id, step_outcome::completed)));

    const auto finished = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(finished.size() == 1);
    CHECK(finished.front().state_id == f.instance_states.require("completed"));

    // The completion the poll was missing.
    REQUIRE(finished.front().completed_at.has_value());
    const auto completed_at = *finished.front().completed_at;
    // Not strict: a fast case can finish inside the microsecond it started in,
    // and both times are kept to the microsecond.
    CHECK(completed_at >= started_at);
    REQUIRE(finished.front().last_event_at.has_value());
    CHECK(*finished.front().last_event_at >= completed_at);

    // A poll on the completion terminates for a run that finished. This is the
    // query a shell polls with -- the list request's id filter -- and it found
    // nothing at all before the engine wrote the column.
    const ores::workflow::messaging::workflow_instances_filter mine{
        .id_one_of =
            std::vector<boost::uuids::uuid>{boost::uuids::string_generator{}(instance_id)}};
    const auto page = instances.read_latest(
        f.h.context(), 0, 1000, ores::utility::domain::order{}, mine, std::nullopt);
    const auto* const polled = [&]() -> const ores::workflow::domain::workflow_instance* {
        for (const auto& i : page)
            if (boost::uuids::to_string(i.id) == instance_id)
                return &i;
        return nullptr;
    }();
    REQUIRE(polled != nullptr);
    REQUIRE(polled->completed_at.has_value());
    CHECK(*polled->completed_at == completed_at);

    // Every step the run took says when it started and when it stopped, and
    // both fall inside the run that took them. The start is read against the
    // run's activity time as it stood when the step went out, so a step that
    // began before the run said it was touched fails here.
    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    for (const auto& r : rows) {
        CHECK(r.state_id == f.step_states.require("completed"));
        REQUIRE(r.started_at.has_value());
        REQUIRE(r.completed_at.has_value());
        CHECK(*r.started_at >= started_at);
        CHECK(*r.completed_at <= completed_at);
    }

    // The completion is when the run finished, not when its row was last
    // written: a redelivery of the last answer must not move it on.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, second_step_id, step_outcome::completed)));
    const auto after_duplicate = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(after_duplicate.size() == 1);
    REQUIRE(after_duplicate.front().completed_at.has_value());
    CHECK(*after_duplicate.front().completed_at == completed_at);

    ORES_LOG_SEV(lg, debug) << "A finished run carried " << rows.size() << " stamped steps.";
}

TEST_CASE("a live run's activity time moves on while it runs", "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_activity_workflow", {"one", "two"});
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    workflow_instance_repository instances;
    workflow_step_repository steps;

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_activity_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    const auto at_start = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(at_start.size() == 1);
    REQUIRE(at_start.front().last_event_at.has_value());

    const auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    const auto first_step_id = boost::uuids::to_string(rows.front().id);

    // The step answers, the engine dispatches the next one, and the run's
    // activity moves on with it. A reader watching for silence reads that as
    // work: a run that had stopped being touched would keep the older time.
    std::this_thread::sleep_for(std::chrono::milliseconds(1100));
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    const auto now = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(now.size() == 1);
    REQUIRE(now.front().last_event_at.has_value());
    CHECK(*now.front().last_event_at > *at_start.front().last_event_at);

    // The run is still live, so nothing has stamped it as finished.
    CHECK(now.front().state_id == f.instance_states.require("in_progress"));
    CHECK_FALSE(now.front().completed_at.has_value());

    ORES_LOG_SEV(lg, debug) << "Activity moved from the start to the second dispatch.";
}

TEST_CASE("a retry takes the failure's completion time off the step it resumes",
          "[engine][integration]") {
    auto lg(make_logger(test_suite));

    fixture f;
    f.register_steps("test_retry_stamp_workflow", {"one", "two"}, failure_policy::stop);
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());

    workflow_instance_repository instances;
    workflow_step_repository steps;

    auto commands = f.nats.subscribe_buffered(step_subject, 10);
    f.engine->on_start_workflow(
        as_delivery(start_for("test_retry_stamp_workflow", f.tenant(), instance_id)));
    REQUIRE(wait_for_instance(commands, instance_id, 1, std::chrono::seconds(5)).size() == 1);

    auto rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 1);
    const auto first_step_id = boost::uuids::to_string(rows.front().id);

    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, first_step_id, step_outcome::completed)));
    REQUIRE(wait_for_instance(commands, instance_id, 2, std::chrono::seconds(5)).size() == 2);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    const auto second_step_id = boost::uuids::to_string(rows.back().id);

    // The second step fails, and the declaration says stop rather than roll
    // back, so the run stops with the failure recorded.
    f.engine->on_step_completed(as_delivery(
        completion_for(instance_id, second_step_id, step_outcome::failed, "two broke")));

    auto instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    REQUIRE(instance.front().state_id == f.instance_states.require("failed"));
    REQUIRE(instance.front().completed_at.has_value());
    const auto stopped_at = *instance.front().completed_at;

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    REQUIRE(rows.back().completed_at.has_value());

    // The retry puts the step back to work, so the state it was in when it
    // stopped must go with it: a step that is running has not finished, and a
    // reader must not read the failure's time as this attempt's.
    const auto outcome = f.engine->retry_instance(
        boost::uuids::string_generator{}(instance_id), "", f.h.context().tenant_id());
    REQUIRE(outcome.resumed);
    REQUIRE(wait_for_instance(commands, instance_id, 3, std::chrono::seconds(5)).size() == 3);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.back().state_id == f.step_states.require("in_progress"));
    CHECK_FALSE(rows.back().completed_at.has_value());
    CHECK(rows.back().started_at.has_value());

    instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("in_progress"));
    CHECK_FALSE(instance.front().completed_at.has_value());

    // The second attempt answers, and now the run carries the time it actually
    // finished rather than the time it first stopped.
    f.engine->on_step_completed(
        as_delivery(completion_for(instance_id, second_step_id, step_outcome::completed)));
    instance = instances.read_latest(f.h.context(), instance_id);
    REQUIRE(instance.size() == 1);
    CHECK(instance.front().state_id == f.instance_states.require("completed"));
    REQUIRE(instance.front().completed_at.has_value());
    CHECK(*instance.front().completed_at >= stopped_at);

    rows = steps.read_latest_by_workflow_id(f.h.context(), instance_id, 0, 100);
    REQUIRE(rows.size() == 2);
    CHECK(rows.back().state_id == f.step_states.require("completed"));
    REQUIRE(rows.back().completed_at.has_value());

    ORES_LOG_SEV(lg, debug) << "The retry cleared the stopped step's completion time.";
}
