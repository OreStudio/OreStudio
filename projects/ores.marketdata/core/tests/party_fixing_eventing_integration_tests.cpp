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
 * Template: cpp_nats_integration_test.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.database/domain/context.hpp"
// A seeded parent is system-tenant reference data (its soft FK carries
// :use_system_tenant:), so its row is forced to the system tenant and
// written under a system-scoped context, and the tenant_id helpers are
// needed.
#include "ores.eventing.api/domain/entity_event_traits.hpp"
#include "ores.eventing.api/service/event_bus.hpp"
#include "ores.eventing.core/service/entity_event_publisher.hpp"
#include "ores.eventing.core/service/postgres_event_source.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/party_fixing.hpp"
#include "ores.marketdata.api/domain/party_fixing_json_io.hpp" // IWYU pragma: keep.
#include "ores.marketdata.api/eventing/party_fixing_event.hpp"
#include "ores.marketdata.api/generators/party_fixing_generator.hpp"
#include "ores.marketdata.api/messaging/party_fixing_protocol.hpp"
#include "ores.marketdata.core/repository/party_fixing_repository.hpp"
#include "ores.marketdata.core/service/party_fixing_service.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "test_suite.hpp"
// Party seeds (mandatory party_id soft FKs, direct or via a parent's own
// mandatory party_id FK): the party generator and repository are used
// regardless of the child's generator facet, hence the fully-qualified
// refdata paths.
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
// Parent-seed snippet includes (ores_inbox_approval_requests_tbl): the parent table is
// hand-authored with no modeling org, so the snippet's generator and
// repository headers are named by the org rather than derived.
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.api/generators/approval_request_generator.hpp"
#include "ores.inbox.core/repository/approval_kind_repository.hpp"
#include "ores.inbox.core/repository/approval_request_repository.hpp"
#include "ores.inbox.core/repository/approval_request_state_repository.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
// Soft-FK parent seeding (ores_dq_change_reasons_tbl): the parent may live in another
// component, so its own component names the headers. A system-tenant parent
// is read rather than generated, so it needs no generator.
#include "ores.dq.core/repository/change_reason_repository.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

// Proves the "write an entity, observe its NATS entity-changed
// notification" pattern end to end for party_fixing -- the
// production DB-write -> pg_notify -> postgres_event_source ->
// event_bus -> NATS publish chain, assembled directly here the same
// way the production event-registrar wires it.


using namespace ores::marketdata::generators;
using ores::marketdata::domain::party_fixing;
using ores::marketdata::repository::party_fixing_repository;
using ores::testing::scoped_database_helper;
using namespace ores::logging;

TEST_CASE("write_party_fixing_publishes_an_event", "[eventing][integration]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto& party_ctx = h.context();

    // 1. Wire the same DB-notify -> event_bus -> NATS-publish chain the
    // production event-registrar wires in the live service, assembled
    // directly in the test instead of via a running process.
    namespace ev = ores::eventing;
    ev::service::event_bus bus;
    ev::service::postgres_event_source event_source(party_ctx, bus);

    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());

    using event_type = ores::marketdata::messaging::party_fixing_event;
    using published_type = ev::domain::published_entity_event<event_type>;
    auto sub = bus.subscribe<published_type>([&nats](const published_type& p) {
        // One payload is addressed by three subjects, so the subject is the
        // collection's prefix and the action the event reports. The tenant
        // travels in the headers.
        ev::service::publish_entity_event(
            nats, ev::domain::event_subject<event_type>(p.event.action), p);
    });

    event_source.register_entity_event_mapping<event_type>("ores_marketdata_party_fixings");

    // 2. Subscribe as an external observer would, on the relative subject --
    // client::subscribe() prepends the subject_prefix itself. The wildcard
    // takes every action: the first write creates the row and a re-drive
    // updates it, and the chain is what is under test rather than which of
    // the three subjects carried it.
    auto observer = nats.subscribe_buffered(ev::domain::event_subject_wildcard<event_type>(), 10);

    // The listener thread issues LISTEN asynchronously on its own
    // dedicated connection. Block until it has actually done so before
    // writing -- Postgres does not queue NOTIFYs sent before a matching
    // LISTEN is registered.
    event_source.start();
    REQUIRE(event_source.wait_until_ready());

    // 3. Write -- triggers the entity's notify trigger -> pg_notify ->
    // the chain wired above -> NATS.
    auto v = generate_synthetic_party_fixing(ctx);
    v.change_reason_code = "system.test";
    {
        auto asker = ores::iam::generators::generate_synthetic_account(ctx);
        asker.account_type = "service";
        asker.change_reason_code = "system.test";
        ores::iam::repository::account_repository asker_repo;
        asker_repo.write(party_ctx, asker);

        auto request = ores::inbox::generators::generate_synthetic_approval_request(ctx);
        request.change_reason_code = "system.test";
        request.requested_by = asker.id;

        const auto system_ctx =
            party_ctx.with_tenant(ores::utility::uuid::tenant_id::system(), h.db_user());
        const auto kinds =
            ores::inbox::repository::approval_kind_repository{}.read_latest(system_ctx);
        REQUIRE_FALSE(kinds.empty());
        request.kind_code = kinds.front().code;
        const auto states =
            ores::inbox::repository::approval_request_state_repository{}.read_latest(system_ctx);
        REQUIRE_FALSE(states.empty());
        request.state_code = states.front().code;

        ores::inbox::repository::approval_request_repository request_repo;
        request_repo.write(party_ctx, request);
        v.request_id = request.id;
    }
    // Seed the active party row ores_refdata_parties_tbl references:
    // the insert trigger's existence check rejects a synthetic key that
    // matches no active row, so the parent must be written first.
    auto party_id_parent = ores::refdata::generators::generate_synthetic_party(ctx);
    // Only one root party (parent_party_id null) is allowed per tenant:
    // attach to the existing root party instead of creating a second one.
    auto party_id_existing = ores::refdata::repository::party_repository().read_latest(party_ctx);
    for (const auto& e : party_id_existing) {
        if (e.tenant_id == party_id_parent.tenant_id) {
            party_id_parent.parent_party_id = e.id;
            break;
        }
    }
    ores::refdata::repository::party_repository party_id_repo;
    party_id_repo.write(party_ctx, party_id_parent);
    v.party_id = party_id_parent.id;
    // change_reason is system-tenant reference data: reference a
    // seeded catalogue row instead of creating one, so the shared system
    // catalogue keeps exactly the rows the populate scripts put there. The
    // referencing row's insert trigger resolves the parent under the system
    // tenant.
    {
        ores::dq::repository::change_reason_repository reason_code_catalogue_repo;
        const auto reason_code_catalogue = reason_code_catalogue_repo.read_latest(
            party_ctx.with_tenant(ores::utility::uuid::tenant_id::system(), h.db_user()));
        REQUIRE_FALSE(reason_code_catalogue.empty());
        v.reason_code = reason_code_catalogue.front().code;
    }
    const auto id_str = boost::uuids::to_string(v.id);
    ORES_LOG_SEV(lg, debug) << "Party Fixing: " << v;

    party_fixing_repository repo;
    repo.write(party_ctx, v);

    // 4. Poll the observer's buffer for the notification. The chain --
    // trigger -> pg_notify -> 100ms listener poll -> event_bus -> NATS
    // round trip -- is real, no mocks. Under CI load the listener or
    // NATS connection can hiccup once (reconnect backoff 1-5s) and the
    // notification in flight is lost forever; a lost notification never
    // arrives, so re-drive the write -- a new version row re-fires the
    // notify trigger. Bounded: 4 attempts, each polling ~2.5s.
    constexpr int max_attempts = 4;
    constexpr int polls_per_attempt = 25;
    std::vector<ores::nats::message> received;
    for (int attempt = 1; attempt <= max_attempts && received.empty(); ++attempt) {
        if (attempt > 1) {
            ORES_LOG_SEV(lg, warn) << "No matching notification yet; re-driving write"
                                   << " (attempt " << attempt << " of " << max_attempts << ")";
            repo.write(party_ctx, v);
        }
        for (int i = 0; i < polls_per_attempt && received.empty(); ++i) {
            std::this_thread::sleep_for(std::chrono::milliseconds(100));
            auto snap = observer.snapshot();
            for (const auto& msg : snap) {
                auto decoded = ores::nats::default_wire_codec().decode<event_type>(msg.data);
                // The event carries the row's own key record, so the row under
                // test is recognised by comparing it with the row written.
                if (decoded && decoded->key.id == v.id)
                    received.push_back(msg);
            }
        }
    }

    event_source.stop();

    if (received.empty()) {
        // Exhausted the budget: report what the observer did see so a
        // genuinely broken chain is diagnosable, not a bare empty check.
        const auto final_snapshot = observer.snapshot();
        ORES_LOG_SEV(lg, error) << "No notification for party_fixing " << id_str << " after "
                                << max_attempts << " writes; observer received "
                                << final_snapshot.size() << " message(s) in total";
        for (const auto& msg : final_snapshot)
            ORES_LOG_SEV(lg, error) << "  unexpected message on subject '" << msg.subject << "', "
                                    << msg.data.size() << " bytes";
    }
    REQUIRE_FALSE(received.empty());
    // The envelope names the tenant that owns the row, so a relay can pass the
    // event on only to a reader of that tenant.
    REQUIRE(received.front().headers.contains(std::string(ores::nats::headers::x_tenant_id)));
    ORES_LOG_SEV(lg, info) << "Received " << received.size()
                           << " matching NATS notification(s) for party_fixing " << id_str;

    // 5. CRUD round trip on the same row: update through the
    // repository, read the version history through the service, and
    // delete. Reads and writes go through party_ctx: for party-scoped
    // entities it already carries the visible-party GUC the RLS
    // policies filter every service read by; otherwise it is the
    // plain test context. The version history grows by one per write
    // (the notify re-drive above may have written more than once), so
    // only growth is asserted, not an exact count.
    {
        // The row's party (seeded above for the mandatory party FK)
        // scopes the service reads: point the session's visible-party
        // set at it directly, the way party_fixing_write_test_party_and_scope_context
        // does for party-scoped entities.
        const auto crud_party = v.party_id;
        const auto crud_ctx =
            party_ctx.with_party(party_ctx.tenant_id(), crud_party, {crud_party}, h.db_user());
        ores::marketdata::service::party_fixing_service svc(crud_ctx);
        v.change_commentary = "updated-by-crud-round-trip";
        repo.write(crud_ctx, v);

        auto versions = svc.get_party_fixing_history(id_str);
        REQUIRE(versions.size() >= 2);
        REQUIRE(versions.front().change_commentary == "updated-by-crud-round-trip");

        svc.delete_party_fixing(v.id);
        // Delete soft-closes the active row (the instead-of delete
        // rule sets valid_to): the row disappears from latest reads,
        // and the version history keeps every version.
        REQUIRE_FALSE(svc.get_party_fixing(v.id).has_value());
        REQUIRE(svc.get_party_fixing_history(id_str).size() == versions.size());
    }
}
