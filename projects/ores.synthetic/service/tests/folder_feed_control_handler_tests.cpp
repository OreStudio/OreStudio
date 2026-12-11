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
#include "../src/feed_selection_handler.hpp"
#include "../src/folder_feed_control_handler.hpp"
#include "../src/generator_fleet.hpp"
#include "ores.analytics.quant/service/running_scheduler.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.refdata.api/domain/instrument_code.hpp"
#include "ores.refdata.api/domain/payment_frequency.hpp"
#include "ores.refdata.api/domain/tenor.hpp"
#include "ores.refdata.api/domain/tenor_convention.hpp"
#include "ores.refdata.api/domain/tenor_convention_resolution.hpp"
#include "ores.refdata.core/repository/instrument_code_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.refdata.core/repository/payment_frequency_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_resolution_repository.hpp"
#include "ores.refdata.core/repository/tenor_repository.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.synthetic.api/domain/folder.hpp"
#include "ores.synthetic.api/domain/fx_spot_generation_config.hpp"
#include "ores.synthetic.api/domain/gmm_component.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config_process_parameter_value.hpp"
#include "ores.synthetic.api/domain/ir_curve_template_entry.hpp"
#include "ores.synthetic.api/domain/market_data_generation_config.hpp"
#include "ores.synthetic.api/domain/yield_curve_process_parameter_definition.hpp"
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include "ores.synthetic.api/messaging/feed_selection_protocol.hpp"
#include "ores.synthetic.core/repository/folder_repository.hpp"
#include "ores.synthetic.core/repository/fx_spot_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/gmm_component_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_process_parameter_value_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_template_entry_repository.hpp"
#include "ores.synthetic.core/repository/market_data_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/yield_curve_process_parameter_definition_repository.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "provider_seed.hpp"
#include "test_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

// Proves the folder cascade end to end: a start_feeds_under_folder request
// over real NATS walks the seeded subtree and starts every feed kind under
// it through the factory -- fx_spot and ir_curve alike -- reporting per-kind
// counts, already-running on repeat, skipped for disabled rows, and stop
// counts. The handler resolves everything server-side from the JWT's
// tenant/party claims (RLS), so the test seeds under an isolated per-run
// tenant exactly like the provisioner's do.

namespace {

const std::string folder_feed_control_handler_test_secret("folder-cascade-test-secret");
// Test-scoped subjects: the running service subscribes to the real
// start/stop_folder subjects on the same queue group, so a request sent
// on them can be answered by the service's own verifier (a different
// secret/algorithm) instead of the test's, and the reply fails to
// decode. The handler is subject-agnostic -- it only logs the subject
// and replies on the request's reply subject -- so the whole handler
// runs against these test subjects unchanged.
const std::string
    folder_feed_control_handler_test_start_subject("ores.test.folder_feed_control.start_folder");
const std::string
    folder_feed_control_handler_test_stop_subject("ores.test.folder_feed_control.stop_folder");
const std::string test_select_start_subject("ores.test.folder_feed_control.start_selected");
const std::string test_select_stop_subject("ores.test.folder_feed_control.stop_selected");

// Mints an HS256 token the handler's verifier accepts, scoped to the test
// tenant and party with the given roles.
std::string folder_feed_control_handler_mint_token(const std::string& tenant_id,
                                                   const boost::uuids::uuid& party_id,
                                                   const std::vector<std::string>& roles) {
    auto signer = ores::security::jwt::jwt_authenticator::create_hs256(
        folder_feed_control_handler_test_secret, test_issuer, test_audience);
    auto claims = ores::security::jwt::jwt_claims::with_ttl(std::chrono::minutes(5));
    claims.subject = "folder-cascade-test";
    claims.issuer = test_issuer;
    claims.audience = test_audience;
    claims.tenant_id = tenant_id;
    claims.party_id = boost::uuids::to_string(party_id);
    claims.visible_party_ids = {boost::uuids::to_string(party_id)};
    claims.roles = roles;
    return *signer.create_token(claims);
}

struct seeded_cascade {
    boost::uuids::uuid root_folder_id;
    boost::uuids::uuid fx_enabled_id;
    boost::uuids::uuid ir_id;
    std::string fx_source;
    std::string ir_source;
};

// Seeds a root folder with one child collection holding one enabled FX
// config (with its GMM component), one disabled FX config, and one enabled
// IR curve config (with its template entry and VASICEK parameter values).
seeded_cascade seed_cascade(ores::testing::scoped_database_helper& h,
                            const boost::uuids::uuid& test_party) {
    namespace dom = ores::synthetic::domain;
    namespace repo = ores::synthetic::repository;

    h.set_party(test_party);
    auto& party_ctx = h.context();
    const auto now = std::chrono::system_clock::now();
    const auto db_user = h.db_user();
    auto uuid = boost::uuids::random_generator();

    // The tenant provisioner copies these catalogs into every new tenant
    // (tenor 1M, instrument DEPO, convention RATES_SPOT_FORWARD with its
    // 1M resolution row, payment frequency Annual). Assert the copies so a
    // provisioner change fails here by name instead of as a feed-build skip.
    namespace refdata_repo = ores::refdata::repository;
    {
        const auto tenors = refdata_repo::tenor_repository().read_latest(party_ctx);
        REQUIRE(std::any_of(
            tenors.begin(), tenors.end(), [](const auto& t) { return t.code == "1M"; }));
        const auto instruments = refdata_repo::instrument_code_repository().read_latest(party_ctx);
        REQUIRE(std::any_of(instruments.begin(), instruments.end(), [](const auto& i) {
            return i.code == "DEPO" && i.curve_role == "DEPOSIT";
        }));
        const auto conventions = refdata_repo::tenor_convention_repository().read_latest(party_ctx);
        REQUIRE(std::any_of(conventions.begin(), conventions.end(), [](const auto& c) {
            return c.code == "RATES_SPOT_FORWARD";
        }));
        const auto frequencies =
            refdata_repo::payment_frequency_repository().read_latest(party_ctx);
        REQUIRE(std::any_of(frequencies.begin(), frequencies.end(), [](const auto& f) {
            return f.code == "Annual";
        }));
        refdata_repo::tenor_convention_resolution_repository resolution_repo(party_ctx);
        const auto resolutions = resolution_repo.read_latest_by_convention("RATES_SPOT_FORWARD");
        REQUIRE(std::any_of(resolutions.begin(), resolutions.end(), [](const auto& r) {
            return r.tenor_code == "1M";
        }));
    }

    // The values insert trigger (security definer) and the handler both
    // resolve parameter_definition_id against the system tenant, so the
    // values below reference the system catalogue's ids directly.
    std::vector<dom::yield_curve_process_parameter_definition> definitions;
    {
        repo::yield_curve_process_parameter_definition_repository definition_repo;
        const auto system_ctx =
            ores::database::service::tenant_context::with_system_tenant(h.context());
        for (const auto& d : definition_repo.read_latest(system_ctx))
            if (d.process_type_code == "VASICEK")
                definitions.push_back(d);
        REQUIRE(definitions.size() == 7);
        std::set<std::string> names;
        for (const auto& d : definitions)
            names.insert(d.parameter_name);
        REQUIRE(names == std::set<std::string>({"initial_rate",
                                                "kappa",
                                                "sigma",
                                                "theta",
                                                "variance_correlation",
                                                "variance_reversion",
                                                "volatility_of_variance"}));
    }

    dom::folder root;
    root.tenant_id = h.tenant_id();
    root.id = uuid();
    root.party_id = test_party;
    root.parent_id = std::nullopt;
    root.kind = "root";
    root.name = "Cascade Test Root";
    root.modified_by = db_user;
    root.performed_by = db_user;
    root.change_reason_code = "system.test";
    root.change_commentary = "folder cascade test seed";
    root.recorded_at = now;

    dom::folder child;
    child.tenant_id = h.tenant_id();
    child.id = uuid();
    child.party_id = test_party;
    child.parent_id = root.id;
    child.kind = "collection";
    child.name = "Cascade Test Collection";
    child.modified_by = db_user;
    child.performed_by = db_user;
    child.change_reason_code = "system.test";
    child.change_commentary = "folder cascade test seed";
    child.recorded_at = now;

    repo::folder_repository().write(party_ctx, root);
    repo::folder_repository().write(party_ctx, child);

    ores::synthetic::service::tests::ensure_system_market_data_provider(h, "bloomberg");

    dom::market_data_generation_config container;
    container.tenant_id = h.tenant_id();
    container.id = uuid();
    container.party_id = test_party;
    container.provider_code = "bloomberg";
    container.enabled = true;
    container.name = "Cascade Test Container";
    container.modified_by = db_user;
    container.performed_by = db_user;
    container.change_reason_code = "system.test";
    container.change_commentary = "folder cascade test seed";
    container.recorded_at = now;
    repo::market_data_generation_config_repository().write(party_ctx, container);

    dom::fx_spot_generation_config fx_enabled;
    fx_enabled.tenant_id = h.tenant_id();
    fx_enabled.id = uuid();
    fx_enabled.party_id = test_party;
    fx_enabled.config_id = container.id;
    fx_enabled.folder_id = child.id;
    fx_enabled.base_currency_code = "EUR";
    fx_enabled.quote_currency_code = "USD";
    fx_enabled.source_name = "synthetic.cascade.test.fx.eur_usd";
    fx_enabled.oresmd_uri = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    fx_enabled.price_source = "fixed";
    fx_enabled.gmm_initial_price = 1.08;
    fx_enabled.ticks_per_hour = 12;
    fx_enabled.process_type = "geometric";
    fx_enabled.enabled = true;
    // An enabled config under an enabled container is auto-start eligible,
    // like every published FX row.
    fx_enabled.auto_start = true;
    fx_enabled.modified_by = db_user;
    fx_enabled.performed_by = db_user;
    fx_enabled.change_reason_code = "system.test";
    fx_enabled.change_commentary = "folder cascade test seed";
    fx_enabled.recorded_at = now;

    // The disabled row has the same CHECK-valid shape, so the only
    // difference is the enabled flag the cascade gates on.
    dom::fx_spot_generation_config fx_disabled = fx_enabled;
    fx_disabled.id = uuid();
    fx_disabled.base_currency_code = "GBP";
    fx_disabled.quote_currency_code = "USD";
    fx_disabled.source_name = "synthetic.cascade.test.fx.gbp_usd";
    fx_disabled.enabled = false;

    repo::fx_spot_generation_config_repository().write(party_ctx, fx_enabled);
    repo::fx_spot_generation_config_repository().write(party_ctx, fx_disabled);

    dom::gmm_component comp;
    comp.tenant_id = h.tenant_id();
    comp.id = uuid();
    comp.party_id = test_party;
    comp.fx_spot_config_id = fx_enabled.id;
    comp.component_index = 0;
    comp.mean = 0.0001;
    comp.stdev = 0.001;
    comp.weight = 1.0;
    comp.description = "cascade test component";
    comp.modified_by = db_user;
    comp.performed_by = db_user;
    comp.change_reason_code = "system.test";
    comp.change_commentary = "folder cascade test seed";
    comp.recorded_at = now;
    repo::gmm_component_repository().write(party_ctx, comp);

    dom::ir_curve_generation_config ir;
    ir.tenant_id = h.tenant_id();
    ir.id = uuid();
    ir.party_id = test_party;
    ir.config_id = container.id;
    ir.folder_id = child.id;
    ir.currency_code = "USD";
    ir.index_family = "sofr";
    ir.tenor = "";
    ir.role = "self_discounting";
    ir.process_type = "VASICEK";
    ir.ticks_per_hour = 12;
    ir.enabled = true;
    ir.auto_start = false;
    ir.price_source = "fixed";
    ir.description = "cascade test IR config";
    ir.fixed_leg_payment_frequency_code = "Annual";
    ir.source_name = "synthetic.cascade.test.ir.usd_sofr";
    ir.modified_by = db_user;
    ir.performed_by = db_user;
    ir.change_reason_code = "system.test";
    ir.change_commentary = "folder cascade test seed";
    ir.recorded_at = now;
    repo::ir_curve_generation_config_repository().write(party_ctx, ir);

    dom::ir_curve_template_entry entry;
    entry.tenant_id = h.tenant_id();
    entry.id = uuid();
    entry.party_id = test_party;
    entry.ir_curve_config_id = ir.id;
    entry.sequence_index = 0;
    entry.start_tenor_code = "SPOT";
    entry.end_tenor_code = "1M";
    entry.instrument_code = "DEPO";
    entry.modified_by = db_user;
    entry.performed_by = db_user;
    entry.change_reason_code = "system.test";
    entry.change_commentary = "folder cascade test seed";
    entry.recorded_at = now;
    repo::ir_curve_template_entry_repository().write(party_ctx, entry);

    const std::map<std::string, double> value_by_name = {{"kappa", 0.05},
                                                         {"theta", 0.03},
                                                         {"sigma", 0.01},
                                                         {"initial_rate", 0.025},
                                                         {"variance_reversion", 1.0},
                                                         {"volatility_of_variance", 0.6},
                                                         {"variance_correlation", 0.0}};
    for (const auto& d : definitions) {
        dom::ir_curve_generation_config_process_parameter_value v;
        v.tenant_id = h.tenant_id();
        v.id = uuid();
        v.config_id = ir.id;
        v.parameter_definition_id = d.id;
        v.parameter_value = value_by_name.at(d.parameter_name);
        v.modified_by = db_user;
        v.performed_by = db_user;
        v.change_reason_code = "system.test";
        v.change_commentary = "folder cascade test seed";
        v.recorded_at = now;
        repo::ir_curve_generation_config_process_parameter_value_repository().write(party_ctx, v);
    }

    return {.root_folder_id = root.id,
            .fx_enabled_id = fx_enabled.id,
            .ir_id = ir.id,
            .fx_source = fx_enabled.source_name,
            .ir_source = ir.source_name};
}

// The handler under test runs on the NATS worker thread, exactly as the
// registrar runs it in the service: one instance per inbound message, with
// the real controllers and the real database context.
struct cascade_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::nats::service::nats_client auth_nats;
    ores::analytics::quant::service::running_scheduler run;
    ores::synthetic::service::generator_fleet fleet;
    std::optional<ores::security::jwt::jwt_authenticator> verifier;
    ores::synthetic::service::feed_kind_registry registry;
    std::optional<ores::nats::service::subscription> start_sub;
    std::optional<ores::nats::service::subscription> stop_sub;
    std::optional<ores::nats::service::subscription> select_start_sub;
    std::optional<ores::nats::service::subscription> select_stop_sub;

    cascade_fixture()
        : nats(ores::testing::make_nats_options())
        , auth_nats(nats, [](bool) { return std::string(); }) {
        nats.connect();
        REQUIRE(nats.is_connected());

        verifier = ores::security::jwt::jwt_authenticator::create_hs256(
            folder_feed_control_handler_test_secret, test_issuer, test_audience);
        registry = ores::synthetic::service::make_default_feed_kind_registry();

        using ores::marketdata::messaging::start_feeds_under_folder_request;
        using ores::marketdata::messaging::stop_feeds_under_folder_request;
        start_sub = nats.queue_subscribe(
            folder_feed_control_handler_test_start_subject,
            "ores.synthetic.service",
            [this](ores::nats::message msg) {
                ores::synthetic::service::folder_feed_control_handler h(
                    nats, fleet, auth_nats, db.context(), verifier, registry, run.market_);
                h.start(std::move(msg));
            });
        stop_sub = nats.queue_subscribe(
            folder_feed_control_handler_test_stop_subject,
            "ores.synthetic.service",
            [this](ores::nats::message msg) {
                ores::synthetic::service::folder_feed_control_handler h(
                    nats, fleet, auth_nats, db.context(), verifier, registry, run.market_);
                h.stop(std::move(msg));
            });
        select_start_sub = nats.queue_subscribe(
            test_select_start_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_selection_handler h(
                    nats, fleet, auth_nats, db.context(), verifier, registry, run.market_);
                h.start(std::move(msg));
            });
        select_stop_sub = nats.queue_subscribe(
            test_select_stop_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_selection_handler h(
                    nats, fleet, auth_nats, db.context(), verifier, registry, run.market_);
                h.stop(std::move(msg));
            });
    }
};

}

using namespace ores::marketdata::messaging;

TEST_CASE("folder_cascade_starts_and_stops_both_kinds_with_per_kind_counts",
          "[folder_feed_control_handler][integration]") {
    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_cascade(f.db, test_party);
    const auto token =
        folder_feed_control_handler_mint_token(f.db.tenant_id().to_string(),
                                               test_party,
                                               {"synthetic::fx_spot_generation_configs:read",
                                                "synthetic::ir_curve_generation_configs:read",
                                                "synthetic::fx_vol_surface_feeds:read",
                                                "synthetic::swaption_vol_surface_feeds:read",
                                                "synthetic::cap_floor_vol_surface_feeds:read",
                                                "synthetic::feeds:run"});
    const auto folder = boost::uuids::to_string(seeds.root_folder_id);
    const std::string fx_kind(ores::synthetic::feed::fx_spot_feed_kind);
    const std::string ir_kind(ores::synthetic::feed::ir_curve_feed_kind);

    // First pass: the enabled FX config starts, the disabled FX row is
    // skipped, and the IR feed starts. Per-kind counts split the aggregate.
    const auto start1 =
        send_request<start_feeds_under_folder_request, start_feeds_under_folder_response>(
            f.nats,
            folder_feed_control_handler_test_start_subject,
            token,
            start_feeds_under_folder_request{.folder_id = folder});
    REQUIRE(start1.success);
    CHECK(start1.started == 2);
    CHECK(start1.already_running == 0);
    CHECK(start1.skipped == 1);
    REQUIRE(start1.by_kind.contains(fx_kind));
    REQUIRE(start1.by_kind.contains(ir_kind));
    CHECK(start1.by_kind.at(fx_kind).started == 1);
    CHECK(start1.by_kind.at(fx_kind).already_running == 0);
    CHECK(start1.by_kind.at(fx_kind).skipped == 1);
    CHECK(start1.by_kind.at(ir_kind).started == 1);
    CHECK(start1.by_kind.at(ir_kind).already_running == 0);
    CHECK(start1.by_kind.at(ir_kind).skipped == 0);
    CHECK(f.fleet.running_count() == 2);

    // The running set names the two feeds that started, in name order.
    CHECK(f.fleet.running_source_names() ==
          std::vector<std::string>({seeds.fx_source, seeds.ir_source}));

    // Repeat: both are already running; the disabled row is still skipped.
    const auto start2 =
        send_request<start_feeds_under_folder_request, start_feeds_under_folder_response>(
            f.nats,
            folder_feed_control_handler_test_start_subject,
            token,
            start_feeds_under_folder_request{.folder_id = folder});
    REQUIRE(start2.success);
    CHECK(start2.started == 0);
    CHECK(start2.already_running == 2);
    CHECK(start2.skipped == 1);
    CHECK(start2.by_kind.at(fx_kind).started == 0);
    CHECK(start2.by_kind.at(fx_kind).already_running == 1);
    CHECK(start2.by_kind.at(fx_kind).skipped == 1);
    CHECK(start2.by_kind.at(ir_kind).started == 0);
    CHECK(start2.by_kind.at(ir_kind).already_running == 1);
    CHECK(start2.by_kind.at(ir_kind).skipped == 0);

    // Stop: both stop, split per kind.
    const auto stop =
        send_request<stop_feeds_under_folder_request, stop_feeds_under_folder_response>(
            f.nats,
            folder_feed_control_handler_test_stop_subject,
            token,
            stop_feeds_under_folder_request{.folder_id = folder});
    REQUIRE(stop.success);
    CHECK(stop.stopped == 2);
    REQUIRE(stop.stopped_by_kind.contains(fx_kind));
    REQUIRE(stop.stopped_by_kind.contains(ir_kind));
    CHECK(stop.stopped_by_kind.at(fx_kind) == 1);
    CHECK(stop.stopped_by_kind.at(ir_kind) == 1);
    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("folder_cascade_rejects_without_the_ir_curve_permission",
          "[folder_feed_control_handler][integration]") {
    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_cascade(f.db, test_party);
    const auto token = folder_feed_control_handler_mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});

    // The request is well-formed; only the missing IR permission can stop
    // it, so the reply carries X-Error: forbidden and no feed starts.
    const auto reply = f.nats.request_sync(
        folder_feed_control_handler_test_start_subject,
        ores::nats::default_wire_codec().encode(start_feeds_under_folder_request{
            .folder_id = boost::uuids::to_string(seeds.root_folder_id)}),
        {{std::string(ores::nats::headers::authorization),
          std::string(ores::nats::headers::bearer_prefix) + token}},
        reply_timeout());
    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("folder_cascade_rejects_a_malformed_folder_id",
          "[folder_feed_control_handler][integration]") {
    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token =
        folder_feed_control_handler_mint_token(f.db.tenant_id().to_string(),
                                               test_party,
                                               {"synthetic::fx_spot_generation_configs:read",
                                                "synthetic::ir_curve_generation_configs:read",
                                                "synthetic::fx_vol_surface_feeds:read",
                                                "synthetic::swaption_vol_surface_feeds:read",
                                                "synthetic::cap_floor_vol_surface_feeds:read",
                                                "synthetic::feeds:run"});

    const auto resp =
        send_request<start_feeds_under_folder_request, start_feeds_under_folder_response>(
            f.nats,
            folder_feed_control_handler_test_start_subject,
            token,
            start_feeds_under_folder_request{.folder_id = "not-a-uuid"});
    CHECK_FALSE(resp.success);
}

TEST_CASE("selection_starts_the_feeds_a_filter_matches_and_stops_a_pick",
          "[folder_feed_control_handler][integration]") {
    using ores::synthetic::messaging::start_selected_feeds_request;
    using ores::synthetic::messaging::start_selected_feeds_response;
    using ores::synthetic::messaging::stop_selected_feeds_request;
    using ores::synthetic::messaging::stop_selected_feeds_response;

    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_cascade(f.db, test_party);
    const auto token =
        folder_feed_control_handler_mint_token(f.db.tenant_id().to_string(),
                                               test_party,
                                               {"synthetic::fx_spot_generation_configs:read",
                                                "synthetic::ir_curve_generation_configs:read",
                                                "synthetic::fx_vol_surface_feeds:read",
                                                "synthetic::swaption_vol_surface_feeds:read",
                                                "synthetic::cap_floor_vol_surface_feeds:read",
                                                "synthetic::feeds:run"});
    const auto folder = boost::uuids::to_string(seeds.root_folder_id);

    // The filter names the folder and the provider of its collection: the same feeds the
    // folder verb starts, with the same skips.
    const auto start1 = send_request<start_selected_feeds_request, start_selected_feeds_response>(
        f.nats,
        test_select_start_subject,
        token,
        start_selected_feeds_request{.folder_id = folder, .provider_code = "bloomberg"});
    REQUIRE(start1.success);
    CHECK(start1.started == 2);
    CHECK(start1.skipped == 1);
    CHECK(f.fleet.running_count() == 2);

    // A state of started finds the two that run, and a state of stopped the rest.
    const auto stopped_all =
        send_request<stop_selected_feeds_request, stop_selected_feeds_response>(
            f.nats,
            test_select_stop_subject,
            token,
            stop_selected_feeds_request{.folder_id = folder,
                                        .state = "started",
                                        .excluded_ids = {boost::uuids::to_string(seeds.ir_id)}});
    REQUIRE(stopped_all.success);
    CHECK(stopped_all.stopped == 1);
    CHECK(f.fleet.running_source_names() == std::vector<std::string>({seeds.ir_source}));

    // Named feeds are exactly those: the filter is ignored.
    const auto picked = send_request<start_selected_feeds_request, start_selected_feeds_response>(
        f.nats,
        test_select_start_subject,
        token,
        start_selected_feeds_request{.provider_code = "nobody",
                                     .feed_ids = {boost::uuids::to_string(seeds.fx_enabled_id)}});
    REQUIRE(picked.success);
    CHECK(picked.started + picked.skipped + picked.already_running == 1);

    const auto stop_picked =
        send_request<stop_selected_feeds_request, stop_selected_feeds_response>(
            f.nats,
            test_select_stop_subject,
            token,
            stop_selected_feeds_request{.feed_ids = {boost::uuids::to_string(seeds.ir_id)}});
    REQUIRE(stop_picked.success);
    CHECK(stop_picked.stopped == 1);
}

TEST_CASE("selection_refuses_what_a_query_must_not_be_given_and_what_the_caller_may_not_read",
          "[folder_feed_control_handler][integration]") {
    using ores::synthetic::messaging::start_selected_feeds_request;
    using ores::synthetic::messaging::start_selected_feeds_response;

    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token =
        folder_feed_control_handler_mint_token(f.db.tenant_id().to_string(),
                                               test_party,
                                               {"synthetic::fx_spot_generation_configs:read",
                                                "synthetic::ir_curve_generation_configs:read",
                                                "synthetic::fx_vol_surface_feeds:read",
                                                "synthetic::swaption_vol_surface_feeds:read",
                                                "synthetic::cap_floor_vol_surface_feeds:read",
                                                "synthetic::feeds:run"});

    const auto malformed =
        send_request<start_selected_feeds_request, start_selected_feeds_response>(
            f.nats,
            test_select_start_subject,
            token,
            start_selected_feeds_request{.folder_id = "x'; drop table t; --"});
    CHECK_FALSE(malformed.success);
    CHECK(f.fleet.running_count() == 0);

    // A request that names nothing and narrows nothing would run every feed, so it is refused.
    const auto empty = send_request<start_selected_feeds_request, start_selected_feeds_response>(
        f.nats, test_select_start_subject, token, start_selected_feeds_request{});
    CHECK_FALSE(empty.success);
    CHECK(f.fleet.running_count() == 0);

    const auto narrow = folder_feed_control_handler_mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});
    const auto reply = f.nats.request_sync(
        test_select_start_subject,
        ores::nats::default_wire_codec().encode(start_selected_feeds_request{.state = "all"}),
        {{std::string(ores::nats::headers::authorization),
          std::string(ores::nats::headers::bearer_prefix) + narrow}},
        reply_timeout());
    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}

TEST_CASE("feed_verbs_refuse_a_caller_who_may_read_the_feeds_but_not_run_them",
          "[folder_feed_control_handler][integration]") {
    using ores::synthetic::messaging::start_selected_feeds_request;
    using ores::synthetic::messaging::stop_selected_feeds_request;

    cascade_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_cascade(f.db, test_party);
    const auto reader =
        folder_feed_control_handler_mint_token(f.db.tenant_id().to_string(),
                                               test_party,
                                               {"synthetic::fx_spot_generation_configs:read",
                                                "synthetic::ir_curve_generation_configs:read"});
    const auto forbidden = [&](const std::string& subject, auto body) {
        const auto reply =
            f.nats.request_sync(subject,
                                std::move(body),
                                {{std::string(ores::nats::headers::authorization),
                                  std::string(ores::nats::headers::bearer_prefix) + reader}},
                                reply_timeout());
        REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
        CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
    };
    const auto folder = boost::uuids::to_string(seeds.root_folder_id);
    forbidden(folder_feed_control_handler_test_start_subject,
              ores::nats::default_wire_codec().encode(
                  start_feeds_under_folder_request{.folder_id = folder}));
    forbidden(folder_feed_control_handler_test_stop_subject,
              ores::nats::default_wire_codec().encode(
                  stop_feeds_under_folder_request{.folder_id = folder}));
    forbidden(
        test_select_start_subject,
        ores::nats::default_wire_codec().encode(start_selected_feeds_request{.folder_id = folder}));
    forbidden(
        test_select_stop_subject,
        ores::nats::default_wire_codec().encode(stop_selected_feeds_request{.folder_id = folder}));
    CHECK(f.fleet.running_count() == 0);
}
