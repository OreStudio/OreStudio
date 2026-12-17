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
#include "../src/feed_config_handler.hpp"
#include "../src/generator_fleet.hpp"
#include "ores.analytics.quant/service/running_scheduler.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.refdata.api/domain/calendar_date.hpp"
#include "ores.refdata.api/domain/currency_pair_convention.hpp"
#include "ores.refdata.api/domain/currency_pair_convention_calendar.hpp"
#include "ores.refdata.api/domain/fx_option_convention.hpp"
#include "ores.refdata.api/domain/instrument_code.hpp"
#include "ores.refdata.api/domain/payment_frequency.hpp"
#include "ores.refdata.api/domain/tenor.hpp"
#include "ores.refdata.api/domain/tenor_convention.hpp"
#include "ores.refdata.api/domain/tenor_convention_resolution.hpp"
#include "ores.refdata.core/repository/calendar_date_repository.hpp"
#include "ores.refdata.core/repository/currency_pair_convention_calendar_repository.hpp"
#include "ores.refdata.core/repository/currency_pair_convention_repository.hpp"
#include "ores.refdata.core/repository/fx_option_convention_repository.hpp"
#include "ores.refdata.core/repository/instrument_code_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.refdata.core/repository/payment_frequency_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_repository.hpp"
#include "ores.refdata.core/repository/tenor_convention_resolution_repository.hpp"
#include "ores.refdata.core/repository/tenor_repository.hpp"
#include "ores.refdata.core/service/pair_expiry_date_rule.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.synthetic.api/domain/fx_spot_generation_config.hpp"
#include "ores.synthetic.api/domain/gmm_component.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config_process_parameter_value.hpp"
#include "ores.synthetic.api/domain/ir_curve_template_entry.hpp"
#include "ores.synthetic.api/domain/market_data_generation_config.hpp"
#include "ores.synthetic.api/domain/yield_curve_process_parameter_definition.hpp"
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include "ores.synthetic.api/messaging/feed_config_protocol.hpp"
#include "ores.synthetic.core/repository/fx_spot_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/fx_vol_surface_feed_expiry_repository.hpp"
#include "ores.synthetic.core/repository/fx_vol_surface_feed_repository.hpp"
#include "ores.synthetic.core/repository/fx_vol_view_repository.hpp"
#include "ores.synthetic.core/repository/gmm_component_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_process_parameter_value_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/ir_curve_template_entry_repository.hpp"
#include "ores.synthetic.core/repository/market_data_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/swaption_vol_surface_feed_repository.hpp"
#include "ores.synthetic.core/repository/swaption_vol_view_repository.hpp"
#include "ores.synthetic.core/repository/vol_contributor_repository.hpp"
#include "ores.synthetic.core/repository/yield_curve_process_parameter_definition_repository.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "provider_seed.hpp"
#include "test_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

// Proves the per-config control plane end to end: one kind-agnostic
// start/stop/list request keyed by config_id over real NATS resolves either
// kind server-side -- the fx_spot_generation_config or the
// ir_curve_generation_config row, its children, and the refdata context --
// checks the resolved kind's permission, and drives the feed controller via
// the factory. The handler resolves everything from the JWT's tenant/party
// claims (RLS), so the test seeds under an isolated per-run tenant exactly
// like the provisioner's do.

namespace {

const std::string test_secret("feed-config-test-secret");
// Test-scoped subjects: the running service subscribes to the real
// start/stop/list subjects on the same queue group, so a request sent on
// them can be answered by the service's own verifier (a different
// secret/algorithm) instead of the test's, and the reply fails to decode.
// The handler is subject-agnostic -- it only logs the subject and replies on
// the request's reply subject -- so the whole handler runs against these
// test subjects unchanged.
const std::string test_start_subject("ores.test.feed_config.start");
const std::string test_stop_subject("ores.test.feed_config.stop");
const std::string test_list_subject("ores.test.feed_config.list");
const std::string test_calibrate_subject("ores.test.feed_config.calibrate");

// Mints an HS256 token the handler's verifier accepts, scoped to the test
// tenant and party with the given roles.
std::string mint_token(const std::string& tenant_id,
                       const boost::uuids::uuid& party_id,
                       const std::vector<std::string>& roles) {
    auto signer = ores::security::jwt::jwt_authenticator::create_hs256(
        test_secret, test_issuer, test_audience);
    auto claims = ores::security::jwt::jwt_claims::with_ttl(std::chrono::minutes(5));
    claims.subject = "feed-config-test";
    claims.issuer = test_issuer;
    claims.audience = test_audience;
    claims.tenant_id = tenant_id;
    claims.party_id = boost::uuids::to_string(party_id);
    claims.visible_party_ids = {boost::uuids::to_string(party_id)};
    claims.roles = roles;
    return *signer.create_token(claims);
}

struct seeded_configs {
    boost::uuids::uuid container_id;
    boost::uuids::uuid fx_enabled_id;
    boost::uuids::uuid fx_disabled_id;
    boost::uuids::uuid fx_no_components_id;
    boost::uuids::uuid ir_enabled_id;
    boost::uuids::uuid ir_disabled_id;
    boost::uuids::uuid ir_no_entries_id;
    boost::uuids::uuid surface_enabled_id;
    std::string fx_enabled_source;
    std::string ir_enabled_source;
    std::string surface_enabled_source;
};


// The tenant provisioner copies the tenor, instrument, payment-frequency and
// rates-convention catalogs into every new tenant, but not the pair
// conventions: a surface dates its expiries on its pair's convention and
// calendars, and refuses to start without them, so the test states them the way
// an environment's reference data does.
/// The pair's FX option convention, under the id the surface feed reads, such as
/// EUR-USD-FXOPTION.
void seed_fx_option_convention(ores::testing::scoped_database_helper& h,
                               const boost::uuids::uuid& party,
                               const std::string& id) {
    ores::refdata::domain::fx_option_convention convention;
    convention.id = id;
    convention.tenant_id = h.tenant_id();
    convention.party_id = party;
    convention.atm_type = "AtmDeltaNeutral";
    convention.delta_type = "Spot";
    convention.switch_tenor = "2Y";
    convention.long_term_atm_type = "AtmDeltaNeutral";
    convention.long_term_delta_type = "Fwd";
    convention.risk_reversal_in_favor_of = "Call";
    convention.butterfly_style = "Broker";
    convention.modified_by = h.db_user();
    convention.performed_by = h.db_user();
    convention.change_reason_code = "system.test";
    convention.change_commentary = "Synthetic test data";
    ores::refdata::repository::fx_option_convention_repository().write(h.context(), convention);
}

void seed_pair_expiry_calendar(ores::testing::scoped_database_helper& h,
                               const std::string& pair_code,
                               const std::string& calendar_code,
                               std::chrono::year_month_day from,
                               std::chrono::year_month_day to) {
    namespace refdata_repo = ores::refdata::repository;
    using namespace ores::refdata::domain;
    auto& ctx = h.context();
    const auto tenant = h.tenant_id().to_string();
    const auto actor = h.db_user();

    currency_pair_convention convention;
    convention.tenant_id = h.tenant_id();
    convention.pair_code = pair_code;
    convention.pip_factor = 0.0001;
    convention.tick_size = 0.00001;
    convention.decimal_places = 5;
    convention.business_day_convention = "ModifiedFollowing";
    convention.spot_relative = false;
    convention.end_of_month = false;
    convention.modified_by = actor;
    convention.performed_by = actor;
    convention.change_reason_code = "system.test";
    convention.change_commentary = "Synthetic test data";
    refdata_repo::currency_pair_convention_repository().write(ctx, convention);

    currency_pair_convention_calendar link;
    link.tenant_id = tenant;
    link.pair_code = pair_code;
    link.calendar_code = calendar_code;
    link.modified_by = actor;
    link.performed_by = actor;
    link.change_reason_code = "system.test";
    link.change_commentary = "Synthetic test data";
    refdata_repo::currency_pair_convention_calendar_repository{ctx}.write(link);

    // Only the business days are written: the reader takes the rows that are
    // not business days as the holidays, and an empty calendar is refused.
    std::vector<calendar_date> days;
    for (auto day = std::chrono::sys_days(from); day <= std::chrono::sys_days(to);
         day += std::chrono::days{1}) {
        const std::chrono::year_month_day date{day};
        const std::chrono::weekday weekday{day};
        if (weekday == std::chrono::Saturday || weekday == std::chrono::Sunday)
            continue;
        calendar_date row;
        row.tenant_id = tenant;
        row.calendar_code = calendar_code;
        row.date = date;
        row.is_business_day = true;
        row.modified_by = actor;
        row.performed_by = actor;
        row.change_reason_code = "system.test";
        row.change_commentary = "Synthetic test data";
        days.push_back(row);
    }
    refdata_repo::calendar_date_repository{ctx}.write(days);
}

// Seeds four enabled containers holding: an enabled FX config (EUR/USD, with
// its GMM component) and an enabled IR curve config (USD/sofr, with its
// template entry and VASICEK parameter values) sharing one container, plus
// the negative-shape rows each test needs -- a disabled FX config and a
// disabled IR config (same container, distinct identities), an FX config with
// no components, and an IR config with no template entries.
seeded_configs seed_configs(ores::testing::scoped_database_helper& h,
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

    ores::synthetic::service::tests::ensure_system_market_data_provider(h, "bloomberg");

    const auto make_container = [&](const std::string& name) {
        dom::market_data_generation_config container;
        container.tenant_id = h.tenant_id();
        container.id = uuid();
        container.party_id = test_party;
        container.provider_code = "bloomberg";
        container.enabled = true;
        container.name = name;
        container.modified_by = db_user;
        container.performed_by = db_user;
        container.change_reason_code = "system.test";
        container.change_commentary = "feed config test seed";
        container.recorded_at = now;
        return container;
    };

    const auto main_container = make_container("Feed Config Test Container");
    const auto no_components_container = make_container("Feed Config Test No-Components Container");
    const auto no_entries_container = make_container("Feed Config Test No-Entries Container");
    repo::market_data_generation_config_repository().write(party_ctx, main_container);
    repo::market_data_generation_config_repository().write(party_ctx, no_components_container);
    repo::market_data_generation_config_repository().write(party_ctx, no_entries_container);

    const auto make_fx = [&](const dom::market_data_generation_config& container,
                             const std::string& base,
                             const std::string& quote,
                             const std::string& source_name,
                             bool enabled) {
        dom::fx_spot_generation_config fx;
        fx.tenant_id = h.tenant_id();
        fx.id = uuid();
        fx.party_id = test_party;
        fx.config_id = container.id;
        fx.base_currency_code = base;
        fx.quote_currency_code = quote;
        fx.source_name = source_name;
        fx.oresmd_uri =
            "oresmd://fx/" + base + "?type=quote&instrument=fx_spot&quote=rate&ccy=" + quote;
        fx.price_source = "fixed";
        fx.gmm_initial_price = 1.08;
        fx.ticks_per_hour = 12;
        fx.process_type = "geometric";
        fx.enabled = enabled;
        fx.auto_start = false;
        fx.modified_by = db_user;
        fx.performed_by = db_user;
        fx.change_reason_code = "system.test";
        fx.change_commentary = "feed config test seed";
        fx.recorded_at = now;
        return fx;
    };

    auto fx_enabled =
        make_fx(main_container, "EUR", "USD", "synthetic.feed_config.test.fx.eur_usd", true);
    const auto fx_disabled =
        make_fx(main_container, "GBP", "USD", "synthetic.feed_config.test.fx.gbp_usd", false);
    const auto fx_no_components = make_fx(
        no_components_container, "CHF", "USD", "synthetic.feed_config.test.fx.chf_usd", true);

    repo::fx_spot_generation_config_repository().write(party_ctx, fx_enabled);
    repo::fx_spot_generation_config_repository().write(party_ctx, fx_disabled);
    repo::fx_spot_generation_config_repository().write(party_ctx, fx_no_components);

    dom::gmm_component comp;
    comp.tenant_id = h.tenant_id();
    comp.id = uuid();
    comp.party_id = test_party;
    comp.fx_spot_config_id = fx_enabled.id;
    comp.component_index = 0;
    comp.mean = 0.0001;
    comp.stdev = 0.001;
    comp.weight = 1.0;
    comp.description = "feed config test component";
    comp.modified_by = db_user;
    comp.performed_by = db_user;
    comp.change_reason_code = "system.test";
    comp.change_commentary = "feed config test seed";
    comp.recorded_at = now;
    repo::gmm_component_repository().write(party_ctx, comp);

    // A surface on the same EUR/USD pair as the enabled spot, so a run can anchor its block on
    // that spot's series. One contributor and two expiries are what a startable surface needs.
    boost::uuids::uuid surface_enabled_id = uuid();
    std::string surface_source = "synthetic.feed_config.test.fx_vol.eur_usd";
    {
        // A party holds one contributor for each provider and surface kind, so a second seed
        // of the same fixtures reuses the first one rather than colliding with it. The read
        // also admits the system tenant's contributors, which a link of this tenant cannot name.
        const auto demo_of = [&](const std::string& kind) {
            dom::vol_contributor contributor;
            contributor.provider_code = "demo";
            contributor.surface_kind = kind;
            for (const auto& existing : repo::vol_contributor_repository().read_latest(party_ctx))
                if (existing.provider_code == "demo" && existing.surface_kind == kind &&
                    existing.tenant_id == h.tenant_id())
                    contributor = existing;
            if (contributor.id.is_nil()) {
                contributor.tenant_id = h.tenant_id();
                contributor.id = uuid();
                contributor.party_id = test_party;
                contributor.modified_by = db_user;
                contributor.performed_by = db_user;
                contributor.change_reason_code = "system.test";
                contributor.change_commentary = "feed config test seed";
                contributor.recorded_at = now;
                repo::vol_contributor_repository().write(party_ctx, contributor);
            }
            return contributor;
        };
        const auto contributor = demo_of("fx");
        demo_of("swaption");

        dom::fx_vol_surface_feed surface;
        surface.tenant_id = h.tenant_id();
        surface.id = surface_enabled_id;
        surface.party_id = test_party;
        surface.config_id = main_container.id;
        surface.base_currency_code = "EUR";
        surface.quote_currency_code = "USD";
        surface.source_name = surface_source;
        surface.ticks_per_hour = 4;
        surface.enabled = true;
        surface.auto_start = false;
        surface.asset_class_code = "fx";
        surface.arrival_mode = "periodic";
        surface.skew_reversion = 3.0;
        surface.skew_volatility = 0.6;
        surface.curvature_reversion = 3.0;
        surface.curvature_volatility = 0.4;
        surface.spot_skew_correlation = -0.4;
        surface.segment_correlation = 0.9;
        surface.start_skew = -0.1;
        surface.start_curvature = 0.8;
        surface.spot_oresmd_uri = fx_enabled.oresmd_uri;
        surface.spot_provider_code = main_container.provider_code;
        surface.base_curve_name = "synthetic.test.ir.yield_curve.ois.eur";
        surface.quote_curve_name = "synthetic.test.ir.yield_curve.ois.usd";
        surface.modified_by = db_user;
        surface.performed_by = db_user;
        surface.change_reason_code = "system.test";
        surface.change_commentary = "feed config test seed";
        surface.recorded_at = now;
        repo::fx_vol_surface_feed_repository().write(party_ctx, surface);

        const std::vector<std::pair<std::string, double>> expiries{{"1M", 0.070}, {"3M", 0.0725}};
        for (const auto& [tenor, atm_vol] : expiries) {
            dom::fx_vol_surface_feed_expiry expiry;
            expiry.tenant_id = h.tenant_id();
            expiry.id = uuid();
            expiry.party_id = test_party;
            expiry.feed_id = surface_enabled_id;
            expiry.tenor = tenor;
            expiry.atm_vol = atm_vol;
            expiry.variance_reversion = 2.0;
            expiry.variance_volatility = 0.08;
            expiry.modified_by = db_user;
            expiry.performed_by = db_user;
            expiry.change_reason_code = "system.test";
            expiry.change_commentary = "feed config test seed";
            expiry.recorded_at = now;
            repo::fx_vol_surface_feed_expiry_repository().write(party_ctx, expiry);
        }

        dom::fx_vol_view view;
        view.tenant_id = h.tenant_id();
        view.id = uuid();
        view.party_id = test_party;
        view.feed_id = surface_enabled_id;
        view.contributor_id = contributor.id;
        view.config_id = main_container.id;
        view.source_name = "synthetic.test.fx.fx_option.eurusd";
        view.enabled = true;
        view.auto_start = false;
        view.modified_by = db_user;
        view.performed_by = db_user;
        view.change_reason_code = "system.test";
        view.change_commentary = "feed config test seed";
        view.recorded_at = now;
        repo::fx_vol_view_repository().write(party_ctx, view);
    }

    const auto make_ir = [&](const dom::market_data_generation_config& container,
                             const std::string& currency,
                             const std::string& source_name,
                             bool enabled) {
        dom::ir_curve_generation_config ir;
        ir.tenant_id = h.tenant_id();
        ir.id = uuid();
        ir.party_id = test_party;
        ir.config_id = container.id;
        ir.currency_code = currency;
        ir.index_family = "sofr";
        ir.tenor = "";
        ir.role = "self_discounting";
        ir.process_type = "VASICEK";
        ir.ticks_per_hour = 12;
        ir.enabled = enabled;
        ir.auto_start = false;
        ir.price_source = "fixed";
        ir.description = "feed config test IR config";
        ir.fixed_leg_payment_frequency_code = "Annual";
        ir.source_name = source_name;
        ir.modified_by = db_user;
        ir.performed_by = db_user;
        ir.change_reason_code = "system.test";
        ir.change_commentary = "feed config test seed";
        ir.recorded_at = now;
        return ir;
    };

    auto ir_enabled =
        make_ir(main_container, "USD", "synthetic.feed_config.test.ir.usd_sofr", true);
    const auto ir_disabled =
        make_ir(main_container, "EUR", "synthetic.feed_config.test.ir.eur_sofr_disabled", false);
    const auto ir_no_entries = make_ir(
        no_entries_container, "EUR", "synthetic.feed_config.test.ir.eur_sofr_no_entries", true);

    repo::ir_curve_generation_config_repository().write(party_ctx, ir_enabled);
    repo::ir_curve_generation_config_repository().write(party_ctx, ir_disabled);
    repo::ir_curve_generation_config_repository().write(party_ctx, ir_no_entries);

    dom::ir_curve_template_entry entry;
    entry.tenant_id = h.tenant_id();
    entry.id = uuid();
    entry.party_id = test_party;
    entry.ir_curve_config_id = ir_enabled.id;
    entry.sequence_index = 0;
    entry.start_tenor_code = "SPOT";
    entry.end_tenor_code = "1M";
    entry.instrument_code = "DEPO";
    entry.modified_by = db_user;
    entry.performed_by = db_user;
    entry.change_reason_code = "system.test";
    entry.change_commentary = "feed config test seed";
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
        v.config_id = ir_enabled.id;
        v.parameter_definition_id = d.id;
        v.parameter_value = value_by_name.at(d.parameter_name);
        v.modified_by = db_user;
        v.performed_by = db_user;
        v.change_reason_code = "system.test";
        v.change_commentary = "feed config test seed";
        v.recorded_at = now;
        repo::ir_curve_generation_config_process_parameter_value_repository().write(party_ctx, v);
    }

    return {.container_id = main_container.id,
            .fx_enabled_id = fx_enabled.id,
            .fx_disabled_id = fx_disabled.id,
            .fx_no_components_id = fx_no_components.id,
            .ir_enabled_id = ir_enabled.id,
            .ir_disabled_id = ir_disabled.id,
            .ir_no_entries_id = ir_no_entries.id,
            .surface_enabled_id = surface_enabled_id,
            .fx_enabled_source = fx_enabled.source_name,
            .ir_enabled_source = ir_enabled.source_name,
            .surface_enabled_source = surface_source};
}

// The handler under test runs on the NATS worker thread, exactly as the
// registrar runs it in the service: one instance per inbound message, with
// the real fleet and the real database context.
struct config_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::nats::service::nats_client auth_nats;
    ores::analytics::quant::service::running_scheduler run;
    ores::synthetic::service::generator_fleet fleet;
    std::optional<ores::security::jwt::jwt_authenticator> verifier;
    ores::synthetic::service::feed_kind_registry registry;
    std::optional<ores::nats::service::subscription> start_sub;
    std::optional<ores::nats::service::subscription> stop_sub;
    std::optional<ores::nats::service::subscription> list_sub;
    std::optional<ores::nats::service::subscription> calibrate_sub;

    config_fixture()
        : nats(ores::testing::make_nats_options())
        , auth_nats(nats, [](bool) { return std::string(); }) {
        nats.connect();
        REQUIRE(nats.is_connected());

        verifier = ores::security::jwt::jwt_authenticator::create_hs256(
            test_secret, test_issuer, test_audience);
        registry = ores::synthetic::service::make_default_feed_kind_registry();

        start_sub = nats.queue_subscribe(
            test_start_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_config_handler h(
                    nats, auth_nats, fleet, db.context(), verifier, registry, run.market_);
                h.start(std::move(msg));
            });
        stop_sub = nats.queue_subscribe(
            test_stop_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_config_handler h(
                    nats, auth_nats, fleet, db.context(), verifier, registry, run.market_);
                h.stop(std::move(msg));
            });
        list_sub = nats.queue_subscribe(
            test_list_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_config_handler h(
                    nats, auth_nats, fleet, db.context(), verifier, registry, run.market_);
                h.list(std::move(msg));
            });
        calibrate_sub = nats.queue_subscribe(
            test_calibrate_subject, "ores.synthetic.service", [this](ores::nats::message msg) {
                ores::synthetic::service::feed_config_handler h(
                    nats, auth_nats, fleet, db.context(), verifier, registry, run.market_);
                h.calibrate(std::move(msg));
            });
    }
};

}

using namespace ores::synthetic::messaging;

TEST_CASE("feed_config_start_stops_and_lists_both_kinds_by_config_id",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    const auto token = mint_token(f.db.tenant_id().to_string(),
                                  test_party,
                                  {"synthetic::fx_spot_generation_configs:read",
                                   "synthetic::ir_curve_generation_configs:read",
                                   "synthetic::fx_vol_surface_feeds:read",
                                   "synthetic::swaption_vol_surface_feeds:read",
                                   "synthetic::cap_floor_vol_surface_feeds:read",
                                   "synthetic::feeds:run"});

    // FX start by config_id: the server resolves the config, its children,
    // and the container, then starts the feed via the factory.
    const auto fx_start = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.fx_enabled_id)});
    REQUIRE(fx_start.success);
    CHECK(fx_start.message == "Feed started: " + seeds.fx_enabled_source);
    CHECK(f.fleet.running_count() == 1);

    // Repeat: already running is success with the uniform message.
    const auto fx_again = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.fx_enabled_id)});
    REQUIRE(fx_again.success);
    CHECK(fx_again.message == "Feed already running: " + seeds.fx_enabled_source);

    // IR start by config_id: same request shape, different kind.
    const auto ir_start = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.ir_enabled_id)});
    REQUIRE(ir_start.success);
    CHECK(ir_start.message == "Feed started: " + seeds.ir_enabled_source);

    // List: one request returns every kind's running feed, with where each run started.
    const auto list = send_request<list_feeds_request, list_feeds_response>(
        f.nats, test_list_subject, token, list_feeds_request{});
    REQUIRE(list.success);
    REQUIRE(list.running_feeds.size() == 2);
    const auto fx_run = std::ranges::find_if(list.running_feeds, [&](const auto& one) {
        return one.source_name == seeds.fx_enabled_source;
    });
    REQUIRE(fx_run != list.running_feeds.end());
    // The FX config states a fixed price, so its run kept its level, names no fixing, and
    // states the level it kept.
    REQUIRE(fx_run->start.has_value());
    CHECK_FALSE(fx_run->start->from_fixing);
    CHECK(fx_run->start->item.empty());
    CHECK(fx_run->start->value == "1.08");
    // The curve's config states a fixed price, so its run kept its initial rate and states the
    // level it kept, as the FX run does.
    const auto ir_run = std::ranges::find_if(list.running_feeds, [&](const auto& one) {
        return one.source_name == seeds.ir_enabled_source;
    });
    REQUIRE(ir_run != list.running_feeds.end());
    REQUIRE(ir_run->start.has_value());
    CHECK_FALSE(ir_run->start->from_fixing);
    CHECK(ir_run->start->item.empty());
    CHECK(ir_run->start->value == "0.025");

    // Stop the IR feed by config_id: the server resolves it to the
    // config's source_name.
    const auto ir_stop = send_request<stop_feed_request, stop_feed_response>(
        f.nats,
        test_stop_subject,
        token,
        stop_feed_request{.config_id = boost::uuids::to_string(seeds.ir_enabled_id)});
    REQUIRE(ir_stop.success);
    CHECK(ir_stop.message == "1 feed(s) stopped");
    CHECK(f.fleet.running_count() == 1);

    // Stop the FX feed by source_name (the config_id-less path).
    const auto fx_stop = send_request<stop_feed_request, stop_feed_response>(
        f.nats,
        test_stop_subject,
        token,
        stop_feed_request{.source_name = seeds.fx_enabled_source});
    REQUIRE(fx_stop.success);
    CHECK(fx_stop.message == "1 feed(s) stopped");
    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("feed_config_refuses_a_hand_start_of_a_volatility_surface",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    const auto token = mint_token(f.db.tenant_id().to_string(),
                                  test_party,
                                  {"synthetic::fx_spot_generation_configs:read",
                                   "synthetic::fx_vol_surface_feeds:read",
                                   "synthetic::swaption_vol_surface_feeds:read",
                                   "synthetic::cap_floor_vol_surface_feeds:read",
                                   "synthetic::feeds:run"});

    // A surface runs while a provider's simulated source holds it, so a hand start is refused
    // and says why.
    const auto surface_id = boost::uuids::to_string(seeds.surface_enabled_id);
    const auto refused = send_request<start_feed_request, start_feed_response>(
        f.nats, test_start_subject, token, start_feed_request{.config_id = surface_id});
    CHECK_FALSE(refused.success);
    CHECK(refused.message == "Feed " + surface_id +
                                 " runs while a provider's simulated source holds it, so it is "
                                 "not started by hand.");
    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("a_volatility_surface_builds_from_its_rows_and_its_pair_convention",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    seed_pair_expiry_calendar(f.db,
                              "EUR/USD",
                              "TARGET",
                              std::chrono::year{2026} / std::chrono::January / 1,
                              std::chrono::year{2027} / std::chrono::December / 31);
    const auto surface_id = boost::uuids::to_string(seeds.surface_enabled_id);
    const auto surface = [&f, &surface_id] {
        for (const auto& target : f.registry.targets(f.db.context()))
            if (target.row.candidate.feed_config_id == surface_id)
                return target;
        FAIL("the surface feed is not a start target");
        return ores::synthetic::service::feed_start_target{};
    };

    // A surface's quotes mean what its pair's convention says, so a pair with none is refused
    // and named rather than quoted in a convention nobody stated.
    const auto unconventional = surface().row.candidate.build_input({});
    CHECK_FALSE(unconventional.input.has_value());
    CHECK(unconventional.skip_reason.find("has no FX option convention 'EUR-USD-FXOPTION'") !=
          std::string::npos);
    CHECK_FALSE(unconventional.waiting);

    seed_fx_option_convention(f.db, test_party, "EUR-USD-FXOPTION");

    // The surface resolves its feed row, its expiry rows, its contributor rows and its pair's
    // convention, and the factory builds it as an adapter's hold does.
    const auto target = surface();
    const auto outcome = target.row.candidate.build_input({});
    INFO(outcome.skip_reason);
    REQUIRE(outcome.input.has_value());
    const ores::synthetic::feed::feed_build_context bctx{
        .nats = f.nats, .auth_nats = f.auth_nats, .market = f.run.market_};
    const auto built = f.registry.factory().make(target.row.kind->kind, bctx, *outcome.input);
    REQUIRE(built != nullptr);
    CHECK(built->source_name() == seeds.surface_enabled_source);

    // The surface reads and correlates with the one spot feed its config names, by its URI and
    // its provider, and not with whichever feed of the pair ticked last.
    CHECK(target.row.candidate.inputs.spot == seeds.fx_enabled_source);
}

TEST_CASE("a_swaption_surface_declares_a_block_for_each_tenor_on_the_curve_it_follows",
          "[feed_config_handler][integration]") {
    namespace dom = ores::synthetic::domain;
    namespace repo = ores::synthetic::repository;
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    auto& ctx = f.db.context();
    const auto now = std::chrono::system_clock::now();
    auto uuid = boost::uuids::random_generator();

    std::optional<dom::vol_contributor> contributor;
    for (const auto& existing : repo::vol_contributor_repository().read_latest(ctx))
        if (existing.provider_code == "demo" && existing.surface_kind == "swaption" &&
            existing.tenant_id == f.db.tenant_id())
            contributor = existing;
    REQUIRE(contributor.has_value());

    dom::swaption_vol_surface_feed surface;
    surface.tenant_id = f.db.tenant_id();
    surface.id = uuid();
    surface.party_id = test_party;
    surface.config_id = seeds.container_id;
    surface.currency_code = "USD";
    surface.source_name = "synthetic.feed_config.test.swaption.usd." +
                          boost::uuids::to_string(surface.id).substr(0, 8);
    surface.ticks_per_hour = 4;
    surface.enabled = true;
    surface.skew_reversion = 3.0;
    surface.skew_volatility = 0.6;
    surface.curvature_reversion = 3.0;
    surface.curvature_volatility = 0.4;
    surface.rate_skew_correlation = -0.3;
    surface.segment_correlation = 0.8;
    surface.variance_reversion = 2.0;
    surface.variance_volatility = 0.1;
    surface.expiries = "1Y, 5Y";
    surface.terms = "2Y, 10Y";
    surface.curve_name = seeds.ir_enabled_source;
    surface.modified_by = f.db.db_user();
    surface.performed_by = f.db.db_user();
    surface.change_reason_code = "system.test";
    surface.change_commentary = "feed config test seed";
    surface.recorded_at = now;
    repo::swaption_vol_surface_feed_repository().write(ctx, surface);
    const auto surface_id = boost::uuids::to_string(surface.id);

    const auto target = [&f, &surface_id] {
        for (const auto& t : f.registry.targets(f.db.context()))
            if (t.row.candidate.feed_config_id == surface_id)
                return t;
        FAIL("the swaption surface is not a start target");
        return ores::synthetic::service::feed_start_target{};
    };

    // Each tenor is a block of its own, named for the tenor and anchored on the curve, in the
    // order the feed reads their drivers.
    const auto listed = target();
    const auto& blocks = listed.row.candidate.blocks;
    REQUIRE(blocks.size() == 2);
    CHECK(blocks[0].name == surface.source_name + "/2Y");
    CHECK(blocks[1].name == surface.source_name + "/10Y");
    for (const auto& block : blocks) {
        CHECK(block.anchor == seeds.ir_enabled_source);
        CHECK(block.segments == 2);
        CHECK(block.correlation.underlying_skew == -0.3);
    }
    // Every tenor, expiry and strike level is a point a vendor is offered.
    CHECK(listed.row.candidate.swaption_points.size() == 2 * 2 * 5);

    // A surface that no vendor views has nobody to quote it, so it is refused by name.
    const auto unviewed = listed.row.candidate.build_input({});
    CHECK_FALSE(unviewed.input.has_value());
    CHECK(unviewed.skip_reason == "Feed config has no view: " + surface_id);

    dom::swaption_vol_view view;
    view.tenant_id = f.db.tenant_id();
    view.id = uuid();
    view.party_id = test_party;
    view.feed_id = surface.id;
    view.contributor_id = contributor->id;
    view.config_id = seeds.container_id;
    view.source_name = "synthetic.test.ir.swaption.usd";
    view.enabled = true;
    view.modified_by = f.db.db_user();
    view.performed_by = f.db.db_user();
    view.change_reason_code = "system.test";
    view.change_commentary = "feed config test seed";
    view.recorded_at = now;
    repo::swaption_vol_view_repository().write(ctx, view);

    const auto viewed = target();
    REQUIRE(viewed.row.candidate.views.size() == 1);
    CHECK(viewed.row.candidate.views.begin()->second.provider_code == "demo");
    const auto outcome = viewed.row.candidate.build_input({});
    INFO(outcome.skip_reason);
    REQUIRE(outcome.input.has_value());
    const ores::synthetic::feed::feed_build_context bctx{
        .nats = f.nats, .auth_nats = f.auth_nats, .market = f.run.market_};
    const auto built = f.registry.factory().make(viewed.row.kind->kind, bctx, *outcome.input);
    REQUIRE(built != nullptr);
    CHECK(built->source_name() == surface.source_name);
    CHECK(built->kind() == ores::synthetic::feed::swaption_vol_surface_feed_kind);

    // A profile is stated in the volatility its kind quotes, so a view that names the FX row of
    // its vendor is refused when it is written, rather than quoting lognormal noise as normal
    // volatility.
    std::optional<dom::vol_contributor> fx_row;
    for (const auto& existing : repo::vol_contributor_repository().read_latest(ctx))
        if (existing.provider_code == "demo" && existing.surface_kind == "fx" &&
            existing.tenant_id == f.db.tenant_id())
            fx_row = existing;
    REQUIRE(fx_row.has_value());
    auto latest =
        repo::swaption_vol_view_repository().read_latest(ctx, boost::uuids::to_string(view.id));
    REQUIRE(latest.size() == 1);
    latest.front().contributor_id = fx_row->id;
    latest.front().change_commentary = "names the FX row of its vendor";
    CHECK_THROWS_WITH(repo::swaption_vol_view_repository().write(ctx, latest.front()),
                      Catch::Matchers::ContainsSubstring(
                          "No active vol_contributor of kind swaption found with this id"));

    // A surface follows its curve's law, so one that names no curve feed is refused.
    auto stored = repo::swaption_vol_surface_feed_repository().read_latest(ctx, surface_id);
    REQUIRE(stored.size() == 1);
    auto orphan = stored.front();
    orphan.curve_name = "synthetic.feed_config.test.ir.no_such_curve";
    orphan.change_commentary = "names no curve";
    repo::swaption_vol_surface_feed_repository().write(ctx, orphan);
    const auto refused = target().row.candidate.build_input({});
    CHECK_FALSE(refused.input.has_value());
    CHECK(refused.skip_reason ==
          "No curve feed is named synthetic.feed_config.test.ir.no_such_curve, so the swaption "
          "surface has no curve to follow");
}

TEST_CASE("a_pair_whose_calendar_holds_no_dates_is_refused_as_waiting_for_them",
          "[feed_config_handler][integration]") {
    config_fixture f;
    // The test tenant lives for the whole run, so this case owns a pair no other case writes.
    // Its convention names a calendar that no tenant holds the days of, and the range writes
    // none: the calendar is stated and not yet materialised, as before provisioning builds it.
    seed_pair_expiry_calendar(f.db,
                              "AUD/NZD",
                              "Finland",
                              std::chrono::year{2027} / std::chrono::January / 1,
                              std::chrono::year{2026} / std::chrono::January / 1);

    const auto rule = ores::refdata::service::read_pair_expiry_date_rule(f.db.context(), "AUD/NZD");

    REQUIRE_FALSE(rule.has_value());
    CHECK(rule.error().calendar_not_materialised);
    CHECK(rule.error().message.find("has no materialised dates") != std::string::npos);
}

TEST_CASE("a_pair_with_no_convention_is_refused_and_does_not_wait",
          "[feed_config_handler][integration]") {
    config_fixture f;

    const auto rule = ores::refdata::service::read_pair_expiry_date_rule(f.db.context(), "XTS/XXX");

    REQUIRE_FALSE(rule.has_value());
    CHECK_FALSE(rule.error().calendar_not_materialised);
}

TEST_CASE("a_volatility_surface_naming_no_spot_feed_is_refused_with_the_reason",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    const auto surface_id = boost::uuids::to_string(seeds.surface_enabled_id);

    // A URI names what is observed, not who observes it: the same spot URI under a provider
    // whose collection holds no such spot feed names no feed at all.
    auto ctx = f.db.context();
    auto row =
        ores::synthetic::repository::fx_vol_surface_feed_repository().read_latest(ctx, surface_id);
    REQUIRE(row.size() == 1);
    auto renamed = row.front();
    renamed.spot_provider_code = "lseg";
    renamed.change_commentary = "names a provider with no spot feed";
    ores::synthetic::repository::fx_vol_surface_feed_repository().write(ctx, renamed);

    for (const auto& target : f.registry.targets(ctx)) {
        if (target.row.candidate.feed_config_id != surface_id)
            continue;
        CHECK(target.row.candidate.inputs.spot.empty());
        const auto outcome = target.row.candidate.build_input({});
        CHECK_FALSE(outcome.input.has_value());
        CHECK(outcome.skip_reason ==
              "The surface EUR/USD names no spot feed: no collection of provider 'lseg' has a "
              "current spot feed at " +
                  renamed.spot_oresmd_uri);
        return;
    }
    FAIL("the surface feed is not a start target");
}

TEST_CASE("feed_config_reports_not_found_and_disabled_uniformly",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    const auto token = mint_token(f.db.tenant_id().to_string(),
                                  test_party,
                                  {"synthetic::fx_spot_generation_configs:read",
                                   "synthetic::ir_curve_generation_configs:read",
                                   "synthetic::fx_vol_surface_feeds:read",
                                   "synthetic::swaption_vol_surface_feeds:read",
                                   "synthetic::cap_floor_vol_surface_feeds:read",
                                   "synthetic::feeds:run"});

    const auto missing_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto not_found = send_request<start_feed_request, start_feed_response>(
        f.nats, test_start_subject, token, start_feed_request{.config_id = missing_id});
    CHECK_FALSE(not_found.success);
    CHECK(not_found.message == "Feed config not found: " + missing_id);

    const auto stop_not_found = send_request<stop_feed_request, stop_feed_response>(
        f.nats, test_stop_subject, token, stop_feed_request{.config_id = missing_id});
    CHECK_FALSE(stop_not_found.success);
    CHECK(stop_not_found.message == "Feed config not found: " + missing_id);

    // Disabled configs read the same for both kinds.
    const auto fx_disabled = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.fx_disabled_id)});
    CHECK_FALSE(fx_disabled.success);
    CHECK(fx_disabled.message ==
          "Feed config is not enabled: " + boost::uuids::to_string(seeds.fx_disabled_id));

    const auto ir_disabled = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.ir_disabled_id)});
    CHECK_FALSE(ir_disabled.success);
    CHECK(ir_disabled.message ==
          "Feed config is not enabled: " + boost::uuids::to_string(seeds.ir_disabled_id));

    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("feed_config_start_requires_the_resolved_kind_permission",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);

    // FX-only token: the IR start must be rejected at the resolved-kind
    // permission check, with no feed started.
    const auto fx_only_token = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});
    const auto ir_reply =
        f.nats.request_sync(test_start_subject,
                            ores::nats::default_wire_codec().encode(start_feed_request{
                                .config_id = boost::uuids::to_string(seeds.ir_enabled_id)}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + fx_only_token}},
                            reply_timeout());
    REQUIRE(ir_reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(ir_reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
    CHECK(f.fleet.running_count() == 0);

    // IR-only token: the FX start must be rejected the same way.
    const auto ir_only_token = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::ir_curve_generation_configs:read"});
    const auto fx_reply =
        f.nats.request_sync(test_start_subject,
                            ores::nats::default_wire_codec().encode(start_feed_request{
                                .config_id = boost::uuids::to_string(seeds.fx_enabled_id)}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + ir_only_token}},
                            reply_timeout());
    REQUIRE(fx_reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(fx_reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("feed_config_start_rejects_missing_children", "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto seeds = seed_configs(f.db, test_party);
    const auto token = mint_token(f.db.tenant_id().to_string(),
                                  test_party,
                                  {"synthetic::fx_spot_generation_configs:read",
                                   "synthetic::ir_curve_generation_configs:read",
                                   "synthetic::fx_vol_surface_feeds:read",
                                   "synthetic::swaption_vol_surface_feeds:read",
                                   "synthetic::cap_floor_vol_surface_feeds:read",
                                   "synthetic::feeds:run"});

    const auto fx_no_comps = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.fx_no_components_id)});
    CHECK_FALSE(fx_no_comps.success);
    CHECK(fx_no_comps.message == "Feed config has no GMM components: " +
                                     boost::uuids::to_string(seeds.fx_no_components_id));

    const auto ir_no_entries = send_request<start_feed_request, start_feed_response>(
        f.nats,
        test_start_subject,
        token,
        start_feed_request{.config_id = boost::uuids::to_string(seeds.ir_no_entries_id)});
    CHECK_FALSE(ir_no_entries.success);
    CHECK(ir_no_entries.message == "Feed config has no Curve Template entries: " +
                                       boost::uuids::to_string(seeds.ir_no_entries_id));

    CHECK(f.fleet.running_count() == 0);
}

TEST_CASE("feed_config_list_requires_both_permissions", "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});

    // Every kind is listed, so the gate is the same uniform pair the folder
    // cascade requires.
    const auto reply =
        f.nats.request_sync(test_list_subject,
                            ores::nats::default_wire_codec().encode(list_feeds_request{}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + token}},
                            reply_timeout());
    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}

TEST_CASE("feed_config_calibrate_writes_only_with_the_write_permissions",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto read_only = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});
    const auto send = [&](bool apply) {
        return f.nats.request_sync(test_calibrate_subject,
                                   ores::nats::default_wire_codec().encode(calibrate_request{
                                       .asset_class_code = "fx", .config_id = {}, .apply = apply}),
                                   {{std::string(ores::nats::headers::authorization),
                                     std::string(ores::nats::headers::bearer_prefix) + read_only}},
                                   reply_timeout());
    };

    const auto applied = send(true);
    REQUIRE(applied.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(applied.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");

    const auto read = send(false);
    CHECK_FALSE(read.headers.contains(std::string(ores::nats::headers::x_error)));

    // The feeds run for every tenant, so a tenant holding both writes still may not apply.
    const auto tenant_writer = mint_token(f.db.tenant_id().to_string(),
                                          test_party,
                                          {"synthetic::fx_spot_generation_configs:read",
                                           "synthetic::fx_spot_generation_configs:write",
                                           "synthetic::gmm_components:write"});
    const auto by_tenant =
        f.nats.request_sync(test_calibrate_subject,
                            ores::nats::default_wire_codec().encode(calibrate_request{
                                .asset_class_code = "fx", .config_id = {}, .apply = true}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + tenant_writer}},
                            reply_timeout());
    REQUIRE(by_tenant.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(by_tenant.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}

TEST_CASE("feed_config_calibrate_reads_a_class_with_no_fx_spot_feed_as_no_feed",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});
    const auto reply =
        f.nats.request_sync(test_calibrate_subject,
                            ores::nats::default_wire_codec().encode(calibrate_request{
                                .asset_class_code = "ir", .config_id = {}, .apply = false}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + token}},
                            reply_timeout());
    REQUIRE_FALSE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    const auto resp = ores::nats::default_wire_codec().decode<calibrate_response>(reply.data);
    REQUIRE(resp);
    // A read applies nothing, so it answers: the screen of a rate class reads its policy and its
    // curves from this answer.
    CHECK(resp->success);
    CHECK(resp->feeds.empty());
}

TEST_CASE("feed_config_calibrate_refuses_a_run_that_writes_for_a_class_with_no_fx_spot_feed",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token =
        mint_token(std::string(ores::database::service::tenant_context::system_tenant_id),
                   test_party,
                   {"synthetic::fx_spot_generation_configs:read",
                    "synthetic::fx_spot_generation_configs:write",
                    "synthetic::gmm_components:write"});
    const auto reply =
        f.nats.request_sync(test_calibrate_subject,
                            ores::nats::default_wire_codec().encode(calibrate_request{
                                .asset_class_code = "ir", .config_id = {}, .apply = true}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + token}},
                            reply_timeout());
    REQUIRE_FALSE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    const auto resp = ores::nats::default_wire_codec().decode<calibrate_response>(reply.data);
    REQUIRE(resp);
    CHECK_FALSE(resp->success);
    CHECK(resp->feeds.empty());
    CHECK(resp->message.find("class ir") != std::string::npos);
}

TEST_CASE("feed_config_calibrate_refuses_a_config_the_class_does_not_hold",
          "[feed_config_handler][integration]") {
    config_fixture f;
    const auto test_party = resolve_test_party(f.db);
    const auto token = mint_token(
        f.db.tenant_id().to_string(), test_party, {"synthetic::fx_spot_generation_configs:read"});
    const std::string missing = "00000000-0000-4000-8000-00000000c0de";
    const auto reply =
        f.nats.request_sync(test_calibrate_subject,
                            ores::nats::default_wire_codec().encode(calibrate_request{
                                .asset_class_code = "fx", .config_id = missing, .apply = false}),
                            {{std::string(ores::nats::headers::authorization),
                              std::string(ores::nats::headers::bearer_prefix) + token}},
                            reply_timeout());
    REQUIRE_FALSE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    const auto resp = ores::nats::default_wire_codec().decode<calibrate_response>(reply.data);
    REQUIRE(resp);
    CHECK_FALSE(resp->success);
    CHECK(resp->feeds.empty());
    CHECK(resp->message.find(missing) != std::string::npos);
}

TEST_CASE("a stored FX spot config is written back with every field it holds",
          "[feed_config_handler][write_of]") {
    ores::synthetic::domain::fx_spot_generation_config cfg;
    cfg.id = boost::uuids::string_generator{}("11111111-1111-4111-8111-111111111111");
    cfg.config_id = boost::uuids::string_generator{}("22222222-2222-4222-8222-222222222222");
    cfg.base_currency_code = "GBP";
    cfg.quote_currency_code = "JPY";
    cfg.source_name = "synthetic.test.gbpjpy";
    cfg.oresmd_uri = "oresmd://fx/GBP?type=quote&instrument=fx_spot&quote=rate&ccy=JPY";
    cfg.price_source = "fixing";
    cfg.calibration_window_days = 45;
    cfg.gmm_initial_price = 191.5;
    cfg.ticks_per_hour = 77;
    cfg.process_type = "arithmetic";
    cfg.enabled = false;
    cfg.auto_start = true;
    cfg.folder_id = boost::uuids::string_generator{}("33333333-3333-4333-8333-333333333333");
    cfg.asset_class_code = "fx";
    cfg.arrival_mode = "hawkes";
    cfg.branching_ratio = 0.4;
    cfg.decay = 7.0;
    cfg.sensitivity = 2.5;
    cfg.variance_model = "gjr_garch";
    cfg.variance_calibration_id =
        boost::uuids::string_generator{}("44444444-4444-4444-8444-444444444444");

    const auto w = ores::synthetic::service::write_of(cfg);
    CHECK(w.id == cfg.id);
    CHECK(w.config_id == cfg.config_id);
    CHECK(w.base_currency_code == cfg.base_currency_code);
    CHECK(w.quote_currency_code == cfg.quote_currency_code);
    CHECK(w.source_name == cfg.source_name);
    CHECK(w.oresmd_uri == cfg.oresmd_uri);
    CHECK(w.price_source == cfg.price_source);
    CHECK(w.calibration_window_days == cfg.calibration_window_days);
    CHECK(w.gmm_initial_price == cfg.gmm_initial_price);
    CHECK(w.ticks_per_hour == cfg.ticks_per_hour);
    CHECK(w.process_type == cfg.process_type);
    CHECK(w.enabled == cfg.enabled);
    CHECK(w.auto_start == cfg.auto_start);
    CHECK(w.folder_id == cfg.folder_id);
    CHECK(w.asset_class_code == cfg.asset_class_code);
    CHECK(w.arrival_mode == cfg.arrival_mode);
    CHECK(w.branching_ratio == cfg.branching_ratio);
    CHECK(w.decay == cfg.decay);
    CHECK(w.sensitivity == cfg.sensitivity);
    CHECK(w.variance_model == cfg.variance_model);
    CHECK(w.variance_calibration_id == cfg.variance_calibration_id);
    // A field the write type gains and write_of forgets compiles silently; the count keeps the
    // two in step.
    CHECK(decltype(wire_fields(std::type_identity<std::remove_cvref_t<decltype(w)>>{}))::size ==
          21);
}

TEST_CASE("a run's start states its level whether a fixing set it or the run kept it",
          "[feed_config_handler][to_wire]") {
    using ores::utility::decimal::decimal;
    ores::marketdata::domain::feed_start kept;
    kept.value = decimal::from_double(0.66).value();
    CHECK(ores::synthetic::service::to_wire(kept).value == "0.66");

    ores::marketdata::domain::feed_start fixed_with_no_record;
    CHECK(ores::synthetic::service::to_wire(fixed_with_no_record).value.empty());

    ores::marketdata::domain::feed_start from_fixing;
    from_fixing.from_fixing = true;
    from_fixing.value = decimal::from_string("1.4335").value();
    CHECK(ores::synthetic::service::to_wire(from_fixing).value == "1.4335");
}
