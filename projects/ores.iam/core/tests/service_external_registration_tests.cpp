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
#include "ores.database/repository/repository_exception.hpp"
#include "ores.dq.api/domain/change_reason_constants.hpp"
#include "ores.iam.api/domain/external_identity.hpp"
#include "ores.iam.api/generators/identity_provider_generator.hpp"
#include "ores.iam.api/generators/role_generator.hpp"
#include "ores.iam.core/repository/account_credential_repository.hpp"
#include "ores.iam.core/repository/account_party_repository.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.iam.core/repository/external_identity_repository.hpp"
#include "ores.iam.core/repository/identity_provider_repository.hpp"
#include "ores.iam.core/service/account_operations_service.hpp"
#include "ores.iam.core/service/authorization_service.hpp"
#include "ores.iam.core/service/signup_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <memory>
#include <string>

using namespace ores::logging;

using ores::iam::service::account_operations_service;
using ores::iam::service::authorization_service;
using ores::iam::service::signup_destination;
using ores::iam::service::signup_service;
using ores::testing::scoped_database_helper;

namespace {

using namespace ores::iam::repository;

/**
 * @brief A local part no other case and no earlier run has used.
 *
 * The tenant the cases share is reused, and a username is unique inside it, so
 * a name that depends on what an earlier run left behind would make the case
 * fail on its second run.
 */
std::string unique_registration_name() {
    boost::uuids::random_generator generate;
    return "register" + boost::uuids::to_string(generate()).substr(0, 8);
}

/**
 * @brief An identity provider row for the tenant the test works in, so the link
 * it writes has a provider to point at.
 */
ores::iam::domain::identity_provider
make_provider(ores::utility::generation::generation_context& ctx,
              const ores::database::context& db) {
    auto provider = ores::iam::generators::generate_synthetic_identity_provider(ctx);
    // The code is unique per tenant, and one test's tenant is another's.
    boost::uuids::random_generator generate;
    provider.code = "test-provider-" + boost::uuids::to_string(generate()).substr(0, 8);
    provider.issuer = "http://provider.test";
    provider.is_enabled = true;
    identity_provider_repository repo;
    repo.write(db, provider);
    return provider;
}

/**
 * @brief A party under the tenant's system party, which is where a seeded party
 * sits: a tenant holds one root party and this is not it.
 */
boost::uuids::uuid make_party(ores::utility::generation::generation_context& ctx,
                              const ores::database::context& db,
                              const ores::utility::uuid::tenant_id& tenant_id) {
    ores::refdata::repository::party_repository repo;
    const auto parties = repo.read_latest(db);
    const auto system = std::find_if(parties.begin(), parties.end(), [&](const auto& party) {
        return party.tenant_id == tenant_id && party.party_category == "System";
    });
    REQUIRE(system != parties.end());
    auto party = ores::refdata::generators::generate_synthetic_party(ctx);
    party.change_reason_code = "system.test";
    party.parent_party_id = system->id;
    repo.write(db, party);
    return party.id;
}

/// A role in the test's tenant for a registration to hold.
boost::uuids::uuid make_role(ores::utility::generation::generation_context& ctx,
                             const ores::database::context& db) {
    auto role = ores::iam::generators::generate_synthetic_role(ctx);
    ores::iam::repository::role_repository repo;
    repo.write(db, role);
    return role.id;
}

/// The service under test, wired the way the handler wires it.
signup_service make_registration(const ores::database::context& db,
                                 std::shared_ptr<authorization_service>& auth) {
    auto flags = std::make_shared<ores::variability::service::system_settings_service>(
        db, ores::database::service::tenant_context::system_tenant_id);
    auth = std::make_shared<authorization_service>(db);
    return signup_service(db, flags, auth);
}

}

/**
 * The first sign-in through a provider registers an account rather than
 * refusing a person ORE has never seen: the account lands in the tenant the
 * context names, holds the tenant's nominated role, joins its nominated party,
 * and carries the link the pair names.
 */
TEST_CASE("a_first_sign_in_through_a_provider_registers_an_account", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    const auto local = unique_registration_name();
    const auto address = local + "@example.com";
    const auto result =
        sut.register_external_user(provider.issuer,
                                   "subject-a",
                                   provider.id,
                                   address,
                                   signup_destination{.party_id = party, .role_id = role},
                                   h.db_user(),
                                   true,
                                   false);
    ORES_LOG_SEV(lg, info) << "Registered " << result.username << " as " << result.account_status;
    REQUIRE(result.success);
    CHECK(result.account_status == "active");
    // The name is the address's local part, which is what the person is called
    // until they change it.
    CHECK(result.username == local);
    CHECK(result.party_id == party);
    CHECK(result.role_id == role);

    external_identity_repository links;
    bool linked = false;
    for (const auto& link : links.read_latest(h.context())) {
        if (link.issuer == provider.issuer && link.subject == "subject-a") {
            linked = true;
            CHECK(link.account_id == result.account_id);
            CHECK(link.email == address);
        }
    }
    CHECK(linked);

    account_party_repository parties(h.context());
    const auto joined = parties.read_latest_by_account(result.account_id);
    REQUIRE(joined.size() == 1);
    CHECK(joined.front().party_id == party);

    /*
     * The account holds no password credential at all: the provider is its way
     * in, and a row stating no hash would be a password nobody set.
     */
    account_credential_repository credentials;
    const auto held_credentials = credentials.read_latest_by_account_id(
        h.context(), boost::uuids::to_string(result.account_id), 0, 1);
    CHECK(held_credentials.empty());

    account_operations_service accounts(h.context());
    CHECK(accounts.get_login_info(result.account_id).failed_logins == 0);
}

/**
 * The name the provider stated is the account's full name, so a decider reads
 * who asks rather than an address, and a provider that stated none leaves it
 * empty rather than inventing one.
 */
TEST_CASE("a_first_sign_in_records_the_name_the_provider_stated", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());
    const signup_destination destination{.party_id = party, .role_id = role};

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    const auto named = sut.register_external_user(provider.issuer,
                                                  "subject-stated-name",
                                                  provider.id,
                                                  unique_registration_name() + "@example.com",
                                                  destination,
                                                  h.db_user(),
                                                  true,
                                                  false,
                                                  "Ada Lovelace");
    const auto unnamed = sut.register_external_user(provider.issuer,
                                                    "subject-no-stated-name",
                                                    provider.id,
                                                    unique_registration_name() + "@example.com",
                                                    destination,
                                                    h.db_user(),
                                                    true,
                                                    false);
    REQUIRE(named.success);
    REQUIRE(unnamed.success);

    account_repository accounts;
    const auto with_name =
        accounts.read_latest(h.context(), boost::uuids::to_string(named.account_id));
    const auto without_name =
        accounts.read_latest(h.context(), boost::uuids::to_string(unnamed.account_id));
    REQUIRE(with_name.size() == 1);
    REQUIRE(without_name.size() == 1);
    ORES_LOG_SEV(lg, info) << "Recorded the name " << with_name.front().full_name;
    CHECK(with_name.front().full_name == "Ada Lovelace");
    CHECK(without_name.front().full_name.empty());
}

/**
 * A callback that arrives twice registers one account and writes one link: the
 * pair names an account, so the second answer names the same one.
 */
TEST_CASE("a_second_call_for_the_same_pair_registers_nothing", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    const signup_destination destination{.party_id = party, .role_id = role};
    const auto local = unique_registration_name();
    const auto address = local + "@example.com";
    const auto first = sut.register_external_user(
        provider.issuer, "subject-b", provider.id, address, destination, h.db_user(), true, false);
    const auto second = sut.register_external_user(
        provider.issuer, "subject-b", provider.id, address, destination, h.db_user(), true, false);

    ORES_LOG_SEV(lg, info) << "First " << first.success << ", second " << second.success;
    REQUIRE(first.success);
    REQUIRE(second.success);
    CHECK(second.account_id == first.account_id);

    external_identity_repository links;
    int matching = 0;
    for (const auto& link : links.read_latest(h.context())) {
        if (link.issuer == provider.issuer && link.subject == "subject-b")
            ++matching;
    }
    CHECK(matching == 1);

    account_repository accounts;
    const auto rows = accounts.read_latest_by_username(h.context(), local);
    CHECK(rows.size() == 1);
}

/**
 * A deployment that approves accounts by hand does not refuse the person: the
 * account exists in the pending state, and the sign-in refuses it as pending.
 */
TEST_CASE("a_deployment_that_approves_by_hand_leaves_the_account_waiting", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    const auto result =
        sut.register_external_user(provider.issuer,
                                   "subject-waiting",
                                   provider.id,
                                   "waiting@example.com",
                                   signup_destination{.party_id = party, .role_id = role},
                                   h.db_user(),
                                   true,
                                   true);
    ORES_LOG_SEV(lg, info) << "Registered in state " << result.account_status;
    REQUIRE(result.success);
    CHECK(result.account_status == "pending");
}

/**
 * A door that does not accept registrations refuses the person, and says which
 * door it is: the code is the form's own, so a screen says the same thing
 * however the person arrived.
 */
TEST_CASE("a_closed_door_refuses_a_first_sign_in", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    const auto result =
        sut.register_external_user(provider.issuer,
                                   "subject-closed",
                                   provider.id,
                                   "closed@example.com",
                                   signup_destination{.party_id = party, .role_id = role},
                                   h.db_user(),
                                   false,
                                   false);
    ORES_LOG_SEV(lg, info) << "Refused as "
                           << ores::utility::serialization::to_string(result.error_code);
    CHECK_FALSE(result.success);
    CHECK(result.error_code == ores::utility::serialization::error_code::signup_disabled);
}

/**
 * The username is derived from the address's local part, made safe and made
 * unique. A local part that yields nothing is =person=, a character that is no
 * part of a username becomes a dot, and a name already taken is numbered, so two
 * people whose addresses derive the same name both register.
 */
TEST_CASE("a_derived_username_is_safe_and_unique", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);
    const signup_destination destination{.party_id = party, .role_id = role};

    // The tenant the cases share keeps what earlier runs left, so the base of
    // the name is unique and the suffix is what the case asserts.
    const auto base = unique_registration_name();
    const auto plain = sut.register_external_user(provider.issuer,
                                                  "subject-bob-a",
                                                  provider.id,
                                                  base + "@one.example",
                                                  destination,
                                                  h.db_user(),
                                                  true,
                                                  false);
    REQUIRE(plain.success);
    CHECK(plain.username == base);

    const auto numbered = sut.register_external_user(provider.issuer,
                                                     "subject-bob-b",
                                                     provider.id,
                                                     base + "@two.example",
                                                     destination,
                                                     h.db_user(),
                                                     true,
                                                     false);
    REQUIRE(numbered.success);
    CHECK(numbered.username == base + "2");

    const auto dotted = sut.register_external_user(provider.issuer,
                                                   "subject-dots",
                                                   provider.id,
                                                   ".kate.smith.@example.com",
                                                   destination,
                                                   h.db_user(),
                                                   true,
                                                   false);
    REQUIRE(dotted.success);
    CHECK(dotted.username == "kate.smith");

    const auto unnamed = sut.register_external_user(provider.issuer,
                                                    "subject-unnamed",
                                                    provider.id,
                                                    "...@example.com",
                                                    destination,
                                                    h.db_user(),
                                                    true,
                                                    false);
    ORES_LOG_SEV(lg, info) << "A local part that yields nothing is called " << unnamed.username;
    REQUIRE(unnamed.success);
    // The tenant these cases share already holds a =person=, so the name is
    // numbered: the derivation is =person= and what follows it is digits.
    CHECK(unnamed.username.starts_with("person"));
    const auto suffix = unnamed.username.substr(6);
    const auto numbered_only =
        suffix.empty() || suffix.find_first_not_of("0123456789") == std::string::npos;
    CHECK(numbered_only);

    const auto unspeakable = sut.register_external_user(provider.issuer,
                                                        "subject-unspeakable",
                                                        provider.id,
                                                        "b\u00f6b@example.com",
                                                        destination,
                                                        h.db_user(),
                                                        true,
                                                        false);
    REQUIRE(unspeakable.success);
    CHECK(unspeakable.username == "b.b");

    const auto run = sut.register_external_user(provider.issuer,
                                                "subject-dot-run",
                                                provider.id,
                                                "double..dot@example.com",
                                                destination,
                                                h.db_user(),
                                                true,
                                                false);
    REQUIRE(run.success);
    CHECK(run.username == "double.dot");
}

/**
 * A provider that states no address registers nothing: an account is written
 * under an address, and one that is not an address is refused before anything
 * else about the person is read.
 */
TEST_CASE("a_registration_without_an_address_registers_nothing", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);
    const signup_destination destination{.party_id = party, .role_id = role};

    for (const auto* address : {"", "no-at-sign", "name@"}) {
        const auto result = sut.register_external_user(provider.issuer,
                                                       "subject-no-address",
                                                       provider.id,
                                                       address,
                                                       destination,
                                                       h.db_user(),
                                                       true,
                                                       false);
        ORES_LOG_SEV(lg, info) << "Address '" << address << "' refused as " << result.error_message;
        CHECK_FALSE(result.success);
        CHECK(result.error_code == ores::utility::serialization::error_code::invalid_request);
    }

    external_identity_repository links;
    for (const auto& link : links.read_latest(h.context())) {
        if (link.subject == "subject-no-address")
            FAIL("nothing may be linked for a registration with no address");
    }
}

/**
 * The pair is the link's natural key, and the store's refusal is what the
 * sign-in's race path keys on: the exception carries the SQLSTATE of a unique
 * violation, not only a sentence, so two callbacks that both wrote can be told
 * from a database that could not be reached.
 */
TEST_CASE("a_link_the_pair_already_holds_is_refused_as_a_unique_violation", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);
    const auto first =
        sut.register_external_user(provider.issuer,
                                   "subject-duplicate",
                                   provider.id,
                                   unique_registration_name() + "@example.com",
                                   signup_destination{.party_id = party, .role_id = role},
                                   h.db_user(),
                                   true,
                                   false);
    REQUIRE(first.success);

    domain::external_identity duplicate;
    duplicate.version = 0;
    duplicate.id = boost::uuids::random_generator()();
    duplicate.tenant_id = h.tenant_id();
    duplicate.issuer = provider.issuer;
    duplicate.subject = "subject-duplicate";
    duplicate.account_id = first.account_id;
    duplicate.identity_provider_id = provider.id;
    duplicate.email = "duplicate@example.com";
    duplicate.email_verified = true;
    duplicate.linked_at = std::chrono::system_clock::now();
    duplicate.modified_by = h.db_user();
    duplicate.performed_by = h.db_user();
    duplicate.change_reason_code = "system.test";

    external_identity_repository links;
    try {
        links.write(h.context(), duplicate);
        FAIL("the store may not hold two links for one pair");
    } catch (const ores::database::repository::repository_exception& e) {
        ORES_LOG_SEV(lg, info) << "Refused with " << e.sqlstate() << ": " << e.what();
        CHECK(e.sqlstate() == "23505");
    }
}

/**
 * The address is evidence and not an identity: a person whose address already
 * has an account here is refused rather than attached to it, and the sentence
 * names the way in that person does have.
 */
TEST_CASE("an_address_that_already_has_an_account_registers_nothing", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    const auto provider = make_provider(ctx, h.context());
    const auto party = make_party(ctx, h.context(), h.tenant_id());
    const auto role = make_role(ctx, h.context());

    std::shared_ptr<authorization_service> auth;
    auto sut = make_registration(h.context(), auth);

    account_operations_service accounts(h.context());
    const auto existing =
        accounts.create_account("holder", "holder@example.com", "Correct-Password-1", h.db_user());

    const auto result =
        sut.register_external_user(provider.issuer,
                                   "subject-holder",
                                   provider.id,
                                   "holder@example.com",
                                   signup_destination{.party_id = party, .role_id = role},
                                   h.db_user(),
                                   true,
                                   false);
    ORES_LOG_SEV(lg, info) << "Refused with " << result.error_message;
    CHECK_FALSE(result.success);
    CHECK(result.error_code == ores::utility::serialization::error_code::email_taken);

    external_identity_repository links;
    for (const auto& link : links.read_latest(h.context())) {
        if (link.subject == "subject-holder")
            FAIL("nothing may be linked for a refused registration");
    }
    account_repository repo;
    CHECK(repo.read_latest_by_username(h.context(), "holder").front().id == existing.id);
}
