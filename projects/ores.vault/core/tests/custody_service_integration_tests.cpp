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
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.security/crypto/sealed_box.hpp"
#include "ores.security/crypto/secret_sealer.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/convert/base64_converter.hpp"
#include "ores.vault.api/domain/consumer.hpp"
#include "ores.vault.api/messaging/custody_context.hpp"
#include "ores.vault.core/repository/consumer_repository.hpp"
#include "ores.vault.core/repository/secret_repository.hpp"
#include "ores.vault.core/repository/secret_use_repository.hpp"
#include "ores.vault.core/security/credential_source.hpp"
#include "ores.vault.core/service/custody_service.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>
#include <vector>

namespace {

using ores::security::crypto::sealed_box;
using ores::security::crypto::secret_sealer;
using ores::testing::scoped_database_helper;
using ores::utility::convert::base64_converter;
using ores::vault::repository::consumer_repository;
using ores::vault::repository::secret_repository;
using ores::vault::repository::secret_use_repository;
using ores::vault::security::key_material;
using ores::vault::service::custody_service;

const std::string secret_name = "ores.iam.provider.client_secret";
const std::string plaintext = "the-provider-client-secret";

/// A consumer name no other run has used: the database outlives one test case,
/// and a consumer's name is unique within its tenant.
std::string unique_subject() {
    boost::uuids::random_generator generate;
    return "ores.http." + boost::uuids::to_string(generate()).substr(0, 8);
}

/// A secret name no other run has used, for the same reason: a rotation walks
/// every secret of the tenant, and a constant name would let one test count
/// another's rows.
std::string unique_secret() {
    boost::uuids::random_generator generate;
    return "vault.test." + boost::uuids::to_string(generate()).substr(0, 8);
}

/// A key of the length the sealer takes, with a counter in its bytes.
std::vector<unsigned char> make_key(unsigned char seed) {
    std::vector<unsigned char> key(secret_sealer::KEY_LEN);
    for (std::size_t i = 0; i < key.size(); ++i)
        key[i] = static_cast<unsigned char>(seed + i);
    return key;
}

/// One key set, as the deployment would place it: a current version and, when
/// a rotation is under test, the version it replaced.
key_material keys_with(const std::vector<int>& versions, int current) {
    key_material keys;
    for (const auto version : versions)
        keys.key_encryption_keys.emplace(version, make_key(static_cast<unsigned char>(version)));
    keys.current_version = current;
    const auto transport = sealed_box::generate();
    keys.transport_private_key = transport.private_key;
    keys.transport_public_key = transport.public_key;
    return keys;
}

/// The account a consumer runs as, which is the value a secret's owner names.
const std::string consumer_actor = "vault.test.consumer@system.ores";

/// The system tenant, as the process that acts in it states itself.
///
/// A challenge and its redemption are recorded in the system tenant, and the
/// store refuses a row whose author is empty, so a test that reaches that far
/// names the account it acts as rather than leaning on the database.
ores::database::context system_context(const ores::database::context& ctx) {
    const auto system = ores::database::service::tenant_context::with_system_tenant(ctx);
    return system.with_tenant(system.tenant_id(), system.service_account());
}

/// Registers the consumer that may resolve the secret, with a key of its own.
///
/// The row is written through a context that names its actor, because the store
/// refuses an empty one and the test's own context carries none: a fixture that
/// leaned on whatever actor the database happened to supply passed on a fresh
/// database and failed on a used one.
sealed_box::key_pair register_consumer(const ores::database::context& ctx,
                                       const std::string& subject,
                                       const std::string& actor = consumer_actor) {
    const auto pair = sealed_box::generate();

    ores::vault::domain::consumer consumer;
    boost::uuids::random_generator generate;
    consumer.id = generate();
    consumer.tenant_id = ctx.tenant_id();
    consumer.name = subject;
    consumer.public_key = base64_converter::convert(pair.public_key);
    consumer.is_enabled = true;
    consumer.actor = actor;
    consumer.description = "the consumer under test";

    // The store's audit columns take an account that IAM knows, and it refuses
    // an empty one once a tenant holds a person, so the fixture states the
    // account this test runs as rather than leaning on that window.
    consumer.modified_by = ctx.service_account();
    consumer.performed_by = ctx.service_account();

    consumer_repository repo;
    repo.write(ctx, consumer);
    return pair;
}

/// The request context a service acts on: the tenant, and the actor the caller's
/// verified token names. The audit columns take that actor.
ores::database::context actor_context(const ores::database::context& ctx,
                                      const std::string& actor) {
    return ctx.with_tenant(ctx.tenant_id(), actor);
}

/// Seals a value the way a caller does: to the vault's transport key, under the
/// context the vault expects for a write.
std::string
seal_for_the_vault(const key_material& keys, const std::string& name, const std::string& owner) {
    return sealed_box::seal(keys.transport_public_key,
                            plaintext,
                            ores::vault::messaging::custody_context::write(name, owner));
}

}

TEST_CASE("a_secret_is_written_described_and_resolved", "[vault][custody][integration]") {
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    const auto consumer = register_consumer(ctx, subject);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);

    // The owner is the actor the context carries, which is the name IAM records
    // for the consumer's account; the key still comes from the subject's row.
    const auto owner = request.actor();
    const auto written =
        custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner));
    ORES_LOG_SEV(lg, info) << "Write answered: " << written.message;
    REQUIRE(written.success);
    CHECK(written.key_version == 1);

    const auto described = custody.describe(secret_name);
    REQUIRE(described.success);
    CHECK(described.owner == owner);
    CHECK(described.key_version == 1);
    CHECK(described.sealed_value.empty());

    const auto resolved = custody.resolve(subject, secret_name);
    REQUIRE(resolved.success);
    CHECK(resolved.key_version == 1);

    // The answer is sealed to the consumer's registered key, under the delivery
    // the vault names; the plaintext is what the caller sealed.
    const auto opened = sealed_box::open(
        consumer.private_key, resolved.sealed_value, subject + "|" + secret_name + "|1");
    CHECK(opened == plaintext);
}

TEST_CASE("a_consumer_that_does_not_own_a_secret_is_refused", "[vault][custody][integration]") {
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    const auto other = unique_subject();
    register_consumer(ctx, other);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);
    const auto owner = request.actor();
    REQUIRE(custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner))
                .success);

    // A second account, so the refusing context names an actor of its own.
    custody_service another_account(actor_context(ctx, "another.service.account"), keys);
    const auto refused = another_account.resolve(other, secret_name);
    CHECK_FALSE(refused.success);
    CHECK(refused.sealed_value.empty());

    const auto unknown = custody.resolve(subject, "a.secret.that.is.not.there");
    CHECK_FALSE(unknown.success);

    // The record is what an operator reads, so both refusals are rows in it.
    secret_use_repository uses;
    const auto rows = uses.read_latest(ctx);
    const auto recorded = [&rows](const std::string& outcome) {
        for (const auto& row : rows)
            if (row.outcome == outcome)
                return true;
        return false;
    };
    CHECK(recorded("refused_not_owner"));
    CHECK(recorded("refused_unknown_secret"));
}

TEST_CASE("a_caller_that_holds_the_resolve_permission_opens_another_consumers_secret",
          "[vault][custody][integration]") {
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    const auto broker = unique_subject();
    const auto broker_keys = register_consumer(ctx, broker);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);
    const auto owner = request.actor();
    REQUIRE(custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner))
                .success);

    // The gateway asks as itself for a person: its handler checked the person's
    // vault::secrets:resolve, so the service opens a secret the gateway does not
    // own, and seals it to the key the gateway registered.
    custody_service broker_view(actor_context(ctx, "gateway.service.account"), keys);
    const auto resolved = broker_view.resolve(broker, secret_name, true);
    INFO(resolved.message);
    REQUIRE(resolved.success);
    CHECK(resolved.key_version == 1);
    const auto opened = sealed_box::open(
        broker_keys.private_key, resolved.sealed_value, broker + "|" + secret_name + "|1");
    CHECK(opened == plaintext);
}

TEST_CASE("a_rotation_re_wraps_a_value_and_leaves_it_readable", "[vault][custody][integration]") {
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto before = keys_with({1}, 1);
    const auto subject = unique_subject();
    const auto consumer = register_consumer(ctx, subject);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service first(request, before);
    const auto owner = request.actor();
    const auto secret = unique_secret();
    REQUIRE(first.write(subject, secret, owner, seal_for_the_vault(before, secret, owner)).success);

    // The deployment has added version 2 and named it current; the rotation is
    // what moves the stored rows onto it.
    auto after = keys_with({1, 2}, 2);
    after.transport_private_key = before.transport_private_key;
    after.transport_public_key = before.transport_public_key;

    // A rotation walks every secret of the tenant that an older version sealed,
    // so what it answers is the tenant's backlog: the expectation is counted
    // from the table the rotation reads, and this test's own row is one of it.
    secret_repository repo;
    auto backlog = 0;
    for (const auto& row : repo.read_latest(ctx)) {
        if (row.key_version != 2)
            ++backlog;
    }
    REQUIRE(backlog >= 1);

    custody_service rotated(request, after);
    const auto rotation = rotated.rotate(subject);
    ORES_LOG_SEV(lg, info) << "Rotation answered: " << rotation.message;
    REQUIRE(rotation.success);
    CHECK(rotation.rotated == backlog);
    CHECK(rotation.key_version == 2);

    const auto resolved = rotated.resolve(subject, secret);
    REQUIRE(resolved.success);
    CHECK(resolved.key_version == 2);
    CHECK(sealed_box::open(consumer.private_key,
                           resolved.sealed_value,
                           subject + "|" + secret + "|2") == plaintext);
}

TEST_CASE("a_secret_answers_the_labels_it_carries", "[vault][custody][integration]") {
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    register_consumer(ctx, subject);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);
    const auto owner = request.actor();
    REQUIRE(custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner))
                .success);

    // A secret is born with no labels: what it is comes after what it holds.
    const auto unlabelled = custody.describe(secret_name);
    REQUIRE(unlabelled.success);
    CHECK(unlabelled.labels.empty());

    const auto labelled = custody.set_labels(
        subject, secret_name, {{"environment", "production"}, {"provider", "bloomberg"}});
    ORES_LOG_SEV(lg, info) << "Label answered: " << labelled.message;
    REQUIRE(labelled.success);

    const auto described = custody.describe(secret_name);
    REQUIRE(described.success);
    CHECK(described.labels.size() == 2);
    CHECK(described.labels.at("environment") == "production");
    CHECK(described.labels.at("provider") == "bloomberg");

    // The whole set is replaced, so a label the caller left out leaves the row.
    REQUIRE(custody.set_labels(subject, secret_name, {{"provider", "bloomberg"}}).success);
    const auto replaced = custody.describe(secret_name);
    CHECK(replaced.labels.size() == 1);
    CHECK(replaced.labels.count("environment") == 0);

    // A value written over the row keeps the labels, and the value it opens to
    // is the one the write stored.
    REQUIRE(custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner))
                .success);
    CHECK(custody.describe(secret_name).labels == replaced.labels);
    CHECK(custody.resolve(subject, secret_name).success);

    // An empty set clears every label.
    REQUIRE(custody.set_labels(subject, secret_name, {}).success);
    CHECK(custody.describe(secret_name).labels.empty());

    secret_use_repository uses;
    bool recorded = false;
    for (const auto& row : uses.read_latest(ctx))
        if (row.outcome == "labeled")
            recorded = true;
    CHECK(recorded);
}

TEST_CASE("labelling_a_secret_that_is_not_there_is_refused", "[vault][custody][integration]") {
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);

    custody_service custody(actor_context(ctx, "vault.test.account"), keys);
    const auto refused = custody.set_labels(
        unique_subject(), "a.secret.that.is.not.there", {{"environment", "production"}});
    CHECK_FALSE(refused.success);
    CHECK(refused.message == "No such secret in this tenant");
}

TEST_CASE("a_label_that_breaks_the_rule_is_refused", "[vault][custody][integration]") {
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    register_consumer(ctx, subject);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);
    const auto owner = request.actor();
    REQUIRE(custody.write(subject, secret_name, owner, seal_for_the_vault(keys, secret_name, owner))
                .success);

    // A key is a word: lower case, and nothing but the separators a name uses.
    const auto shouting = custody.set_labels(subject, secret_name, {{"Environment", "production"}});
    CHECK_FALSE(shouting.success);
    CHECK(shouting.message.find("A label's key") != std::string::npos);

    // A value says something.
    const auto silent = custody.set_labels(subject, secret_name, {{"environment", ""}});
    CHECK_FALSE(silent.success);
    CHECK(silent.message.find("as its value") != std::string::npos);

    // A value is a sentence, not a document.
    const auto essay =
        custody.set_labels(subject, secret_name, {{"environment", std::string(300, 'x')}});
    CHECK_FALSE(essay.success);

    // Nothing was stored by a refused act.
    CHECK(custody.describe(secret_name).labels.empty());
}

TEST_CASE("a_browse_answers_one_level_of_the_namespace", "[vault][custody][integration]") {
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    register_consumer(ctx, subject);

    const auto request = actor_context(ctx, "vault.test.account");
    custody_service custody(request, keys);
    const auto owner = request.actor();
    // The namespace is the test's own, because the database outlives one test
    // case and another run's folders would be answered by the same browse.
    const auto root = unique_subject() + "/";
    const auto server = root + "server/";
    const auto vendor = root + "vendor/";
    for (const auto& name : {server + "alpha/password",
                             server + "beta/password",
                             vendor + "bloomberg/production/api_key"}) {
        REQUIRE(custody.write(subject, name, owner, seal_for_the_vault(keys, name, owner)).success);
    }

    // The root: two folders, and no secret whose name is one segment.
    const auto top = custody.browse(root, 0, 100);
    REQUIRE(top.success);
    CHECK(top.total == 0);
    CHECK(top.secrets.empty());
    REQUIRE(top.folders.size() == 2);
    CHECK(top.folders[0].path == server);
    CHECK(top.folders[0].secrets == 2);
    CHECK(top.folders[1].path == vendor);
    CHECK(top.folders[1].secrets == 1);

    // One level down: the folders a level holds, and no secret of its own.
    const auto level = custody.browse(server, 0, 100);
    REQUIRE(level.success);
    REQUIRE(level.folders.size() == 2);
    CHECK(level.folders[0].path == server + "alpha/");
    CHECK(level.folders[1].path == server + "beta/");
    CHECK(level.secrets.empty());

    // The level a secret sits at answers it, with its labels and no value.
    const auto alpha = custody.browse(server + "alpha/", 0, 100);
    REQUIRE(alpha.success);
    CHECK(alpha.total == 1);
    CHECK(alpha.folders.empty());
    REQUIRE(alpha.secrets.size() == 1);
    CHECK(alpha.secrets[0].name == server + "alpha/password");
    CHECK(alpha.secrets[0].owner == owner);
    CHECK_FALSE(alpha.secrets[0].written_at.empty());

    // A folder that holds only folders still reports them, so a person can walk on.
    const auto bloomberg = custody.browse(vendor + "bloomberg/", 0, 100);
    REQUIRE(bloomberg.success);
    REQUIRE(bloomberg.folders.size() == 1);
    CHECK(bloomberg.folders[0].path == vendor + "bloomberg/production/");
    CHECK(bloomberg.folders[0].secrets == 1);
}

TEST_CASE("an_introduced_consumer_receives_its_own_secret", "[vault][custody][integration]") {
    using ores::vault::security::challenge_registry;
    using ores::vault::messaging::custody_context;
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto system = system_context(ctx);
    const auto keys = keys_with({1}, 1);
    const auto consumer = unique_subject();
    const auto pair = register_consumer(system, consumer);

    custody_service custody(system, keys);
    REQUIRE(custody
                .write(consumer,
                       secret_name,
                       consumer_actor,
                       seal_for_the_vault(keys, secret_name, consumer_actor))
                .success);

    challenge_registry challenges;
    const auto issued = custody.issue_challenge(challenges, consumer);
    REQUIRE(issued.success);
    CHECK_FALSE(issued.challenge_id.empty());

    // The consumer opens the nonce with its own key and answers with it.
    const auto nonce = sealed_box::open(pair.private_key,
                                        issued.sealed_value,
                                        custody_context::challenge(consumer, issued.challenge_id));
    const auto answer =
        sealed_box::seal(keys.transport_public_key,
                         nonce,
                         custody_context::credential(consumer, issued.challenge_id, secret_name));

    const auto introduced =
        custody.redeem_credential(challenges, consumer, issued.challenge_id, secret_name, answer);
    ORES_LOG_SEV(lg, info) << "Introduction answered: " << introduced.message;
    REQUIRE(introduced.success);
    CHECK(introduced.key_version == 1);

    const auto value =
        sealed_box::open(pair.private_key,
                         introduced.sealed_value,
                         custody_context::delivery(consumer, secret_name, introduced.key_version));
    CHECK(value == plaintext);
}

TEST_CASE("an_answer_is_good_once", "[vault][custody][integration]") {
    using ores::vault::security::challenge_registry;
    using ores::vault::messaging::custody_context;
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto system = system_context(ctx);
    const auto keys = keys_with({1}, 1);
    const auto consumer = unique_subject();
    const auto pair = register_consumer(system, consumer);

    custody_service custody(system, keys);
    REQUIRE(custody
                .write(consumer,
                       secret_name,
                       consumer_actor,
                       seal_for_the_vault(keys, secret_name, consumer_actor))
                .success);

    challenge_registry challenges;
    const auto issued = custody.issue_challenge(challenges, consumer);
    REQUIRE(issued.success);
    const auto nonce = sealed_box::open(pair.private_key,
                                        issued.sealed_value,
                                        custody_context::challenge(consumer, issued.challenge_id));
    const auto answer =
        sealed_box::seal(keys.transport_public_key,
                         nonce,
                         custody_context::credential(consumer, issued.challenge_id, secret_name));

    REQUIRE(
        custody.redeem_credential(challenges, consumer, issued.challenge_id, secret_name, answer)
            .success);

    // The same answer a second time finds no challenge to redeem.
    const auto replayed =
        custody.redeem_credential(challenges, consumer, issued.challenge_id, secret_name, answer);
    CHECK_FALSE(replayed.success);
    CHECK(replayed.sealed_value.empty());
}

TEST_CASE("a_consumer_cannot_redeem_another_consumers_secret", "[vault][custody][integration]") {
    using ores::vault::security::challenge_registry;
    using ores::vault::messaging::custody_context;
    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto system = system_context(ctx);
    const auto keys = keys_with({1}, 1);
    const auto other = unique_subject();

    // The consumer runs as an account the secret's owner does not name.
    const auto pair = register_consumer(system, other, "someone.else@system.ores");

    custody_service custody(system, keys);
    REQUIRE(custody
                .write(other,
                       secret_name,
                       consumer_actor,
                       seal_for_the_vault(keys, secret_name, consumer_actor))
                .success);

    challenge_registry challenges;
    const auto issued = custody.issue_challenge(challenges, other);
    REQUIRE(issued.success);

    const auto nonce = sealed_box::open(pair.private_key,
                                        issued.sealed_value,
                                        custody_context::challenge(other, issued.challenge_id));
    const auto answer =
        sealed_box::seal(keys.transport_public_key,
                         nonce,
                         custody_context::credential(other, issued.challenge_id, secret_name));

    const auto refused =
        custody.redeem_credential(challenges, other, issued.challenge_id, secret_name, answer);
    CHECK_FALSE(refused.success);
    CHECK(refused.sealed_value.empty());
}

TEST_CASE("a_challenge_answered_by_another_consumer_is_refused", "[vault][custody][integration]") {
    using ores::vault::security::challenge_registry;
    using ores::vault::messaging::custody_context;

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto system = system_context(ctx);
    const auto keys = keys_with({1}, 1);
    const auto asked = unique_subject();
    const auto other = unique_subject();
    const auto asked_pair = register_consumer(system, asked);
    register_consumer(system, other);

    custody_service custody(system, keys);
    REQUIRE(custody
                .write(asked,
                       secret_name,
                       consumer_actor,
                       seal_for_the_vault(keys, secret_name, consumer_actor))
                .success);

    challenge_registry challenges;
    const auto issued = custody.issue_challenge(challenges, asked);
    REQUIRE(issued.success);

    // The other consumer holds the nonce, because the challenge is no secret to
    // the process that could read this test's memory, but the challenge was not
    // issued to it.
    const auto nonce = sealed_box::open(asked_pair.private_key,
                                        issued.sealed_value,
                                        custody_context::challenge(asked, issued.challenge_id));
    const auto answer =
        sealed_box::seal(keys.transport_public_key,
                         nonce,
                         custody_context::credential(other, issued.challenge_id, secret_name));

    const auto refused =
        custody.redeem_credential(challenges, other, issued.challenge_id, secret_name, answer);
    CHECK_FALSE(refused.success);
    CHECK(refused.sealed_value.empty());

    // And the challenge it named is spent, so the consumer it was issued to
    // must ask again.
    const auto spent =
        custody.redeem_credential(challenges, asked, issued.challenge_id, secret_name, answer);
    CHECK_FALSE(spent.success);
}

TEST_CASE("a_deployment_provisions_a_consumer_and_the_value_it_owns",
          "[vault][custody][integration]") {
    auto lg(ores::logging::make_logger(test_suite));

    scoped_database_helper h;
    const auto& ctx = h.context();
    const auto keys = keys_with({1}, 1);
    const auto subject = unique_subject();
    const auto pair = sealed_box::generate();
    // The name every case in this file writes, so a run leaves one open version
    // of it rather than a name of its own: the rotation below counts the names
    // a tenant holds, so a name per run would grow that count.
    const auto name = secret_name;
    const auto value = "the password the deployment generated";
    const auto owner = subject + ".account";

    const auto request = actor_context(ctx, "vault.test.deployment");
    custody_service custody(request, keys);

    const auto consumer =
        custody.provision_consumer(subject, owner, base64_converter::convert(pair.public_key));
    ORES_LOG_SEV(lg, info) << "Provision answered: " << consumer.message;
    REQUIRE(consumer.success);

    const auto written = custody.provision_secret(request.actor(), name, owner, value);
    REQUIRE(written.success);
    CHECK(written.key_version == 1);

    // The value belongs to the account the deployment stated rather than to the
    // account that wrote it, so the resolve runs as that account: the token path
    // checks the caller's actor, where the bootstrap path checks the account the
    // consumer row names.
    custody_service owner_view(actor_context(ctx, owner), keys);
    const auto resolved = owner_view.resolve(subject, name);
    INFO(resolved.message);
    REQUIRE(resolved.success);

    const auto opened =
        sealed_box::open(pair.private_key,
                         resolved.sealed_value,
                         ores::vault::messaging::custody_context::delivery(subject, name, 1));
    CHECK(opened == value);
}
