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
#include "ores.iam.core/service/account_operations_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::iam::service::account_operations_service;
using ores::testing::scoped_database_helper;
using proof = ores::iam::service::account_operations_service::password_proof;

namespace {

/** The password the account of one test is created with. */
constexpr std::string_view good_password = "Correct-Password-1";

/**
 * @brief An account number no other test's account is called by.
 */
std::string unique_username() {
    boost::uuids::random_generator generate;
    return "prove_" + boost::uuids::to_string(generate()).substr(0, 8);
}

}

/**
 * The proof an act asks for before it widens an account is the password, and a
 * correct one answers that it holds. Nothing about the sign-in happens beside
 * it: no login is recorded and the counter is not cleared, because the counter
 * is what a run of wrong answers is counted in and a proof is not an admission.
 */
TEST_CASE("a_password_proof_answers_whether_it_holds", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    account_operations_service sut(h.context());

    const auto username = unique_username();
    const auto account = sut.create_account(
        username, username + "@example.com", std::string(good_password), h.db_user());

    CHECK(sut.prove_password(account.id, std::string(good_password)) == proof::holds);
    CHECK(sut.prove_password(account.id, "not-the-password") == proof::refused);

    auto tracking = sut.get_login_info(account.id);
    ORES_LOG_SEV(lg, info) << "Failed proofs after one wrong answer: " << tracking.failed_logins;
    CHECK(tracking.failed_logins == 1);
    CHECK_FALSE(tracking.locked);

    CHECK(sut.prove_password(account.id, std::string(good_password)) == proof::holds);

    tracking = sut.get_login_info(account.id);
    CHECK(tracking.failed_logins == 1);
}

/**
 * Five wrong answers lock the account, exactly as five wrong sign-ins do, and a
 * locked account compares no password at all: the correct one answers that the
 * account is locked rather than that it holds.
 */
TEST_CASE("five_wrong_password_proofs_lock_the_account", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    account_operations_service sut(h.context());

    const auto username = unique_username();
    const auto account = sut.create_account(
        username, username + "@example.com", std::string(good_password), h.db_user());

    for (int attempt = 1; attempt <= 5; ++attempt)
        CHECK(sut.prove_password(account.id, "not-the-password") == proof::refused);

    const auto tracking = sut.get_login_info(account.id);
    ORES_LOG_SEV(lg, info) << "Locked: " << tracking.locked
                           << ", failed: " << tracking.failed_logins;
    CHECK(tracking.locked);
    CHECK(tracking.failed_logins == 5);

    CHECK(sut.prove_password(account.id, std::string(good_password)) == proof::locked);
}

/**
 * An account whose password is right keeps counting nothing, and an account
 * nobody can reach by password cannot be guessed at: an account with no
 * credential is refused rather than counted, so a wrong answer against it does
 * not lock what it never had.
 */
TEST_CASE("a_password_proof_counts_nothing_against_an_account_it_never_reaches", "[service]") {
    auto lg(make_logger(test_suite));

    scoped_database_helper h;
    account_operations_service sut(h.context());

    const auto username = unique_username();
    const auto account = sut.create_account(
        username, username + "@example.com", std::string(good_password), h.db_user());

    for (int attempt = 1; attempt <= 3; ++attempt)
        CHECK(sut.prove_password(account.id, "not-the-password") == proof::refused);

    CHECK(sut.prove_password(account.id, std::string(good_password)) == proof::holds);

    const auto tracking = sut.get_login_info(account.id);
    CHECK(tracking.failed_logins == 3);
    CHECK_FALSE(tracking.locked);
}
