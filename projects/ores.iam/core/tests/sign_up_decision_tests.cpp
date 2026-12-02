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

#include "ores.iam.core/messaging/auth_handler.hpp"
#include "ores.utility/serialization/error_code.hpp"
#include <catch2/catch_test_macros.hpp>

#include "ores.iam.core/service/account_operations_service.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

using ores::iam::service::sign_up_decision_refusal;

}

/*
 * The decision's rule, apart from the repositories that apply it. Whether the
 * parties and the roles were written is the operation's to show against a
 * database; what a decision may and may not be is stated here.
 */

TEST_CASE("a_waiting_account_is_approved_with_a_party", "[signup]") {
    CHECK_FALSE(sign_up_decision_refusal("pending", "approve", 1).has_value());
}

TEST_CASE("approving_with_no_party_is_refused", "[signup]") {
    const auto refusal = sign_up_decision_refusal("pending", "approve", 0);

    REQUIRE(refusal.has_value());
    CHECK(refusal->first == "no_party_assignment");
    CHECK_FALSE(refusal->second.empty());
}

TEST_CASE("refusing_needs_no_party", "[signup]") {
    CHECK_FALSE(sign_up_decision_refusal("pending", "refuse", 0).has_value());
}

TEST_CASE("an_account_that_is_not_waiting_cannot_be_decided", "[signup]") {
    for (const auto* status : {"active", "locked", "deleted"}) {
        const auto refusal = sign_up_decision_refusal(status, "approve", 1);
        REQUIRE(refusal.has_value());
        CHECK(refusal->first == "already_decided");
    }
}

TEST_CASE("the_verb_is_approve_or_refuse", "[signup]") {
    for (const auto* decision : {"", "Approved", "accept", "deny"}) {
        const auto refusal = sign_up_decision_refusal("pending", decision, 1);
        REQUIRE(refusal.has_value());
        CHECK(refusal->first == "invalid_request");
    }
}

TEST_CASE("the_state_is_answered_before_the_verb", "[signup]") {
    /* An account nobody waits on is not a bad request, whatever the verb says. */
    const auto refusal = sign_up_decision_refusal("active", "accept", 0);

    REQUIRE(refusal.has_value());
    CHECK(refusal->first == "already_decided");
}
