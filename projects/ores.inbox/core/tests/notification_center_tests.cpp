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
#include "approval_fixture.hpp"
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.core/service/notification_center.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>

using ores::inbox::tests::seed_account;
using ores::inbox::tests::acting;

namespace {

/**
 * @brief A place of its own, so a notice of this test is a line of its own.
 *
 * The read states one line per place a notice opens, and the tests of a suite
 * share a database: a route every test names would fold their notices into one
 * line and the tests would count each other's.
 */
std::string a_place() {
    return "requests/" + boost::uuids::to_string(boost::uuids::random_generator()());
}

ores::inbox::messaging::raise_notification_request waiting_request(std::string link_route) {
    return ores::inbox::messaging::raise_notification_request{
        .kind_code = "inbox.approval_waiting",
        .link_route = std::move(link_route),
        .link_id = "",
        .arguments = {{.name = "kind", .value = "Role request"},
                      {.name = "reason", .value = "Covers, \"the\" {desk}"}},
        .account_ids = {},
        .audience_permission_code = ""};
}

}

using ores::inbox::service::notification_center;

TEST_CASE("a_raised_notification_reaches_each_recipient_with_its_values", "[notification]") {
    ores::testing::scoped_database_helper h;
    const auto raiser = seed_account(h);
    const auto reader = seed_account(h);
    notification_center center(acting(h));

    const auto me = boost::uuids::to_string(reader.id);
    const auto place = a_place();
    const auto raised =
        center.raise(waiting_request(place), {me, boost::uuids::to_string(raiser.id)}, raiser.id);
    CHECK(raised.recipient_count == 2);

    const auto page = center.mine(reader.id, false, 0, 200);
    const auto it = std::ranges::find_if(
        page.notifications, [&](const auto& n) { return n.id == raised.notification_id; });
    REQUIRE(it != page.notifications.end());
    CHECK(it->kind_code == "inbox.approval_waiting");
    CHECK(it->message_key == "notification.inbox.approval_waiting");
    CHECK(it->link_route == place);
    CHECK(it->count == 1);
    REQUIRE(it->ids.size() == 1);
    CHECK(it->ids.front() == raised.notification_id);
    CHECK_FALSE(it->read_at.has_value());
    REQUIRE(it->arguments.size() == 2);
    CHECK(it->arguments[0].name == "kind");
    CHECK(it->arguments[1].value == "Covers, \"the\" {desk}");
}

TEST_CASE("marking_read_and_clearing_move_a_person_s_own_copy", "[notification]") {
    ores::testing::scoped_database_helper h;
    const auto raiser = seed_account(h);
    const auto reader = seed_account(h);
    notification_center center(acting(h));

    const auto raised =
        center.raise(waiting_request(a_place()), {boost::uuids::to_string(reader.id)}, raiser.id);
    const auto unread_before = center.unread(reader.id);
    CHECK(unread_before >= 1);

    CHECK(center.mark_read(reader.id, {raised.notification_id}) == 1);
    CHECK(center.unread(reader.id) == unread_before - 1);
    CHECK(center.mark_read(reader.id, {raised.notification_id}) == 0);

    const auto unread_page = center.mine(reader.id, true, 0, 200);
    CHECK(std::ranges::none_of(unread_page.notifications,
                               [&](const auto& n) { return n.id == raised.notification_id; }));

    CHECK(center.clear(reader.id, {raised.notification_id}) == 1);
    const auto page = center.mine(reader.id, false, 0, 200);
    CHECK(std::ranges::none_of(page.notifications,
                               [&](const auto& n) { return n.id == raised.notification_id; }));
}

TEST_CASE("a_person_never_reads_another_person_s_copy", "[notification]") {
    ores::testing::scoped_database_helper h;
    const auto raiser = seed_account(h);
    const auto reader = seed_account(h);
    const auto other = seed_account(h);
    notification_center center(acting(h));

    const auto raised =
        center.raise(waiting_request(a_place()), {boost::uuids::to_string(reader.id)}, raiser.id);

    const auto page = center.mine(other.id, false, 0, 200);
    CHECK(std::ranges::none_of(page.notifications,
                               [&](const auto& n) { return n.id == raised.notification_id; }));
    CHECK(center.mark_read(other.id, {raised.notification_id}) == 0);
}

TEST_CASE("notices_that_open_one_place_read_as_one_line", "[notification]") {
    ores::testing::scoped_database_helper h;
    const auto raiser = seed_account(h);
    const auto reader = seed_account(h);
    notification_center center(acting(h));
    const auto me = boost::uuids::to_string(reader.id);
    const auto place = a_place();
    const auto unread_before = center.unread(reader.id);

    const auto first = center.raise(waiting_request(place), {me}, raiser.id);
    const auto second = center.raise(waiting_request(place), {me}, raiser.id);

    const auto page = center.mine(reader.id, false, 0, 200);
    const auto line = std::ranges::find_if(page.notifications,
                                           [&](const auto& n) { return n.link_route == place; });
    REQUIRE(line != page.notifications.end());
    CHECK(line->count == 2);
    CHECK(line->ids.size() == 2);
    CHECK(std::ranges::is_permutation(line->ids,
                                      std::vector<std::string>{first.notification_id,
                                                               second.notification_id}));

    // The badge counts lines, so two notices at one place add one to it.
    CHECK(center.unread(reader.id) == unread_before + 1);

    // One click reads the whole line.
    CHECK(center.mark_read(reader.id, line->ids) == 2);
    CHECK(center.unread(reader.id) == unread_before);
    const auto unread_page = center.mine(reader.id, true, 0, 200);
    CHECK(std::ranges::none_of(unread_page.notifications,
                               [&](const auto& n) { return n.link_route == place; }));
}

TEST_CASE("a_line_of_two_notices_is_read_when_its_newest_is_read", "[notification]") {
    ores::testing::scoped_database_helper h;
    const auto raiser = seed_account(h);
    const auto reader = seed_account(h);
    notification_center center(acting(h));
    const auto me = boost::uuids::to_string(reader.id);
    const auto place = a_place();

    center.raise(waiting_request(place), {me}, raiser.id);
    const auto second = center.raise(waiting_request(place), {me}, raiser.id);
    const auto unread_before = center.unread(reader.id);

    CHECK(center.mark_read(reader.id, {second.notification_id}) == 1);

    // The second notice is read and the first is not, so the line is still unread.
    const auto page = center.mine(reader.id, false, 0, 200);
    const auto line = std::ranges::find_if(page.notifications,
                                           [&](const auto& n) { return n.link_route == place; });
    REQUIRE(line != page.notifications.end());
    CHECK_FALSE(line->read_at.has_value());
    CHECK(center.unread(reader.id) == unread_before);
}
