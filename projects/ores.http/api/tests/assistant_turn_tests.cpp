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
#include "ores.http.api/assistant/turn.hpp"
#include <catch2/catch_test_macros.hpp>
#include <future>
#include <mutex>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using namespace ores::http;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
assistant::turn_write assistant_snapshot(std::string turn, std::string answer) {
    return {.tenant_id = "t", .turn = std::move(turn), .answer = std::move(answer)};
}

assistant::turn_write assistant_settlement(std::string turn, std::string answer) {
    auto w = assistant_snapshot(std::move(turn), std::move(answer));
    w.end = assistant::turn_end::done;
    return w;
}

/// A store that keeps what it is given, and can be held shut on its first write.
struct assistant_test_store final {
    std::mutex mutex;
    std::vector<assistant::turn_write> stored;
    std::promise<void> entered;
    std::promise<void> release;
    bool hold_first = false;

    assistant::turn_writer::store take() {
        return [this, gate = release.get_future().share(), first = true](
                   const assistant::turn_write& w) mutable {
            if (first && hold_first) {
                entered.set_value();
                gate.wait();
            }
            first = false;
            const std::lock_guard lock(mutex);
            stored.push_back(w);
        };
    }
};

}

TEST_CASE("the_writer_stores_each_write_in_the_order_it_was_given", "[assistant][turn]") {
    assistant_test_store store;
    assistant::turn_writer writer(store.take());

    writer.record(assistant_snapshot("a", "one"));
    writer.flush();
    writer.record(assistant_settlement("a", "one two"));
    writer.flush();

    REQUIRE(store.stored.size() == 2);
    CHECK_FALSE(store.stored[0].end);
    CHECK(store.stored[1].end == assistant::turn_end::done);
    CHECK(store.stored[1].answer == "one two");
    CHECK(writer.dropped() == 0);
}

TEST_CASE("a_slow_store_costs_snapshots_and_never_the_record_that_settles", "[assistant][turn]") {
    assistant_test_store store;
    store.hold_first = true;
    assistant::turn_writer writer(store.take());

    writer.record(assistant_snapshot("a", "1"));
    store.entered.get_future().wait();
    for (int i = 2; i < 500; ++i)
        writer.record(assistant_snapshot("a", std::to_string(i)));
    writer.record(assistant_settlement("a", "whole"));
    writer.record(assistant_snapshot("b", "other"));
    store.release.set_value();
    writer.flush();

    REQUIRE(store.stored.size() == 4);
    CHECK(store.stored[1].answer == "499");
    CHECK(store.stored[2].answer == "whole");
    CHECK(store.stored[2].end == assistant::turn_end::done);
    CHECK(store.stored[3].turn == "b");
    CHECK(writer.dropped() == 0);
}

TEST_CASE("a_write_past_the_queues_bound_is_dropped_counted_and_reported", "[assistant][turn]") {
    assistant_test_store store;
    store.hold_first = true;
    std::mutex mutex;
    std::vector<std::string> lost;
    assistant::turn_writer writer(store.take(), [&](const std::string& turn, const std::string&) {
        const std::lock_guard lock(mutex);
        lost.push_back(turn);
    });

    writer.record(assistant_settlement("held", ""));
    store.entered.get_future().wait();
    for (std::size_t i = 0; i < assistant::turn_writer::most_queued; ++i)
        writer.record(assistant_settlement("queued-" + std::to_string(i), ""));
    writer.record(assistant_settlement("one-too-many", ""));
    store.release.set_value();
    writer.flush();

    CHECK(writer.dropped() == 1);
    CHECK(lost == std::vector<std::string>{"one-too-many"});
    CHECK(store.stored.size() == assistant::turn_writer::most_queued + 1);
}

TEST_CASE("a_store_that_fails_loses_one_write_and_the_writer_goes_on", "[assistant][turn]") {
    std::mutex mutex;
    std::vector<std::string> stored;
    std::vector<std::string> lost;
    assistant::turn_writer writer(
        [&](const assistant::turn_write& w) {
            if (w.turn == "bad")
                throw std::runtime_error("the database is away");
            const std::lock_guard lock(mutex);
            stored.push_back(w.turn);
        },
        [&](const std::string& turn, const std::string& why) {
            const std::lock_guard lock(mutex);
            lost.push_back(turn + ": " + why);
        });

    writer.record(assistant_settlement("bad", ""));
    writer.record(assistant_settlement("good", ""));
    writer.flush();

    CHECK(stored == std::vector<std::string>{"good"});
    CHECK(lost == std::vector<std::string>{"bad: the database is away"});
}

TEST_CASE("a_writer_that_stops_stores_what_it_still_holds", "[assistant][turn]") {
    assistant_test_store store;
    store.hold_first = true;
    {
        assistant::turn_writer writer(store.take());
        writer.record(assistant_settlement("a", ""));
        store.entered.get_future().wait();
        writer.record(assistant_settlement("b", ""));
        writer.record(assistant_settlement("c", ""));
        store.release.set_value();
    }
    CHECK(store.stored.size() == 3);
}
