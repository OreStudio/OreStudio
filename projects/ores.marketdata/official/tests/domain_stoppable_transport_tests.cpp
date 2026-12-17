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
#include "ores.marketdata.official/domain/stoppable_transport.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using namespace ores::marketdata::official::domain;
namespace net = ores::http::client::net;

/// A transport that answers every read and records the addresses it was asked for.
class counting_transport final : public net::transport {
public:
    std::vector<std::string> asked;

    std::expected<net::response, net::failure> get(std::string_view url,
                                                   const net::request_limits&) override {
        asked.emplace_back(url);
        return net::response{200, "text/plain", "ok"};
    }
};

}

TEST_CASE("a_transport_that_is_not_stopping_passes_a_read_on", "[domain][stoppable_transport]") {
    counting_transport inner;
    stoppable_transport sut(inner);

    const auto out = sut.get("https://x/a");

    REQUIRE(out.has_value());
    CHECK(out->body == "ok");
    CHECK(inner.asked == std::vector<std::string>{"https://x/a"});
}

TEST_CASE("a_stopping_transport_refuses_a_read_and_asks_no_publisher",
          "[domain][stoppable_transport]") {
    counting_transport inner;
    stoppable_transport sut(inner);
    sut.stop();

    const auto read = sut.get("https://x/a?api_key=secret");
    const auto sent = sut.post("https://x/b", "text/plain", "body");

    REQUIRE_FALSE(read.has_value());
    CHECK(read.error().message.contains("the process is stopping"));
    CHECK_FALSE(read.error().message.contains("secret"));
    REQUIRE_FALSE(sent.has_value());
    CHECK(inner.asked.empty());
}
