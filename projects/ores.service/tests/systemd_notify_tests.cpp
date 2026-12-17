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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.platform/environment/environment.hpp"
#include "ores.service/service/systemd_notify.hpp"
#include <boost/asio/local/datagram_protocol.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>

// The notification travels over an AF_UNIX datagram socket, which boost::asio
// exposes where BOOST_ASIO_HAS_LOCAL_SOCKETS is defined. The test fixtures also
// require POSIX paths and getpid(), so Windows cannot run them even when Boost
// exposes local sockets there.
//
// The include above is deliberately outside the guard, and deliberately first:
// the macro is defined by boost/asio's own configuration header, so a guard
// that precedes every asio include is never true and silently compiles the
// whole file away.
//
// The guard covers only the socket types and the helpers that build them. Every
// case below is declared unconditionally and skips at run time, so a platform
// without local sockets reports three skipped cases where it used to report
// nothing at all.
#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) && !defined(_WIN32)
#    include <boost/asio/buffer.hpp>
#    include <boost/asio/error.hpp>
#    include <boost/asio/io_context.hpp>
#    include <cstdio>
#    include <unistd.h>
#endif

namespace {

#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) && !defined(_WIN32)
const std::string ready_message("READY=1");

using datagram_socket = boost::asio::local::datagram_protocol::socket;
using datagram_endpoint = boost::asio::local::datagram_protocol::endpoint;
using ores::platform::environment::environment;

// Binds a receiver before the notification is sent, so the datagram is already
// queued when the blocking receive runs.
datagram_socket bind_receiver(boost::asio::io_context& io, const std::string& name) {
    datagram_socket receiver(io);
    receiver.open();
    receiver.bind(datagram_endpoint(name));
    return receiver;
}
#endif

}

// The socket name carries the process id so a leftover socket from an
// interrupted run cannot make the bind fail.
TEST_CASE("notify_systemd_ready sends READY=1 to the socket in NOTIFY_SOCKET", "[systemd_notify]") {
#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) && !defined(_WIN32)
    const std::string path("/tmp/ores.service.notify." + std::to_string(::getpid()) + ".sock");
    std::remove(path.c_str());

    boost::asio::io_context io;
    auto receiver = bind_receiver(io, path);
    environment::set_value("NOTIFY_SOCKET", path);

    ores::service::service::notify_systemd_ready();

    char buffer[16] = {};
    const auto received = receiver.receive(boost::asio::buffer(buffer));

    environment::unset_value("NOTIFY_SOCKET");
    std::remove(path.c_str());

    REQUIRE(received == ready_message.size());
    REQUIRE(std::string(buffer, received) == ready_message);
#else
    SKIP("POSIX local socket fixtures are unavailable on this platform");
#endif
}

// systemd names an abstract socket with a leading '@'; on the wire that is a
// leading NUL byte, and the notification must not go to a literal file named
// "@...".
TEST_CASE("notify_systemd_ready sends to an abstract socket named with a leading at",
          "[systemd_notify]") {
#if !defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) || defined(_WIN32)
    SKIP("POSIX local socket fixtures are unavailable on this platform");
#elif !defined(__linux__)
    // The abstract namespace is a Linux extension. macOS and the BSDs have
    // AF_UNIX pathname sockets only, and bind refuses a leading NUL, which is
    // the same reason the product never sees that spelling: systemd is the
    // only caller and it only runs on Linux.
    SKIP("abstract unix sockets are a Linux facility");
#else
    const std::string abstract_name(1, '\0');
    const std::string socket_name("ores.service.notify." + std::to_string(::getpid()));
    const std::string path = abstract_name + socket_name;

    boost::asio::io_context io;
    auto receiver = bind_receiver(io, path);
    environment::set_value("NOTIFY_SOCKET", "@" + socket_name);

    ores::service::service::notify_systemd_ready();

    char buffer[16] = {};
    const auto received = receiver.receive(boost::asio::buffer(buffer));

    environment::unset_value("NOTIFY_SOCKET");

    REQUIRE(received == ready_message.size());
    REQUIRE(std::string(buffer, received) == ready_message);
#endif
}

TEST_CASE("notify_systemd_ready stops sending once NOTIFY_SOCKET is unset", "[systemd_notify]") {
#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) && !defined(_WIN32)
    const std::string path("/tmp/ores.service.notify.none." + std::to_string(::getpid()) + ".sock");
    std::remove(path.c_str());

    boost::asio::io_context io;
    auto receiver = bind_receiver(io, path);

    // First prove the receiver reads a notification, so the silence below is
    // the unset variable and not a mis-bound socket.
    environment::set_value("NOTIFY_SOCKET", path);
    ores::service::service::notify_systemd_ready();

    char delivered[16] = {};
    REQUIRE(receiver.receive(boost::asio::buffer(delivered)) == ready_message.size());

    environment::unset_value("NOTIFY_SOCKET");
    ores::service::service::notify_systemd_ready();

    receiver.non_blocking(true);
    char silent[16] = {};
    boost::system::error_code ec;
    receiver.receive(boost::asio::buffer(silent), 0, ec);

    std::remove(path.c_str());

    // No second notification was sent, so this receive would have blocked.
    REQUIRE(ec == boost::asio::error::would_block);
#else
    SKIP("POSIX local socket fixtures are unavailable on this platform");
#endif
}

TEST_CASE("progress_status names the task, the count and the last item", "[systemd_notify]") {
    using ores::service::service::progress_status;
    using ores::service::service::task_progress;
    CHECK(
        progress_status({.task = "Building calendars", .done = 12, .total = 61, .item = "Japan"}) ==
        "Building calendars: 12/61 Japan");
    CHECK(progress_status({.task = "Loading", .done = 0, .total = 3, .item = ""}) ==
          "Loading: 0/3");
}

TEST_CASE("the systemd progress hook sets the status and extends the start timeout",
          "[systemd_notify]") {
#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS) && !defined(_WIN32)
    const std::string path("/tmp/ores.service.progress." + std::to_string(::getpid()) + ".sock");
    std::remove(path.c_str());

    boost::asio::io_context io;
    auto receiver = bind_receiver(io, path);
    environment::set_value("NOTIFY_SOCKET", path);

    const auto hook = ores::service::service::make_systemd_progress_hook(std::chrono::seconds{90});
    hook({.task = "Building calendars", .done = 2, .total = 61, .item = "Austria"});

    char buffer[128] = {};
    const auto received = receiver.receive(boost::asio::buffer(buffer));

    environment::unset_value("NOTIFY_SOCKET");
    std::remove(path.c_str());

    REQUIRE(std::string(buffer, received) ==
            "STATUS=Building calendars: 2/61 Austria\nEXTEND_TIMEOUT_USEC=90000000");
#else
    SKIP("POSIX local socket fixtures are unavailable on this platform");
#endif
}
