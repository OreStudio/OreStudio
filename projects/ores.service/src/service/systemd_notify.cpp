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
#include "ores.service/service/systemd_notify.hpp"
#include "ores.platform/environment/environment.hpp"
#include <boost/asio/local/datagram_protocol.hpp>
#include <utility>

namespace ores::service::service {

void notify_systemd_ready() noexcept {
    notify_systemd("READY=1");
}

std::string progress_status(const task_progress& p) {
    auto status = p.task + ": " + std::to_string(p.done) + "/" + std::to_string(p.total);
    if (!p.item.empty())
        status += " " + p.item;
    return status;
}

progress_hook make_systemd_progress_hook(std::chrono::seconds extension) {
    const auto extend =
        "EXTEND_TIMEOUT_USEC=" + std::to_string(std::chrono::microseconds(extension).count());
    return [extend](const task_progress& p) {
        notify_systemd("STATUS=" + progress_status(p) + "\n" + extend);
    };
}

}

// systemd only exists on Linux, and boost::asio's local (AF_UNIX) sockets
// -- which this uses instead of hand-rolled sockaddr_un/socket()/sendto()
// -- are themselves only available where BOOST_ASIO_HAS_LOCAL_SOCKETS is
// defined (POSIX, not Windows). Nothing to notify on macOS/Windows anyway
// -- notify_systemd() is a no-op there (see the header doc: "safe to
// call unconditionally").
#if defined(BOOST_ASIO_HAS_LOCAL_SOCKETS)

#    include <boost/asio/buffer.hpp>
#    include <boost/asio/io_context.hpp>
#    include <string>

namespace ores::service::service {

void notify_systemd(std::string_view message) noexcept {
    // ores::platform::environment::get_value() rather than std::getenv()
    // directly -- the latter trips -Werror=deprecated-declarations on
    // Windows Clang (MSVC STL flags it in favour of _dupenv_s).
    auto socket_path = platform::environment::environment::get_value("NOTIFY_SOCKET");
    if (!socket_path || socket_path->empty())
        return;

    try {
        std::string path = *socket_path;
        // An abstract socket address (leading '@') is written as a leading
        // NUL byte, not a literal '@' -- systemd's own convention.
        // boost::asio::local::*::endpoint copies path.size() bytes rather
        // than treating it as a NUL-terminated C string, so an embedded
        // NUL here is preserved correctly.
        if (path.front() == '@')
            path.front() = '\0';

        boost::asio::io_context io;
        boost::asio::local::datagram_protocol::socket sock(io);
        sock.open();

        sock.send_to(boost::asio::buffer(message.data(), message.size()),
                     boost::asio::local::datagram_protocol::endpoint(path));
    } catch (...) {
        // Best-effort notification; never throws (see header doc).
    }
}

}

#else

namespace ores::service::service {

void notify_systemd(std::string_view) noexcept {}

}

#endif
