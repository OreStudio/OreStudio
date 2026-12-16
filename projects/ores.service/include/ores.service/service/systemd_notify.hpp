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
#ifndef ORES_SERVICE_SERVICE_SYSTEMD_NOTIFY_HPP
#define ORES_SERVICE_SERVICE_SYSTEMD_NOTIFY_HPP

#include "ores.service/export.hpp"
#include <chrono>
#include <cstddef>
#include <functional>
#include <string>
#include <string_view>

namespace ores::service::service {

/**
 * @brief Sends one sd_notify(3) message, such as "READY=1" or
 * "STATUS=...", if running under systemd.
 *
 * Several assignments may travel in one message, separated by newlines. A
 * no-op when $NOTIFY_SOCKET is unset. Safe to call unconditionally; never
 * throws.
 */
ORES_SERVICE_EXPORT void notify_systemd(std::string_view message) noexcept;

/**
 * @brief Tells systemd this process is ready, if running under it.
 *
 * Implements the sd_notify(3) wire protocol directly (a single
 * "READY=1" datagram to the AF_UNIX socket named by $NOTIFY_SOCKET)
 * rather than linking libsystemd, since this one message is all any
 * caller needs. A no-op when $NOTIFY_SOCKET is unset -- e.g. running
 * outside systemd entirely, or under podman (its own --sdnotify=healthy
 * uses the container's HEALTHCHECK instead, not this path). Safe to
 * call unconditionally; never throws.
 */
ORES_SERVICE_EXPORT void notify_systemd_ready() noexcept;

/**
 * @brief How far a long task has come: which task, how many of its items are
 * done out of how many, and the item it finished last.
 */
struct task_progress {
    std::string task;
    std::size_t done = 0;
    std::size_t total = 0;
    std::string item;
};

/**
 * @brief Called by a long task each time it finishes an item.
 *
 * A task takes a hook rather than knowing who watches it, so the task stays
 * the same whether the watcher is systemd, a log or nothing.
 */
using progress_hook = std::function<void(const task_progress&)>;

/**
 * @brief The status line systemd shows for a task's progress, as
 * "<task>: <done>/<total> <item>".
 */
[[nodiscard]] ORES_SERVICE_EXPORT std::string progress_status(const task_progress& p);

/**
 * @brief A hook that reports each step of a long task to systemd.
 *
 * Each report sets the unit's status line and moves the start timeout to
 * @p extension from now. A unit of Type=notify is stopped when its start
 * passes TimeoutStartSec, so a task that runs before READY=1 and reports
 * each item can take as long as it needs while it moves, and is still stopped
 * once it goes quiet for longer than @p extension. Outside systemd the hook
 * sends nothing.
 */
[[nodiscard]] ORES_SERVICE_EXPORT progress_hook
make_systemd_progress_hook(std::chrono::seconds extension);

}

#endif
