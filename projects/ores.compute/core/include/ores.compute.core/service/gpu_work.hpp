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
#ifndef ORES_COMPUTE_SERVICE_GPU_WORK_HPP
#define ORES_COMPUTE_SERVICE_GPU_WORK_HPP

#include "ores.compute.api/domain/host.hpp"
#include "ores.compute.api/domain/node_sample.hpp"
#include "ores.compute.core/export.hpp"
#include <chrono>
#include <string>
#include <string_view>
#include <vector>

namespace ores::compute::service {

/**
 * @brief How long after its newest sample a node still counts as alive.
 */
inline constexpr std::chrono::minutes node_stale_after{5};

/**
 * @brief What the GPUs of the live nodes can do.
 */
struct grid_gpus final {
    /** @brief Whether a live node has a GPU. Every GPU prices in single precision. */
    bool any = false;
    /** @brief Whether the GPU of a live node prices in double precision. */
    bool in_double = false;
};

/**
 * @brief The GPUs of the hosts whose newest sample is recent enough for them to be alive.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT grid_gpus
live_gpus(const std::vector<domain::host>& hosts,
          const std::vector<domain::node_sample>& newest_samples,
          std::chrono::system_clock::time_point now);

/**
 * @brief Whether a platform is one whose packages price on a GPU.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT bool is_gpu_platform(std::string_view platform);

/**
 * @brief The platforms a node asks the queue for, the scarcest first.
 *
 * A node whose GPU prices in double precision also takes the work in single precision.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::vector<std::string>
node_platforms(const std::string& triplet, bool has_gpu, bool gpu_double);

/**
 * @brief The platform work waits under, given the platform of its package and its device.
 *
 * Work in double precision on a GPU waits under a platform of its own, which only a node
 * whose card has that precision asks for.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::string
queue_platform(const std::string& package_platform, std::string_view device);

/**
 * @brief The platform of the packages that serve a platform of the queue.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::string_view
package_platform(std::string_view queue_platform);

}

#endif
