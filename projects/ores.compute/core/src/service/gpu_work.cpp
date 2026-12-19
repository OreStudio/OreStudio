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
#include "ores.compute.core/service/gpu_work.hpp"
#include "ores.reporting.api/domain/run_device.hpp"
#include <algorithm>

namespace ores::compute::service {

namespace {

constexpr std::string_view gpu_suffix = "-opencl";
constexpr std::string_view double_suffix = "-fp64";

}

grid_gpus live_gpus(const std::vector<domain::host>& hosts,
                    const std::vector<domain::node_sample>& newest_samples,
                    std::chrono::system_clock::time_point now) {
    grid_gpus r;
    for (const auto& host : hosts) {
        if (host.gpu_type.empty())
            continue;
        const auto sample =
            std::ranges::find(newest_samples, host.id, &domain::node_sample::host_id);
        if (sample == newest_samples.end() || now - sample->sampled_at > node_stale_after)
            continue;
        r.any = true;
        r.in_double = r.in_double || host.gpu_double;
    }
    return r;
}

bool is_gpu_platform(std::string_view platform) {
    return platform.ends_with(gpu_suffix);
}

std::vector<std::string> node_platforms(const std::string& triplet, bool has_gpu, bool gpu_double) {
    std::vector<std::string> r;
    const auto gpu = triplet + std::string(gpu_suffix);
    if (has_gpu && gpu_double)
        r.push_back(gpu + std::string(double_suffix));
    if (has_gpu)
        r.push_back(gpu);
    r.push_back(triplet);
    return r;
}

std::string queue_platform(const std::string& package_platform, std::string_view device) {
    using reporting::domain::run_device;
    if (is_gpu_platform(package_platform) && device == to_code(run_device::gpu_double))
        return package_platform + std::string(double_suffix);
    return package_platform;
}

std::string_view package_platform(std::string_view queue_platform) {
    if (queue_platform.ends_with(double_suffix))
        queue_platform.remove_suffix(double_suffix.size());
    return queue_platform;
}

}
