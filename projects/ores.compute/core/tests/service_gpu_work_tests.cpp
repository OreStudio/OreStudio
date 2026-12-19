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
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

using namespace ores::compute::service;
using ores::compute::domain::host;
using ores::compute::domain::node_sample;

const auto now = std::chrono::system_clock::now();

host host_with(const std::string& gpu, bool gpu_double) {
    host r;
    r.id = boost::uuids::random_generator()();
    r.gpu_type = gpu;
    r.gpu_double = gpu_double;
    return r;
}

node_sample sample_of(const host& h, std::chrono::seconds age) {
    node_sample r;
    r.host_id = h.id;
    r.sampled_at = now - age;
    return r;
}

/// Whether a node takes work, as the claim matches the platforms of the two.
bool takes(const std::vector<std::string>& node, const std::string& waiting) {
    return std::ranges::find(node, waiting) != node.end();
}

}

TEST_CASE("only a live node counts as a GPU of the grid", "[service][gpu_work]") {
    const auto card = host_with("OpenCL/M/Card", true);
    const auto plain = host_with("", false);

    CHECK_FALSE(live_gpus({card}, {}, now).any);
    CHECK_FALSE(live_gpus({card}, {sample_of(card, std::chrono::seconds{301})}, now).any);
    CHECK_FALSE(live_gpus({card, plain}, {sample_of(plain, std::chrono::seconds{1})}, now).any);
    const auto live = live_gpus({card}, {sample_of(card, std::chrono::seconds{300})}, now);
    CHECK(live.any);
    CHECK(live.in_double);
}

TEST_CASE("a dead card with double precision lends it to no live card", "[service][gpu_work]") {
    const auto dead = host_with("OpenCL/M/Double", true);
    const auto live = host_with("OpenCL/M/Single", false);

    const auto gpus = live_gpus(
        {dead, live},
        {sample_of(dead, std::chrono::hours{1}), sample_of(live, std::chrono::seconds{1})},
        now);

    CHECK(gpus.any);
    CHECK_FALSE(gpus.in_double);
}

TEST_CASE("work in double precision waits where only a card that has it looks",
          "[service][gpu_work]") {
    const auto in_double = queue_platform("x64-linux-opencl", "gpu_double");
    const auto in_single = queue_platform("x64-linux-opencl", "gpu_single");
    const auto on_cpu = queue_platform("x64-linux", "gpu_double");
    const auto both = node_platforms("x64-linux", true, true);
    const auto single_only = node_platforms("x64-linux", true, false);
    const auto no_gpu = node_platforms("x64-linux", false, false);

    CHECK(takes(both, in_double));
    CHECK(takes(both, in_single));
    CHECK_FALSE(takes(single_only, in_double));
    CHECK(takes(single_only, in_single));
    CHECK_FALSE(takes(no_gpu, in_single));
    CHECK(takes(no_gpu, on_cpu));
    CHECK(both == std::vector<std::string>{in_double, in_single, "x64-linux"});
}

TEST_CASE("work in either precision runs the same package", "[service][gpu_work]") {
    CHECK(package_platform("x64-linux-opencl-fp64") == "x64-linux-opencl");
    CHECK(package_platform("x64-linux-opencl") == "x64-linux-opencl");
    CHECK(package_platform("x64-linux") == "x64-linux");
}
