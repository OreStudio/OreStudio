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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_options_header.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_COMPUTE_WRAPPER_CONFIG_OPTIONS_HPP
#define ORES_COMPUTE_WRAPPER_CONFIG_OPTIONS_HPP

#include "ores.logging/logging_options.hpp"
#include "ores.nats/config/nats_options.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <cstdint>
#include <iosfwd>
#include <optional>
#include <string>
#include <tuple>

namespace ores::compute::wrapper::config {

/**
 * @brief All of the configuration options required by the wrapper.
 */
struct options final {
    /**
     * @brief Configuration options related to logging, if any.
     */
    std::optional<ores::logging::logging_options> logging;
    /**
     * @brief Configuration related to NATS transport.
     */
    ores::nats::config::nats_options nats;
    /**
     * @brief UUID of this node's host record in the compute service.
     */
    std::string host_id;
    /**
     * @brief Tenant identifier; determines which JetStream work queue to subscribe to.
     */
    std::string tenant_id;
    /**
     * @brief Directory used for package cache and per-job scratch space.
     */
    std::string work_dir;
    /**
     * @brief Directory for the engine package cache.
     *
     * Empty means the packages directory under the work directory. Wrappers on
     * one host point this at one directory, so that one of them downloads each
     * package and the rest wait for it.
     */
    std::string package_dir;
    /**
     * @brief The OpenCL device this node prices on, as ORE names it, or empty when it has none.
     *
     * ORE names a device platform/vendor/card, such as OpenCL/NVIDIA CUDA/NVIDIA
     * GeForce RTX 2080 Ti, and fails on a name it does not find. Only one node on a
     * computer should be given a card, because each job loads its own program and data
     * onto it.
     */
    std::string opencl_device;
    /**
     * @brief Interval in seconds between heartbeat messages while a job is running.
     */
    std::uint32_t heartbeat_interval_seconds{30};
    /**
     * @brief Seconds between requests for work while the node is idle and hears no notice.
     *
     * The service rings a doorbell when it queues work, so an idle node asks at once. The
     * poll is the fallback for a notice that was lost, and it is spread by jitter.
     */
    std::uint32_t claim_poll_seconds{5};
    /**
     * @brief Interval in seconds between telemetry node-sample publishes.
     *
     * Set to 0 to disable telemetry publishing entirely.
     */
    std::uint32_t telemetry_interval_seconds{30};
    /**
     * @brief Base URL of the HTTP server for file transfers (e.g. http://localhost:8080).
     *
     * The wrapper appends compute API paths to this URL when downloading inputs
     * and uploading outputs. If empty, URI fields from work assignments are used as-is.
     */
    std::string http_base_url;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<options>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"logging", &options::logging},
        ::ores::utility::codec::field{"nats", &options::nats},
        ::ores::utility::codec::field{"host_id", &options::host_id},
        ::ores::utility::codec::field{"tenant_id", &options::tenant_id},
        ::ores::utility::codec::field{"work_dir", &options::work_dir},
        ::ores::utility::codec::field{"package_dir", &options::package_dir},
        ::ores::utility::codec::field{"opencl_device", &options::opencl_device},
        ::ores::utility::codec::field{"heartbeat_interval_seconds",
                                      &options::heartbeat_interval_seconds},
        ::ores::utility::codec::field{"claim_poll_seconds", &options::claim_poll_seconds},
        ::ores::utility::codec::field{"telemetry_interval_seconds",
                                      &options::telemetry_interval_seconds},
        ::ores::utility::codec::field{"http_base_url", &options::http_base_url},
    };
}

static_assert(::ores::utility::codec::names_every_member<options>(),
              "options has a member its wire shape does not name");

std::ostream& operator<<(std::ostream& s, const options& v);


}

#endif
