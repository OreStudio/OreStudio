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
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_COMPUTE_API_MESSAGING_APP_VERSION_RESOLUTION_PROTOCOL_HPP
#define ORES_COMPUTE_API_MESSAGING_APP_VERSION_RESOLUTION_PROTOCOL_HPP

#include "ores.compute.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::compute::messaging {

/**
 * @brief Asks which app version a run executes.
 */
struct resolve_app_version_request {
    using response_type = struct resolve_app_version_response;
    static constexpr std::string_view nats_subject = "compute.v1.ops.resolve_app_version";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The app version the run itself pins, empty when it pins none.
     */
    std::string run_pin_id = "";
    /**
     * @brief The app version the run's report pins, empty when it pins none.
     */
    std::string definition_pin_id = "";
    /**
     * @brief The app whose defaults a run that pins nothing takes, empty for ORE.
     */
    std::string app_id = "";
    /**
     * @brief The device the run or its report states: cpu, gpu_double or gpu_single,
     * or empty when neither states one. A build that cannot serve it is refused.
     */
    std::string device = "";
    /**
     * @brief The device the system prefers, empty for cpu. A pinned build that cannot
     * serve it keeps its own device.
     */
    std::string preferred_device = "";

    friend bool operator==(const resolve_app_version_request&,
                           const resolve_app_version_request&) = default;
};

/**
 * @brief The app version the run executes, or why none could be chosen.
 */
struct resolve_app_version_response {
    bool success = false;
    /**
     * @brief Why no version was chosen, empty on success.
     */
    std::string message = "";
    std::string app_version_id = "";
    std::string app_id = "";
    std::string engine_version = "";
    std::string wrapper_version = "";
    /**
     * @brief What chose the version: run_pin, definition_pin, tenant_default or
     * platform_default.
     */
    std::string source = "";
    /**
     * @brief The device the run prices on: cpu, gpu_double or gpu_single.
     */
    std::string device = "";

    friend bool operator==(const resolve_app_version_response&,
                           const resolve_app_version_response&) = default;
};

/**
 * @brief The members of resolve_app_version_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_app_version_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"run_pin_id", &resolve_app_version_request::run_pin_id},
        ::ores::utility::codec::field{"definition_pin_id",
                                      &resolve_app_version_request::definition_pin_id},
        ::ores::utility::codec::field{"app_id", &resolve_app_version_request::app_id},
        ::ores::utility::codec::field{"device", &resolve_app_version_request::device},
        ::ores::utility::codec::field{"preferred_device",
                                      &resolve_app_version_request::preferred_device},
    };
}

/**
 * @brief The members of resolve_app_version_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_app_version_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &resolve_app_version_response::success},
        ::ores::utility::codec::field{"message", &resolve_app_version_response::message},
        ::ores::utility::codec::field{"app_version_id",
                                      &resolve_app_version_response::app_version_id},
        ::ores::utility::codec::field{"app_id", &resolve_app_version_response::app_id},
        ::ores::utility::codec::field{"engine_version",
                                      &resolve_app_version_response::engine_version},
        ::ores::utility::codec::field{"wrapper_version",
                                      &resolve_app_version_response::wrapper_version},
        ::ores::utility::codec::field{"source", &resolve_app_version_response::source},
        ::ores::utility::codec::field{"device", &resolve_app_version_response::device},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::resolve_app_version_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::resolve_app_version_request& v);
    static ores::compute::messaging::resolve_app_version_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::resolve_app_version_request& v);
    static ores::compute::messaging::resolve_app_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::resolve_app_version_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::resolve_app_version_response& v);
    static ores::compute::messaging::resolve_app_version_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::compute::messaging::resolve_app_version_response& v);
    static ores::compute::messaging::resolve_app_version_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
