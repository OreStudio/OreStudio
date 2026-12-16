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
#ifndef ORES_REPORTING_API_MESSAGING_COMPOSITE_OPERATIONS_PROTOCOL_HPP
#define ORES_REPORTING_API_MESSAGING_COMPOSITE_OPERATIONS_PROTOCOL_HPP

#include "ores.reporting.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::reporting::messaging {

struct composite_member_run {
    std::string member_role;
    std::string definition_id;
    std::string definition_name;
    std::string mode;
    std::string app_version_id;
    std::string engine_version;
    std::string cut_id;
    std::string report_instance_id;

    friend bool operator==(const composite_member_run&, const composite_member_run&) = default;
};

struct resolve_members_request {
    using response_type = struct composite_members_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.resolve_members";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string definition_id;

    friend bool operator==(const resolve_members_request&,
                           const resolve_members_request&) = default;
};

struct composite_members_result {
    bool success = false;
    std::string message;
    std::vector<composite_member_run> members;

    friend bool operator==(const composite_members_result&,
                           const composite_members_result&) = default;
};

struct launch_members_request {
    using response_type = struct composite_members_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.launch_members";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string kind = "production";
    std::vector<composite_member_run> members;

    friend bool operator==(const launch_members_request&, const launch_members_request&) = default;
};

struct await_members_request {
    using response_type = struct composite_members_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.await_members";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::vector<composite_member_run> members;

    friend bool operator==(const await_members_request&, const await_members_request&) = default;
};

struct combine_members_request {
    using response_type = struct composite_members_result;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.combine_members";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string report_instance_id;
    std::string tenant_id;
    std::string correlation_id;
    std::string definition_id;
    std::vector<composite_member_run> members;

    friend bool operator==(const combine_members_request&,
                           const combine_members_request&) = default;
};

/**
 * @brief The members of composite_member_run, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<composite_member_run>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"member_role", &composite_member_run::member_role},
        ::ores::utility::codec::field{"definition_id", &composite_member_run::definition_id},
        ::ores::utility::codec::field{"definition_name", &composite_member_run::definition_name},
        ::ores::utility::codec::field{"mode", &composite_member_run::mode},
        ::ores::utility::codec::field{"app_version_id", &composite_member_run::app_version_id},
        ::ores::utility::codec::field{"engine_version", &composite_member_run::engine_version},
        ::ores::utility::codec::field{"cut_id", &composite_member_run::cut_id},
        ::ores::utility::codec::field{"report_instance_id",
                                      &composite_member_run::report_instance_id},
    };
}

/**
 * @brief The members of resolve_members_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<resolve_members_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &resolve_members_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &resolve_members_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &resolve_members_request::correlation_id},
        ::ores::utility::codec::field{"definition_id", &resolve_members_request::definition_id},
    };
}

/**
 * @brief The members of composite_members_result, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<composite_members_result>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &composite_members_result::success},
        ::ores::utility::codec::field{"message", &composite_members_result::message},
        ::ores::utility::codec::field{"members", &composite_members_result::members},
    };
}

/**
 * @brief The members of launch_members_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<launch_members_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &launch_members_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &launch_members_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &launch_members_request::correlation_id},
        ::ores::utility::codec::field{"kind", &launch_members_request::kind},
        ::ores::utility::codec::field{"members", &launch_members_request::members},
    };
}

/**
 * @brief The members of await_members_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<await_members_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &await_members_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &await_members_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &await_members_request::correlation_id},
        ::ores::utility::codec::field{"members", &await_members_request::members},
    };
}

/**
 * @brief The members of combine_members_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<combine_members_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"report_instance_id",
                                      &combine_members_request::report_instance_id},
        ::ores::utility::codec::field{"tenant_id", &combine_members_request::tenant_id},
        ::ores::utility::codec::field{"correlation_id", &combine_members_request::correlation_id},
        ::ores::utility::codec::field{"definition_id", &combine_members_request::definition_id},
        ::ores::utility::codec::field{"members", &combine_members_request::members},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::composite_member_run> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::composite_member_run& v);
    static ores::reporting::messaging::composite_member_run read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::composite_member_run& v);
    static ores::reporting::messaging::composite_member_run
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::resolve_members_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::resolve_members_request& v);
    static ores::reporting::messaging::resolve_members_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::resolve_members_request& v);
    static ores::reporting::messaging::resolve_members_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::composite_members_result> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::composite_members_result& v);
    static ores::reporting::messaging::composite_members_result read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::composite_members_result& v);
    static ores::reporting::messaging::composite_members_result
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::launch_members_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::launch_members_request& v);
    static ores::reporting::messaging::launch_members_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::launch_members_request& v);
    static ores::reporting::messaging::launch_members_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::await_members_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::await_members_request& v);
    static ores::reporting::messaging::await_members_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::await_members_request& v);
    static ores::reporting::messaging::await_members_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::combine_members_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::combine_members_request& v);
    static ores::reporting::messaging::combine_members_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::combine_members_request& v);
    static ores::reporting::messaging::combine_members_request
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
