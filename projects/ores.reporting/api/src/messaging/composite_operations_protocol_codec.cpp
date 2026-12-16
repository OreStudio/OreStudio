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
 * Template: cpp_protocol_codec.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.reporting.api/messaging/composite_operations_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::reporting::messaging::composite_member_run>::write_json(
    const ores::reporting::messaging::composite_member_run& v) {
    return object::write_json(v);
}

ores::reporting::messaging::composite_member_run
wire_traits<ores::reporting::messaging::composite_member_run>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::composite_member_run>(text);
}

std::string wire_traits<ores::reporting::messaging::composite_member_run>::write_msgpack(
    const ores::reporting::messaging::composite_member_run& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::composite_member_run
wire_traits<ores::reporting::messaging::composite_member_run>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::composite_member_run>(data);
}

std::string wire_traits<ores::reporting::messaging::resolve_members_request>::write_json(
    const ores::reporting::messaging::resolve_members_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::resolve_members_request
wire_traits<ores::reporting::messaging::resolve_members_request>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::resolve_members_request>(text);
}

std::string wire_traits<ores::reporting::messaging::resolve_members_request>::write_msgpack(
    const ores::reporting::messaging::resolve_members_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::resolve_members_request
wire_traits<ores::reporting::messaging::resolve_members_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::resolve_members_request>(data);
}

std::string wire_traits<ores::reporting::messaging::composite_members_result>::write_json(
    const ores::reporting::messaging::composite_members_result& v) {
    return object::write_json(v);
}

ores::reporting::messaging::composite_members_result
wire_traits<ores::reporting::messaging::composite_members_result>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::composite_members_result>(text);
}

std::string wire_traits<ores::reporting::messaging::composite_members_result>::write_msgpack(
    const ores::reporting::messaging::composite_members_result& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::composite_members_result
wire_traits<ores::reporting::messaging::composite_members_result>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::composite_members_result>(data);
}

std::string wire_traits<ores::reporting::messaging::launch_members_request>::write_json(
    const ores::reporting::messaging::launch_members_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::launch_members_request
wire_traits<ores::reporting::messaging::launch_members_request>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::launch_members_request>(text);
}

std::string wire_traits<ores::reporting::messaging::launch_members_request>::write_msgpack(
    const ores::reporting::messaging::launch_members_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::launch_members_request
wire_traits<ores::reporting::messaging::launch_members_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::launch_members_request>(data);
}

std::string wire_traits<ores::reporting::messaging::await_members_request>::write_json(
    const ores::reporting::messaging::await_members_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::await_members_request
wire_traits<ores::reporting::messaging::await_members_request>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::await_members_request>(text);
}

std::string wire_traits<ores::reporting::messaging::await_members_request>::write_msgpack(
    const ores::reporting::messaging::await_members_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::await_members_request
wire_traits<ores::reporting::messaging::await_members_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::await_members_request>(data);
}

std::string wire_traits<ores::reporting::messaging::combine_members_request>::write_json(
    const ores::reporting::messaging::combine_members_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::combine_members_request
wire_traits<ores::reporting::messaging::combine_members_request>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::combine_members_request>(text);
}

std::string wire_traits<ores::reporting::messaging::combine_members_request>::write_msgpack(
    const ores::reporting::messaging::combine_members_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::combine_members_request
wire_traits<ores::reporting::messaging::combine_members_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::combine_members_request>(data);
}

}
