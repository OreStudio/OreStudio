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
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::marketdata::messaging::curve_family_member>::write_json(
    const ores::marketdata::messaging::curve_family_member& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::curve_family_member
wire_traits<ores::marketdata::messaging::curve_family_member>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::curve_family_member>(text);
}

std::string wire_traits<ores::marketdata::messaging::curve_family_member>::write_msgpack(
    const ores::marketdata::messaging::curve_family_member& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::curve_family_member
wire_traits<ores::marketdata::messaging::curve_family_member>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::curve_family_member>(data);
}

std::string wire_traits<ores::marketdata::messaging::curve_family>::write_json(
    const ores::marketdata::messaging::curve_family& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::curve_family
wire_traits<ores::marketdata::messaging::curve_family>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::curve_family>(text);
}

std::string wire_traits<ores::marketdata::messaging::curve_family>::write_msgpack(
    const ores::marketdata::messaging::curve_family& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::curve_family
wire_traits<ores::marketdata::messaging::curve_family>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::curve_family>(data);
}

std::string wire_traits<ores::marketdata::messaging::curve_family_edge>::write_json(
    const ores::marketdata::messaging::curve_family_edge& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::curve_family_edge
wire_traits<ores::marketdata::messaging::curve_family_edge>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::curve_family_edge>(text);
}

std::string wire_traits<ores::marketdata::messaging::curve_family_edge>::write_msgpack(
    const ores::marketdata::messaging::curve_family_edge& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::curve_family_edge
wire_traits<ores::marketdata::messaging::curve_family_edge>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::curve_family_edge>(data);
}

std::string wire_traits<ores::marketdata::messaging::curve_family_build_outcome>::write_json(
    const ores::marketdata::messaging::curve_family_build_outcome& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::curve_family_build_outcome
wire_traits<ores::marketdata::messaging::curve_family_build_outcome>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::curve_family_build_outcome>(text);
}

std::string wire_traits<ores::marketdata::messaging::curve_family_build_outcome>::write_msgpack(
    const ores::marketdata::messaging::curve_family_build_outcome& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::curve_family_build_outcome
wire_traits<ores::marketdata::messaging::curve_family_build_outcome>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::curve_family_build_outcome>(data);
}

std::string
wire_traits<ores::marketdata::messaging::get_currency_curve_families_request>::write_json(
    const ores::marketdata::messaging::get_currency_curve_families_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::get_currency_curve_families_request
wire_traits<ores::marketdata::messaging::get_currency_curve_families_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::get_currency_curve_families_request>(
        text);
}

std::string
wire_traits<ores::marketdata::messaging::get_currency_curve_families_request>::write_msgpack(
    const ores::marketdata::messaging::get_currency_curve_families_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::get_currency_curve_families_request
wire_traits<ores::marketdata::messaging::get_currency_curve_families_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::get_currency_curve_families_request>(
        data);
}

std::string
wire_traits<ores::marketdata::messaging::get_currency_curve_families_response>::write_json(
    const ores::marketdata::messaging::get_currency_curve_families_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::get_currency_curve_families_response
wire_traits<ores::marketdata::messaging::get_currency_curve_families_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::get_currency_curve_families_response>(
        text);
}

std::string
wire_traits<ores::marketdata::messaging::get_currency_curve_families_response>::write_msgpack(
    const ores::marketdata::messaging::get_currency_curve_families_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::get_currency_curve_families_response
wire_traits<ores::marketdata::messaging::get_currency_curve_families_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::get_currency_curve_families_response>(
        data);
}

std::string wire_traits<ores::marketdata::messaging::build_curve_family_request>::write_json(
    const ores::marketdata::messaging::build_curve_family_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::build_curve_family_request
wire_traits<ores::marketdata::messaging::build_curve_family_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::build_curve_family_request>(text);
}

std::string wire_traits<ores::marketdata::messaging::build_curve_family_request>::write_msgpack(
    const ores::marketdata::messaging::build_curve_family_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::build_curve_family_request
wire_traits<ores::marketdata::messaging::build_curve_family_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::build_curve_family_request>(data);
}

std::string wire_traits<ores::marketdata::messaging::build_curve_family_response>::write_json(
    const ores::marketdata::messaging::build_curve_family_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::build_curve_family_response
wire_traits<ores::marketdata::messaging::build_curve_family_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::build_curve_family_response>(text);
}

std::string wire_traits<ores::marketdata::messaging::build_curve_family_response>::write_msgpack(
    const ores::marketdata::messaging::build_curve_family_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::build_curve_family_response
wire_traits<ores::marketdata::messaging::build_curve_family_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::build_curve_family_response>(data);
}

std::string wire_traits<ores::marketdata::messaging::check_curve_family_member_request>::write_json(
    const ores::marketdata::messaging::check_curve_family_member_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::check_curve_family_member_request
wire_traits<ores::marketdata::messaging::check_curve_family_member_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::check_curve_family_member_request>(text);
}

std::string
wire_traits<ores::marketdata::messaging::check_curve_family_member_request>::write_msgpack(
    const ores::marketdata::messaging::check_curve_family_member_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::check_curve_family_member_request
wire_traits<ores::marketdata::messaging::check_curve_family_member_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::check_curve_family_member_request>(
        data);
}

std::string
wire_traits<ores::marketdata::messaging::check_curve_family_member_response>::write_json(
    const ores::marketdata::messaging::check_curve_family_member_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::check_curve_family_member_response
wire_traits<ores::marketdata::messaging::check_curve_family_member_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::check_curve_family_member_response>(text);
}

std::string
wire_traits<ores::marketdata::messaging::check_curve_family_member_response>::write_msgpack(
    const ores::marketdata::messaging::check_curve_family_member_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::check_curve_family_member_response
wire_traits<ores::marketdata::messaging::check_curve_family_member_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::check_curve_family_member_response>(
        data);
}

std::string wire_traits<ores::marketdata::messaging::add_curve_family_member_request>::write_json(
    const ores::marketdata::messaging::add_curve_family_member_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::add_curve_family_member_request
wire_traits<ores::marketdata::messaging::add_curve_family_member_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::add_curve_family_member_request>(text);
}

std::string
wire_traits<ores::marketdata::messaging::add_curve_family_member_request>::write_msgpack(
    const ores::marketdata::messaging::add_curve_family_member_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::add_curve_family_member_request
wire_traits<ores::marketdata::messaging::add_curve_family_member_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::add_curve_family_member_request>(data);
}

std::string wire_traits<ores::marketdata::messaging::add_curve_family_member_response>::write_json(
    const ores::marketdata::messaging::add_curve_family_member_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::add_curve_family_member_response
wire_traits<ores::marketdata::messaging::add_curve_family_member_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::add_curve_family_member_response>(text);
}

std::string
wire_traits<ores::marketdata::messaging::add_curve_family_member_response>::write_msgpack(
    const ores::marketdata::messaging::add_curve_family_member_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::add_curve_family_member_response
wire_traits<ores::marketdata::messaging::add_curve_family_member_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::add_curve_family_member_response>(
        data);
}

}
