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
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::synthetic::messaging::latent_check_state>::write_json(
    const ores::synthetic::messaging::latent_check_state& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_check_state
wire_traits<ores::synthetic::messaging::latent_check_state>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_check_state>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_check_state>::write_msgpack(
    const ores::synthetic::messaging::latent_check_state& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_check_state
wire_traits<ores::synthetic::messaging::latent_check_state>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_check_state>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_value_point>::write_json(
    const ores::synthetic::messaging::latent_value_point& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_value_point
wire_traits<ores::synthetic::messaging::latent_value_point>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_value_point>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_value_point>::write_msgpack(
    const ores::synthetic::messaging::latent_value_point& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_value_point
wire_traits<ores::synthetic::messaging::latent_value_point>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_value_point>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_view_state>::write_json(
    const ores::synthetic::messaging::latent_view_state& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_view_state
wire_traits<ores::synthetic::messaging::latent_view_state>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_view_state>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_view_state>::write_msgpack(
    const ores::synthetic::messaging::latent_view_state& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_view_state
wire_traits<ores::synthetic::messaging::latent_view_state>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_view_state>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_check_change>::write_json(
    const ores::synthetic::messaging::latent_check_change& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_check_change
wire_traits<ores::synthetic::messaging::latent_check_change>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_check_change>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_check_change>::write_msgpack(
    const ores::synthetic::messaging::latent_check_change& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_check_change
wire_traits<ores::synthetic::messaging::latent_check_change>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_check_change>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_factor>::write_json(
    const ores::synthetic::messaging::latent_law_factor& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_law_factor
wire_traits<ores::synthetic::messaging::latent_law_factor>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_law_factor>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_factor>::write_msgpack(
    const ores::synthetic::messaging::latent_law_factor& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_law_factor
wire_traits<ores::synthetic::messaging::latent_law_factor>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_law_factor>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_slice>::write_json(
    const ores::synthetic::messaging::latent_law_slice& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_law_slice
wire_traits<ores::synthetic::messaging::latent_law_slice>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_law_slice>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_slice>::write_msgpack(
    const ores::synthetic::messaging::latent_law_slice& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_law_slice
wire_traits<ores::synthetic::messaging::latent_law_slice>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_law_slice>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_expiry>::write_json(
    const ores::synthetic::messaging::latent_law_expiry& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_law_expiry
wire_traits<ores::synthetic::messaging::latent_law_expiry>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_law_expiry>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_expiry>::write_msgpack(
    const ores::synthetic::messaging::latent_law_expiry& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_law_expiry
wire_traits<ores::synthetic::messaging::latent_law_expiry>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_law_expiry>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_setting>::write_json(
    const ores::synthetic::messaging::latent_law_setting& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_law_setting
wire_traits<ores::synthetic::messaging::latent_law_setting>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_law_setting>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_law_setting>::write_msgpack(
    const ores::synthetic::messaging::latent_law_setting& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_law_setting
wire_traits<ores::synthetic::messaging::latent_law_setting>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_law_setting>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_law>::write_json(
    const ores::synthetic::messaging::latent_law& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_law
wire_traits<ores::synthetic::messaging::latent_law>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_law>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_law>::write_msgpack(
    const ores::synthetic::messaging::latent_law& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_law
wire_traits<ores::synthetic::messaging::latent_law>::read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_law>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_object>::write_json(
    const ores::synthetic::messaging::latent_object& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_object
wire_traits<ores::synthetic::messaging::latent_object>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_object>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_object>::write_msgpack(
    const ores::synthetic::messaging::latent_object& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_object
wire_traits<ores::synthetic::messaging::latent_object>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_object>(data);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_market_request>::write_json(
    const ores::synthetic::messaging::get_latent_market_request& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::get_latent_market_request
wire_traits<ores::synthetic::messaging::get_latent_market_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::synthetic::messaging::get_latent_market_request>(text);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_market_request>::write_msgpack(
    const ores::synthetic::messaging::get_latent_market_request& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::get_latent_market_request
wire_traits<ores::synthetic::messaging::get_latent_market_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::get_latent_market_request>(data);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_market_response>::write_json(
    const ores::synthetic::messaging::get_latent_market_response& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::get_latent_market_response
wire_traits<ores::synthetic::messaging::get_latent_market_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::synthetic::messaging::get_latent_market_response>(text);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_market_response>::write_msgpack(
    const ores::synthetic::messaging::get_latent_market_response& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::get_latent_market_response
wire_traits<ores::synthetic::messaging::get_latent_market_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::get_latent_market_response>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_point_at>::write_json(
    const ores::synthetic::messaging::latent_point_at& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_point_at
wire_traits<ores::synthetic::messaging::latent_point_at>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_point_at>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_point_at>::write_msgpack(
    const ores::synthetic::messaging::latent_point_at& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_point_at
wire_traits<ores::synthetic::messaging::latent_point_at>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_point_at>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_point_path>::write_json(
    const ores::synthetic::messaging::latent_point_path& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_point_path
wire_traits<ores::synthetic::messaging::latent_point_path>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_point_path>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_point_path>::write_msgpack(
    const ores::synthetic::messaging::latent_point_path& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_point_path
wire_traits<ores::synthetic::messaging::latent_point_path>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_point_path>(data);
}

std::string wire_traits<ores::synthetic::messaging::latent_turn>::write_json(
    const ores::synthetic::messaging::latent_turn& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::latent_turn
wire_traits<ores::synthetic::messaging::latent_turn>::read_json(std::string_view text) {
    return object::read_json<ores::synthetic::messaging::latent_turn>(text);
}

std::string wire_traits<ores::synthetic::messaging::latent_turn>::write_msgpack(
    const ores::synthetic::messaging::latent_turn& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::latent_turn
wire_traits<ores::synthetic::messaging::latent_turn>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::latent_turn>(data);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_trace_request>::write_json(
    const ores::synthetic::messaging::get_latent_trace_request& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::get_latent_trace_request
wire_traits<ores::synthetic::messaging::get_latent_trace_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::synthetic::messaging::get_latent_trace_request>(text);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_trace_request>::write_msgpack(
    const ores::synthetic::messaging::get_latent_trace_request& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::get_latent_trace_request
wire_traits<ores::synthetic::messaging::get_latent_trace_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::get_latent_trace_request>(data);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_trace_response>::write_json(
    const ores::synthetic::messaging::get_latent_trace_response& v) {
    return object::write_json(v);
}

ores::synthetic::messaging::get_latent_trace_response
wire_traits<ores::synthetic::messaging::get_latent_trace_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::synthetic::messaging::get_latent_trace_response>(text);
}

std::string wire_traits<ores::synthetic::messaging::get_latent_trace_response>::write_msgpack(
    const ores::synthetic::messaging::get_latent_trace_response& v) {
    return object::write_msgpack(v);
}

ores::synthetic::messaging::get_latent_trace_response
wire_traits<ores::synthetic::messaging::get_latent_trace_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::synthetic::messaging::get_latent_trace_response>(data);
}

}
