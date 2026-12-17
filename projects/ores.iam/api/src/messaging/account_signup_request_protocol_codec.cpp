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
#include "ores.iam.api/domain/account_signup_request_codec.hpp"
#include "ores.iam.api/messaging/account_signup_request_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::iam::messaging::account_signup_request_key>::write_json(
    const ores::iam::messaging::account_signup_request_key& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_key
wire_traits<ores::iam::messaging::account_signup_request_key>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_key>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_key>::write_msgpack(
    const ores::iam::messaging::account_signup_request_key& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_key
wire_traits<ores::iam::messaging::account_signup_request_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_key>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_write>::write_json(
    const ores::iam::messaging::account_signup_request_write& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_write
wire_traits<ores::iam::messaging::account_signup_request_write>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_write>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_write>::write_msgpack(
    const ores::iam::messaging::account_signup_request_write& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_write
wire_traits<ores::iam::messaging::account_signup_request_write>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_write>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_change>::write_json(
    const ores::iam::messaging::account_signup_request_change& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_change
wire_traits<ores::iam::messaging::account_signup_request_change>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_change>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_change>::write_msgpack(
    const ores::iam::messaging::account_signup_request_change& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_change
wire_traits<ores::iam::messaging::account_signup_request_change>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_change>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_removal>::write_json(
    const ores::iam::messaging::account_signup_request_removal& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_removal
wire_traits<ores::iam::messaging::account_signup_request_removal>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_removal>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_removal>::write_msgpack(
    const ores::iam::messaging::account_signup_request_removal& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_removal
wire_traits<ores::iam::messaging::account_signup_request_removal>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_removal>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_lookup>::write_json(
    const ores::iam::messaging::account_signup_request_lookup& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_lookup
wire_traits<ores::iam::messaging::account_signup_request_lookup>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_lookup>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_lookup>::write_msgpack(
    const ores::iam::messaging::account_signup_request_lookup& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_lookup
wire_traits<ores::iam::messaging::account_signup_request_lookup>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_lookup>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_requests_filter>::write_json(
    const ores::iam::messaging::account_signup_requests_filter& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_requests_filter
wire_traits<ores::iam::messaging::account_signup_requests_filter>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_requests_filter>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_requests_filter>::write_msgpack(
    const ores::iam::messaging::account_signup_requests_filter& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_requests_filter
wire_traits<ores::iam::messaging::account_signup_requests_filter>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_requests_filter>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_event>::write_json(
    const ores::iam::messaging::account_signup_request_event& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_event
wire_traits<ores::iam::messaging::account_signup_request_event>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_event>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_event>::write_msgpack(
    const ores::iam::messaging::account_signup_request_event& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_event
wire_traits<ores::iam::messaging::account_signup_request_event>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_event>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_version_key>::write_json(
    const ores::iam::messaging::account_signup_request_version_key& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_version_key
wire_traits<ores::iam::messaging::account_signup_request_version_key>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_version_key>(text);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_version_key>::write_msgpack(
    const ores::iam::messaging::account_signup_request_version_key& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_version_key
wire_traits<ores::iam::messaging::account_signup_request_version_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_version_key>(data);
}

std::string wire_traits<ores::iam::messaging::account_signup_request_versions_filter>::write_json(
    const ores::iam::messaging::account_signup_request_versions_filter& v) {
    return object::write_json(v);
}

ores::iam::messaging::account_signup_request_versions_filter
wire_traits<ores::iam::messaging::account_signup_request_versions_filter>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::account_signup_request_versions_filter>(text);
}

std::string
wire_traits<ores::iam::messaging::account_signup_request_versions_filter>::write_msgpack(
    const ores::iam::messaging::account_signup_request_versions_filter& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::account_signup_request_versions_filter
wire_traits<ores::iam::messaging::account_signup_request_versions_filter>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::account_signup_request_versions_filter>(data);
}

std::string wire_traits<ores::iam::messaging::list_account_signup_requests_request>::write_json(
    const ores::iam::messaging::list_account_signup_requests_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_account_signup_requests_request
wire_traits<ores::iam::messaging::list_account_signup_requests_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::list_account_signup_requests_request>(text);
}

std::string wire_traits<ores::iam::messaging::list_account_signup_requests_request>::write_msgpack(
    const ores::iam::messaging::list_account_signup_requests_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_account_signup_requests_request
wire_traits<ores::iam::messaging::list_account_signup_requests_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::list_account_signup_requests_request>(data);
}

std::string wire_traits<ores::iam::messaging::list_account_signup_requests_response>::write_json(
    const ores::iam::messaging::list_account_signup_requests_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_account_signup_requests_response
wire_traits<ores::iam::messaging::list_account_signup_requests_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::list_account_signup_requests_response>(text);
}

std::string wire_traits<ores::iam::messaging::list_account_signup_requests_response>::write_msgpack(
    const ores::iam::messaging::list_account_signup_requests_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_account_signup_requests_response
wire_traits<ores::iam::messaging::list_account_signup_requests_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::list_account_signup_requests_response>(data);
}

std::string wire_traits<ores::iam::messaging::get_account_signup_request_request>::write_json(
    const ores::iam::messaging::get_account_signup_request_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_account_signup_request_request
wire_traits<ores::iam::messaging::get_account_signup_request_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_account_signup_request_request>(text);
}

std::string wire_traits<ores::iam::messaging::get_account_signup_request_request>::write_msgpack(
    const ores::iam::messaging::get_account_signup_request_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_account_signup_request_request
wire_traits<ores::iam::messaging::get_account_signup_request_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_account_signup_request_request>(data);
}

std::string wire_traits<ores::iam::messaging::get_account_signup_request_response>::write_json(
    const ores::iam::messaging::get_account_signup_request_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_account_signup_request_response
wire_traits<ores::iam::messaging::get_account_signup_request_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_account_signup_request_response>(text);
}

std::string wire_traits<ores::iam::messaging::get_account_signup_request_response>::write_msgpack(
    const ores::iam::messaging::get_account_signup_request_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_account_signup_request_response
wire_traits<ores::iam::messaging::get_account_signup_request_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_account_signup_request_response>(data);
}

std::string wire_traits<ores::iam::messaging::get_many_account_signup_requests_request>::write_json(
    const ores::iam::messaging::get_many_account_signup_requests_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_many_account_signup_requests_request
wire_traits<ores::iam::messaging::get_many_account_signup_requests_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_many_account_signup_requests_request>(text);
}

std::string
wire_traits<ores::iam::messaging::get_many_account_signup_requests_request>::write_msgpack(
    const ores::iam::messaging::get_many_account_signup_requests_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_many_account_signup_requests_request
wire_traits<ores::iam::messaging::get_many_account_signup_requests_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_many_account_signup_requests_request>(
        data);
}

std::string
wire_traits<ores::iam::messaging::get_many_account_signup_requests_response>::write_json(
    const ores::iam::messaging::get_many_account_signup_requests_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_many_account_signup_requests_response
wire_traits<ores::iam::messaging::get_many_account_signup_requests_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_many_account_signup_requests_response>(text);
}

std::string
wire_traits<ores::iam::messaging::get_many_account_signup_requests_response>::write_msgpack(
    const ores::iam::messaging::get_many_account_signup_requests_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_many_account_signup_requests_response
wire_traits<ores::iam::messaging::get_many_account_signup_requests_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_many_account_signup_requests_response>(
        data);
}

std::string wire_traits<ores::iam::messaging::put_account_signup_request_request>::write_json(
    const ores::iam::messaging::put_account_signup_request_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::put_account_signup_request_request
wire_traits<ores::iam::messaging::put_account_signup_request_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::put_account_signup_request_request>(text);
}

std::string wire_traits<ores::iam::messaging::put_account_signup_request_request>::write_msgpack(
    const ores::iam::messaging::put_account_signup_request_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::put_account_signup_request_request
wire_traits<ores::iam::messaging::put_account_signup_request_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::put_account_signup_request_request>(data);
}

std::string wire_traits<ores::iam::messaging::put_account_signup_request_response>::write_json(
    const ores::iam::messaging::put_account_signup_request_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::put_account_signup_request_response
wire_traits<ores::iam::messaging::put_account_signup_request_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::put_account_signup_request_response>(text);
}

std::string wire_traits<ores::iam::messaging::put_account_signup_request_response>::write_msgpack(
    const ores::iam::messaging::put_account_signup_request_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::put_account_signup_request_response
wire_traits<ores::iam::messaging::put_account_signup_request_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::put_account_signup_request_response>(data);
}

std::string wire_traits<ores::iam::messaging::put_many_account_signup_requests_request>::write_json(
    const ores::iam::messaging::put_many_account_signup_requests_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::put_many_account_signup_requests_request
wire_traits<ores::iam::messaging::put_many_account_signup_requests_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::put_many_account_signup_requests_request>(text);
}

std::string
wire_traits<ores::iam::messaging::put_many_account_signup_requests_request>::write_msgpack(
    const ores::iam::messaging::put_many_account_signup_requests_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::put_many_account_signup_requests_request
wire_traits<ores::iam::messaging::put_many_account_signup_requests_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::put_many_account_signup_requests_request>(
        data);
}

std::string
wire_traits<ores::iam::messaging::put_many_account_signup_requests_response>::write_json(
    const ores::iam::messaging::put_many_account_signup_requests_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::put_many_account_signup_requests_response
wire_traits<ores::iam::messaging::put_many_account_signup_requests_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::put_many_account_signup_requests_response>(text);
}

std::string
wire_traits<ores::iam::messaging::put_many_account_signup_requests_response>::write_msgpack(
    const ores::iam::messaging::put_many_account_signup_requests_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::put_many_account_signup_requests_response
wire_traits<ores::iam::messaging::put_many_account_signup_requests_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::put_many_account_signup_requests_response>(
        data);
}

std::string wire_traits<ores::iam::messaging::delete_account_signup_request_request>::write_json(
    const ores::iam::messaging::delete_account_signup_request_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::delete_account_signup_request_request
wire_traits<ores::iam::messaging::delete_account_signup_request_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::delete_account_signup_request_request>(text);
}

std::string wire_traits<ores::iam::messaging::delete_account_signup_request_request>::write_msgpack(
    const ores::iam::messaging::delete_account_signup_request_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::delete_account_signup_request_request
wire_traits<ores::iam::messaging::delete_account_signup_request_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::delete_account_signup_request_request>(data);
}

std::string wire_traits<ores::iam::messaging::delete_account_signup_request_response>::write_json(
    const ores::iam::messaging::delete_account_signup_request_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::delete_account_signup_request_response
wire_traits<ores::iam::messaging::delete_account_signup_request_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::delete_account_signup_request_response>(text);
}

std::string
wire_traits<ores::iam::messaging::delete_account_signup_request_response>::write_msgpack(
    const ores::iam::messaging::delete_account_signup_request_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::delete_account_signup_request_response
wire_traits<ores::iam::messaging::delete_account_signup_request_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::delete_account_signup_request_response>(data);
}

std::string
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_request>::write_json(
    const ores::iam::messaging::delete_many_account_signup_requests_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::delete_many_account_signup_requests_request
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::delete_many_account_signup_requests_request>(
        text);
}

std::string
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_request>::write_msgpack(
    const ores::iam::messaging::delete_many_account_signup_requests_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::delete_many_account_signup_requests_request
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::delete_many_account_signup_requests_request>(
        data);
}

std::string
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_response>::write_json(
    const ores::iam::messaging::delete_many_account_signup_requests_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::delete_many_account_signup_requests_response
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::delete_many_account_signup_requests_response>(
        text);
}

std::string
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_response>::write_msgpack(
    const ores::iam::messaging::delete_many_account_signup_requests_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::delete_many_account_signup_requests_response
wire_traits<ores::iam::messaging::delete_many_account_signup_requests_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::delete_many_account_signup_requests_response>(
        data);
}

std::string
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_request>::write_json(
    const ores::iam::messaging::list_by_account_id_account_signup_requests_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_by_account_id_account_signup_requests_request
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_request>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::iam::messaging::list_by_account_id_account_signup_requests_request>(text);
}

std::string wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_request>::
    write_msgpack(
        const ores::iam::messaging::list_by_account_id_account_signup_requests_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_by_account_id_account_signup_requests_request
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::iam::messaging::list_by_account_id_account_signup_requests_request>(data);
}

std::string
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_response>::write_json(
    const ores::iam::messaging::list_by_account_id_account_signup_requests_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_by_account_id_account_signup_requests_response
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::iam::messaging::list_by_account_id_account_signup_requests_response>(text);
}

std::string wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_response>::
    write_msgpack(
        const ores::iam::messaging::list_by_account_id_account_signup_requests_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_by_account_id_account_signup_requests_response
wire_traits<ores::iam::messaging::list_by_account_id_account_signup_requests_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::iam::messaging::list_by_account_id_account_signup_requests_response>(data);
}

std::string
wire_traits<ores::iam::messaging::list_account_signup_request_versions_request>::write_json(
    const ores::iam::messaging::list_account_signup_request_versions_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_account_signup_request_versions_request
wire_traits<ores::iam::messaging::list_account_signup_request_versions_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::list_account_signup_request_versions_request>(
        text);
}

std::string
wire_traits<ores::iam::messaging::list_account_signup_request_versions_request>::write_msgpack(
    const ores::iam::messaging::list_account_signup_request_versions_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_account_signup_request_versions_request
wire_traits<ores::iam::messaging::list_account_signup_request_versions_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::list_account_signup_request_versions_request>(
        data);
}

std::string
wire_traits<ores::iam::messaging::list_account_signup_request_versions_response>::write_json(
    const ores::iam::messaging::list_account_signup_request_versions_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_account_signup_request_versions_response
wire_traits<ores::iam::messaging::list_account_signup_request_versions_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::list_account_signup_request_versions_response>(
        text);
}

std::string
wire_traits<ores::iam::messaging::list_account_signup_request_versions_response>::write_msgpack(
    const ores::iam::messaging::list_account_signup_request_versions_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_account_signup_request_versions_response
wire_traits<ores::iam::messaging::list_account_signup_request_versions_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::iam::messaging::list_account_signup_request_versions_response>(data);
}

std::string
wire_traits<ores::iam::messaging::get_account_signup_request_version_request>::write_json(
    const ores::iam::messaging::get_account_signup_request_version_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_account_signup_request_version_request
wire_traits<ores::iam::messaging::get_account_signup_request_version_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_account_signup_request_version_request>(
        text);
}

std::string
wire_traits<ores::iam::messaging::get_account_signup_request_version_request>::write_msgpack(
    const ores::iam::messaging::get_account_signup_request_version_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_account_signup_request_version_request
wire_traits<ores::iam::messaging::get_account_signup_request_version_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_account_signup_request_version_request>(
        data);
}

std::string
wire_traits<ores::iam::messaging::get_account_signup_request_version_response>::write_json(
    const ores::iam::messaging::get_account_signup_request_version_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::get_account_signup_request_version_response
wire_traits<ores::iam::messaging::get_account_signup_request_version_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::get_account_signup_request_version_response>(
        text);
}

std::string
wire_traits<ores::iam::messaging::get_account_signup_request_version_response>::write_msgpack(
    const ores::iam::messaging::get_account_signup_request_version_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::get_account_signup_request_version_response
wire_traits<ores::iam::messaging::get_account_signup_request_version_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::get_account_signup_request_version_response>(
        data);
}

}
