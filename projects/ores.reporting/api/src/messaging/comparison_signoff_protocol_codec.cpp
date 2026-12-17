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
#include "ores.reporting.api/domain/comparison_signoff_codec.hpp"
#include "ores.reporting.api/messaging/comparison_signoff_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::reporting::messaging::comparison_signoff_key>::write_json(
    const ores::reporting::messaging::comparison_signoff_key& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoff_key
wire_traits<ores::reporting::messaging::comparison_signoff_key>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoff_key>(text);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_key>::write_msgpack(
    const ores::reporting::messaging::comparison_signoff_key& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoff_key
wire_traits<ores::reporting::messaging::comparison_signoff_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoff_key>(data);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_lookup>::write_json(
    const ores::reporting::messaging::comparison_signoff_lookup& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoff_lookup
wire_traits<ores::reporting::messaging::comparison_signoff_lookup>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoff_lookup>(text);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_lookup>::write_msgpack(
    const ores::reporting::messaging::comparison_signoff_lookup& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoff_lookup
wire_traits<ores::reporting::messaging::comparison_signoff_lookup>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoff_lookup>(data);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoffs_filter>::write_json(
    const ores::reporting::messaging::comparison_signoffs_filter& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoffs_filter
wire_traits<ores::reporting::messaging::comparison_signoffs_filter>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoffs_filter>(text);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoffs_filter>::write_msgpack(
    const ores::reporting::messaging::comparison_signoffs_filter& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoffs_filter
wire_traits<ores::reporting::messaging::comparison_signoffs_filter>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoffs_filter>(data);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_event>::write_json(
    const ores::reporting::messaging::comparison_signoff_event& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoff_event
wire_traits<ores::reporting::messaging::comparison_signoff_event>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoff_event>(text);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_event>::write_msgpack(
    const ores::reporting::messaging::comparison_signoff_event& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoff_event
wire_traits<ores::reporting::messaging::comparison_signoff_event>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoff_event>(data);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_version_key>::write_json(
    const ores::reporting::messaging::comparison_signoff_version_key& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoff_version_key
wire_traits<ores::reporting::messaging::comparison_signoff_version_key>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoff_version_key>(text);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_version_key>::write_msgpack(
    const ores::reporting::messaging::comparison_signoff_version_key& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoff_version_key
wire_traits<ores::reporting::messaging::comparison_signoff_version_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoff_version_key>(data);
}

std::string wire_traits<ores::reporting::messaging::comparison_signoff_versions_filter>::write_json(
    const ores::reporting::messaging::comparison_signoff_versions_filter& v) {
    return object::write_json(v);
}

ores::reporting::messaging::comparison_signoff_versions_filter
wire_traits<ores::reporting::messaging::comparison_signoff_versions_filter>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::comparison_signoff_versions_filter>(text);
}

std::string
wire_traits<ores::reporting::messaging::comparison_signoff_versions_filter>::write_msgpack(
    const ores::reporting::messaging::comparison_signoff_versions_filter& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::comparison_signoff_versions_filter
wire_traits<ores::reporting::messaging::comparison_signoff_versions_filter>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::comparison_signoff_versions_filter>(
        data);
}

std::string wire_traits<ores::reporting::messaging::list_comparison_signoffs_request>::write_json(
    const ores::reporting::messaging::list_comparison_signoffs_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_comparison_signoffs_request
wire_traits<ores::reporting::messaging::list_comparison_signoffs_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::list_comparison_signoffs_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoffs_request>::write_msgpack(
    const ores::reporting::messaging::list_comparison_signoffs_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_comparison_signoffs_request
wire_traits<ores::reporting::messaging::list_comparison_signoffs_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::list_comparison_signoffs_request>(data);
}

std::string wire_traits<ores::reporting::messaging::list_comparison_signoffs_response>::write_json(
    const ores::reporting::messaging::list_comparison_signoffs_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_comparison_signoffs_response
wire_traits<ores::reporting::messaging::list_comparison_signoffs_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::list_comparison_signoffs_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoffs_response>::write_msgpack(
    const ores::reporting::messaging::list_comparison_signoffs_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_comparison_signoffs_response
wire_traits<ores::reporting::messaging::list_comparison_signoffs_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::list_comparison_signoffs_response>(
        data);
}

std::string wire_traits<ores::reporting::messaging::get_comparison_signoff_request>::write_json(
    const ores::reporting::messaging::get_comparison_signoff_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_comparison_signoff_request
wire_traits<ores::reporting::messaging::get_comparison_signoff_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_comparison_signoff_request>(text);
}

std::string wire_traits<ores::reporting::messaging::get_comparison_signoff_request>::write_msgpack(
    const ores::reporting::messaging::get_comparison_signoff_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_comparison_signoff_request
wire_traits<ores::reporting::messaging::get_comparison_signoff_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_comparison_signoff_request>(data);
}

std::string wire_traits<ores::reporting::messaging::get_comparison_signoff_response>::write_json(
    const ores::reporting::messaging::get_comparison_signoff_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_comparison_signoff_response
wire_traits<ores::reporting::messaging::get_comparison_signoff_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_comparison_signoff_response>(text);
}

std::string wire_traits<ores::reporting::messaging::get_comparison_signoff_response>::write_msgpack(
    const ores::reporting::messaging::get_comparison_signoff_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_comparison_signoff_response
wire_traits<ores::reporting::messaging::get_comparison_signoff_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_comparison_signoff_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_request>::write_json(
    const ores::reporting::messaging::get_many_comparison_signoffs_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_many_comparison_signoffs_request
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_many_comparison_signoffs_request>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_request>::write_msgpack(
    const ores::reporting::messaging::get_many_comparison_signoffs_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_many_comparison_signoffs_request
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_many_comparison_signoffs_request>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_response>::write_json(
    const ores::reporting::messaging::get_many_comparison_signoffs_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_many_comparison_signoffs_response
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_many_comparison_signoffs_response>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_response>::write_msgpack(
    const ores::reporting::messaging::get_many_comparison_signoffs_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_many_comparison_signoffs_response
wire_traits<ores::reporting::messaging::get_many_comparison_signoffs_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_many_comparison_signoffs_response>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>::write_json(
    const ores::reporting::messaging::list_by_request_id_comparison_signoffs_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_by_request_id_comparison_signoffs_request
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>::
    write_msgpack(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_by_request_id_comparison_signoffs_request
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_by_request_id_comparison_signoffs_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>::
    write_json(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_by_request_id_comparison_signoffs_response
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>::
    write_msgpack(
        const ores::reporting::messaging::list_by_request_id_comparison_signoffs_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_by_request_id_comparison_signoffs_response
wire_traits<ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_by_request_id_comparison_signoffs_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_request>::write_json(
    const ores::reporting::messaging::list_comparison_signoff_versions_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_comparison_signoff_versions_request
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::list_comparison_signoff_versions_request>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_request>::write_msgpack(
    const ores::reporting::messaging::list_comparison_signoff_versions_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_comparison_signoff_versions_request
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_comparison_signoff_versions_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_response>::write_json(
    const ores::reporting::messaging::list_comparison_signoff_versions_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_comparison_signoff_versions_response
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::list_comparison_signoff_versions_response>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_response>::write_msgpack(
    const ores::reporting::messaging::list_comparison_signoff_versions_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_comparison_signoff_versions_response
wire_traits<ores::reporting::messaging::list_comparison_signoff_versions_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_comparison_signoff_versions_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_request>::write_json(
    const ores::reporting::messaging::get_comparison_signoff_version_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_comparison_signoff_version_request
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_comparison_signoff_version_request>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_request>::write_msgpack(
    const ores::reporting::messaging::get_comparison_signoff_version_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_comparison_signoff_version_request
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_comparison_signoff_version_request>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_response>::write_json(
    const ores::reporting::messaging::get_comparison_signoff_version_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_comparison_signoff_version_response
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_comparison_signoff_version_response>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_response>::write_msgpack(
    const ores::reporting::messaging::get_comparison_signoff_version_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_comparison_signoff_version_response
wire_traits<ores::reporting::messaging::get_comparison_signoff_version_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_comparison_signoff_version_response>(data);
}

}
