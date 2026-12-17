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
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::marketdata::messaging::produced_message_about>::write_json(
    const ores::marketdata::messaging::produced_message_about& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_message_about
wire_traits<ores::marketdata::messaging::produced_message_about>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_message_about>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_message_about>::write_msgpack(
    const ores::marketdata::messaging::produced_message_about& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_message_about
wire_traits<ores::marketdata::messaging::produced_message_about>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_message_about>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_build_message>::write_json(
    const ores::marketdata::messaging::produced_build_message& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_build_message
wire_traits<ores::marketdata::messaging::produced_build_message>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_build_message>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_build_message>::write_msgpack(
    const ores::marketdata::messaging::produced_build_message& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_build_message
wire_traits<ores::marketdata::messaging::produced_build_message>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_build_message>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_measure>::write_json(
    const ores::marketdata::messaging::produced_measure& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_measure
wire_traits<ores::marketdata::messaging::produced_measure>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_measure>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_measure>::write_msgpack(
    const ores::marketdata::messaging::produced_measure& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_measure
wire_traits<ores::marketdata::messaging::produced_measure>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_measure>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_series>::write_json(
    const ores::marketdata::messaging::produced_series& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_series
wire_traits<ores::marketdata::messaging::produced_series>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_series>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_series>::write_msgpack(
    const ores::marketdata::messaging::produced_series& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_series
wire_traits<ores::marketdata::messaging::produced_series>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_series>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_object_ref>::write_json(
    const ores::marketdata::messaging::produced_object_ref& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_object_ref
wire_traits<ores::marketdata::messaging::produced_object_ref>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_object_ref>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_object_ref>::write_msgpack(
    const ores::marketdata::messaging::produced_object_ref& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_object_ref
wire_traits<ores::marketdata::messaging::produced_object_ref>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_object_ref>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_inherited_issue>::write_json(
    const ores::marketdata::messaging::produced_inherited_issue& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_inherited_issue
wire_traits<ores::marketdata::messaging::produced_inherited_issue>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_inherited_issue>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_inherited_issue>::write_msgpack(
    const ores::marketdata::messaging::produced_inherited_issue& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_inherited_issue
wire_traits<ores::marketdata::messaging::produced_inherited_issue>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_inherited_issue>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_object>::write_json(
    const ores::marketdata::messaging::produced_object& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_object
wire_traits<ores::marketdata::messaging::produced_object>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_object>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_object>::write_msgpack(
    const ores::marketdata::messaging::produced_object& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_object
wire_traits<ores::marketdata::messaging::produced_object>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_object>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_health_count>::write_json(
    const ores::marketdata::messaging::produced_health_count& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_health_count
wire_traits<ores::marketdata::messaging::produced_health_count>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_health_count>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_health_count>::write_msgpack(
    const ores::marketdata::messaging::produced_health_count& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_health_count
wire_traits<ores::marketdata::messaging::produced_health_count>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_health_count>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_measure_count>::write_json(
    const ores::marketdata::messaging::produced_measure_count& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_measure_count
wire_traits<ores::marketdata::messaging::produced_measure_count>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_measure_count>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_measure_count>::write_msgpack(
    const ores::marketdata::messaging::produced_measure_count& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_measure_count
wire_traits<ores::marketdata::messaging::produced_measure_count>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_measure_count>(data);
}

std::string wire_traits<ores::marketdata::messaging::produced_lack>::write_json(
    const ores::marketdata::messaging::produced_lack& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::produced_lack
wire_traits<ores::marketdata::messaging::produced_lack>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::produced_lack>(text);
}

std::string wire_traits<ores::marketdata::messaging::produced_lack>::write_msgpack(
    const ores::marketdata::messaging::produced_lack& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::produced_lack
wire_traits<ores::marketdata::messaging::produced_lack>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::produced_lack>(data);
}

std::string wire_traits<ores::marketdata::messaging::list_produced_objects_request>::write_json(
    const ores::marketdata::messaging::list_produced_objects_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::list_produced_objects_request
wire_traits<ores::marketdata::messaging::list_produced_objects_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::list_produced_objects_request>(text);
}

std::string wire_traits<ores::marketdata::messaging::list_produced_objects_request>::write_msgpack(
    const ores::marketdata::messaging::list_produced_objects_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::list_produced_objects_request
wire_traits<ores::marketdata::messaging::list_produced_objects_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::list_produced_objects_request>(data);
}

std::string wire_traits<ores::marketdata::messaging::list_produced_objects_response>::write_json(
    const ores::marketdata::messaging::list_produced_objects_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::list_produced_objects_response
wire_traits<ores::marketdata::messaging::list_produced_objects_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::list_produced_objects_response>(text);
}

std::string wire_traits<ores::marketdata::messaging::list_produced_objects_response>::write_msgpack(
    const ores::marketdata::messaging::list_produced_objects_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::list_produced_objects_response
wire_traits<ores::marketdata::messaging::list_produced_objects_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::list_produced_objects_response>(data);
}

std::string wire_traits<ores::marketdata::messaging::series_source>::write_json(
    const ores::marketdata::messaging::series_source& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::series_source
wire_traits<ores::marketdata::messaging::series_source>::read_json(std::string_view text) {
    return object::read_json<ores::marketdata::messaging::series_source>(text);
}

std::string wire_traits<ores::marketdata::messaging::series_source>::write_msgpack(
    const ores::marketdata::messaging::series_source& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::series_source
wire_traits<ores::marketdata::messaging::series_source>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::series_source>(data);
}

std::string wire_traits<ores::marketdata::messaging::list_series_sources_request>::write_json(
    const ores::marketdata::messaging::list_series_sources_request& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::list_series_sources_request
wire_traits<ores::marketdata::messaging::list_series_sources_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::list_series_sources_request>(text);
}

std::string wire_traits<ores::marketdata::messaging::list_series_sources_request>::write_msgpack(
    const ores::marketdata::messaging::list_series_sources_request& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::list_series_sources_request
wire_traits<ores::marketdata::messaging::list_series_sources_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::list_series_sources_request>(data);
}

std::string wire_traits<ores::marketdata::messaging::list_series_sources_response>::write_json(
    const ores::marketdata::messaging::list_series_sources_response& v) {
    return object::write_json(v);
}

ores::marketdata::messaging::list_series_sources_response
wire_traits<ores::marketdata::messaging::list_series_sources_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::marketdata::messaging::list_series_sources_response>(text);
}

std::string wire_traits<ores::marketdata::messaging::list_series_sources_response>::write_msgpack(
    const ores::marketdata::messaging::list_series_sources_response& v) {
    return object::write_msgpack(v);
}

ores::marketdata::messaging::list_series_sources_response
wire_traits<ores::marketdata::messaging::list_series_sources_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::marketdata::messaging::list_series_sources_response>(data);
}

}
