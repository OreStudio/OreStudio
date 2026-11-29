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
#include "ores.reporting.api/domain/report_trade_market_readiness_codec.hpp"
#include "ores.reporting.api/messaging/report_trade_market_readiness_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::reporting::messaging::report_trade_market_readiness_key>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_key& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_key
wire_traits<ores::reporting::messaging::report_trade_market_readiness_key>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_key>(text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_key>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_key& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_key
wire_traits<ores::reporting::messaging::report_trade_market_readiness_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_key>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_write>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_write& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_write
wire_traits<ores::reporting::messaging::report_trade_market_readiness_write>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_write>(text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_write>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_write& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_write
wire_traits<ores::reporting::messaging::report_trade_market_readiness_write>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_write>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_change>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_change& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_change
wire_traits<ores::reporting::messaging::report_trade_market_readiness_change>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_change>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_change>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_change& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_change
wire_traits<ores::reporting::messaging::report_trade_market_readiness_change>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_change>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_removal>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_removal& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_removal
wire_traits<ores::reporting::messaging::report_trade_market_readiness_removal>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_removal>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_removal>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_removal& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_removal
wire_traits<ores::reporting::messaging::report_trade_market_readiness_removal>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_removal>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_lookup>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_lookup& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_lookup
wire_traits<ores::reporting::messaging::report_trade_market_readiness_lookup>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_lookup>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_lookup>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_lookup& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_lookup
wire_traits<ores::reporting::messaging::report_trade_market_readiness_lookup>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_lookup>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readinesses_filter>::write_json(
    const ores::reporting::messaging::report_trade_market_readinesses_filter& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readinesses_filter
wire_traits<ores::reporting::messaging::report_trade_market_readinesses_filter>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readinesses_filter>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readinesses_filter>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readinesses_filter& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readinesses_filter
wire_traits<ores::reporting::messaging::report_trade_market_readinesses_filter>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readinesses_filter>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_event>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_event& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_event
wire_traits<ores::reporting::messaging::report_trade_market_readiness_event>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_event>(text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_event>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_event& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_event
wire_traits<ores::reporting::messaging::report_trade_market_readiness_event>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_trade_market_readiness_event>(
        data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_version_key>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_version_key& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_version_key
wire_traits<ores::reporting::messaging::report_trade_market_readiness_version_key>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_trade_market_readiness_version_key>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_version_key>::write_msgpack(
    const ores::reporting::messaging::report_trade_market_readiness_version_key& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_version_key
wire_traits<ores::reporting::messaging::report_trade_market_readiness_version_key>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::report_trade_market_readiness_version_key>(data);
}

std::string
wire_traits<ores::reporting::messaging::report_trade_market_readiness_versions_filter>::write_json(
    const ores::reporting::messaging::report_trade_market_readiness_versions_filter& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_trade_market_readiness_versions_filter
wire_traits<ores::reporting::messaging::report_trade_market_readiness_versions_filter>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::report_trade_market_readiness_versions_filter>(text);
}

std::string wire_traits<ores::reporting::messaging::report_trade_market_readiness_versions_filter>::
    write_msgpack(
        const ores::reporting::messaging::report_trade_market_readiness_versions_filter& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_trade_market_readiness_versions_filter
wire_traits<ores::reporting::messaging::report_trade_market_readiness_versions_filter>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::report_trade_market_readiness_versions_filter>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_request>::write_json(
    const ores::reporting::messaging::list_report_trade_market_readinesses_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_request>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_report_trade_market_readinesses_request>(text);
}

std::string wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_request>::
    write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readinesses_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_report_trade_market_readinesses_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_response>::write_json(
    const ores::reporting::messaging::list_report_trade_market_readinesses_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_report_trade_market_readinesses_response>(text);
}

std::string wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_response>::
    write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readinesses_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_report_trade_market_readinesses_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_request>::write_json(
    const ores::reporting::messaging::get_report_trade_market_readiness_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_report_trade_market_readiness_request>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_request>::write_msgpack(
    const ores::reporting::messaging::get_report_trade_market_readiness_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_report_trade_market_readiness_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_response>::write_json(
    const ores::reporting::messaging::get_report_trade_market_readiness_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::get_report_trade_market_readiness_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_response>::write_msgpack(
    const ores::reporting::messaging::get_report_trade_market_readiness_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_report_trade_market_readiness_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_request>::
    write_json(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_request>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::get_many_report_trade_market_readinesses_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_request>::
    write_msgpack(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_many_report_trade_market_readinesses_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_response>::
    write_json(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_response>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::get_many_report_trade_market_readinesses_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_response>::
    write_msgpack(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_many_report_trade_market_readinesses_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_request>::write_json(
    const ores::reporting::messaging::put_report_trade_market_readiness_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::put_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::put_report_trade_market_readiness_request>(
        text);
}

std::string
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_request>::write_msgpack(
    const ores::reporting::messaging::put_report_trade_market_readiness_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::put_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::put_report_trade_market_readiness_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_response>::write_json(
    const ores::reporting::messaging::put_report_trade_market_readiness_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::put_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::put_report_trade_market_readiness_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_response>::write_msgpack(
    const ores::reporting::messaging::put_report_trade_market_readiness_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::put_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::put_report_trade_market_readiness_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_request>::
    write_json(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::put_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_request>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::put_many_report_trade_market_readinesses_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_request>::
    write_msgpack(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::put_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::put_many_report_trade_market_readinesses_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_response>::
    write_json(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::put_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_response>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::put_many_report_trade_market_readinesses_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_response>::
    write_msgpack(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::put_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::put_many_report_trade_market_readinesses_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_request>::write_json(
    const ores::reporting::messaging::delete_report_trade_market_readiness_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::delete_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_request>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::delete_report_trade_market_readiness_request>(text);
}

std::string wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_request>::
    write_msgpack(
        const ores::reporting::messaging::delete_report_trade_market_readiness_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::delete_report_trade_market_readiness_request
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::delete_report_trade_market_readiness_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_response>::write_json(
    const ores::reporting::messaging::delete_report_trade_market_readiness_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::delete_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_response>::read_json(
    std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::delete_report_trade_market_readiness_response>(text);
}

std::string wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_response>::
    write_msgpack(
        const ores::reporting::messaging::delete_report_trade_market_readiness_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::delete_report_trade_market_readiness_response
wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::delete_report_trade_market_readiness_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>::
    write_json(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::delete_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>::
    write_msgpack(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::delete_many_report_trade_market_readinesses_request
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::delete_many_report_trade_market_readinesses_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>::
    write_json(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::delete_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>::
    write_msgpack(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::delete_many_report_trade_market_readinesses_response
wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::delete_many_report_trade_market_readinesses_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_request>::
    write_json(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_report_trade_market_readiness_versions_request
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_request>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_report_trade_market_readiness_versions_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_request>::
    write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_report_trade_market_readiness_versions_request
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_report_trade_market_readiness_versions_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_response>::
    write_json(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::list_report_trade_market_readiness_versions_response
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_response>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::list_report_trade_market_readiness_versions_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_response>::
    write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::list_report_trade_market_readiness_versions_response
wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::list_report_trade_market_readiness_versions_response>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_request>::
    write_json(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_version_request
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_request>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::get_report_trade_market_readiness_version_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_request>::
    write_msgpack(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_version_request
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_request>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_report_trade_market_readiness_version_request>(data);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_response>::
    write_json(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_version_response
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_response>::
    read_json(std::string_view text) {
    return object::read_json<
        ores::reporting::messaging::get_report_trade_market_readiness_version_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_response>::
    write_msgpack(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_trade_market_readiness_version_response
wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_response>::
    read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<
        ores::reporting::messaging::get_report_trade_market_readiness_version_response>(data);
}

std::string wire_traits<ores::reporting::messaging::report_unvalued_address>::write_json(
    const ores::reporting::messaging::report_unvalued_address& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_unvalued_address
wire_traits<ores::reporting::messaging::report_unvalued_address>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_unvalued_address>(text);
}

std::string wire_traits<ores::reporting::messaging::report_unvalued_address>::write_msgpack(
    const ores::reporting::messaging::report_unvalued_address& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_unvalued_address
wire_traits<ores::reporting::messaging::report_unvalued_address>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_unvalued_address>(data);
}

std::string wire_traits<ores::reporting::messaging::report_unvalued_trade>::write_json(
    const ores::reporting::messaging::report_unvalued_trade& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_unvalued_trade
wire_traits<ores::reporting::messaging::report_unvalued_trade>::read_json(std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_unvalued_trade>(text);
}

std::string wire_traits<ores::reporting::messaging::report_unvalued_trade>::write_msgpack(
    const ores::reporting::messaging::report_unvalued_trade& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_unvalued_trade
wire_traits<ores::reporting::messaging::report_unvalued_trade>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_unvalued_trade>(data);
}

std::string wire_traits<ores::reporting::messaging::report_book_trade_readiness>::write_json(
    const ores::reporting::messaging::report_book_trade_readiness& v) {
    return object::write_json(v);
}

ores::reporting::messaging::report_book_trade_readiness
wire_traits<ores::reporting::messaging::report_book_trade_readiness>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::report_book_trade_readiness>(text);
}

std::string wire_traits<ores::reporting::messaging::report_book_trade_readiness>::write_msgpack(
    const ores::reporting::messaging::report_book_trade_readiness& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::report_book_trade_readiness
wire_traits<ores::reporting::messaging::report_book_trade_readiness>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::report_book_trade_readiness>(data);
}

std::string wire_traits<ores::reporting::messaging::get_report_book_readiness_request>::write_json(
    const ores::reporting::messaging::get_report_book_readiness_request& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_book_readiness_request
wire_traits<ores::reporting::messaging::get_report_book_readiness_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_report_book_readiness_request>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_book_readiness_request>::write_msgpack(
    const ores::reporting::messaging::get_report_book_readiness_request& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_book_readiness_request
wire_traits<ores::reporting::messaging::get_report_book_readiness_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_report_book_readiness_request>(
        data);
}

std::string wire_traits<ores::reporting::messaging::get_report_book_readiness_response>::write_json(
    const ores::reporting::messaging::get_report_book_readiness_response& v) {
    return object::write_json(v);
}

ores::reporting::messaging::get_report_book_readiness_response
wire_traits<ores::reporting::messaging::get_report_book_readiness_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::reporting::messaging::get_report_book_readiness_response>(text);
}

std::string
wire_traits<ores::reporting::messaging::get_report_book_readiness_response>::write_msgpack(
    const ores::reporting::messaging::get_report_book_readiness_response& v) {
    return object::write_msgpack(v);
}

ores::reporting::messaging::get_report_book_readiness_response
wire_traits<ores::reporting::messaging::get_report_book_readiness_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::reporting::messaging::get_report_book_readiness_response>(
        data);
}

}
