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
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::refdata::messaging::regenerate_calendar_dates_request>::write_json(
    const ores::refdata::messaging::regenerate_calendar_dates_request& v) {
    return object::write_json(v);
}

ores::refdata::messaging::regenerate_calendar_dates_request
wire_traits<ores::refdata::messaging::regenerate_calendar_dates_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::refdata::messaging::regenerate_calendar_dates_request>(text);
}

std::string wire_traits<ores::refdata::messaging::regenerate_calendar_dates_request>::write_msgpack(
    const ores::refdata::messaging::regenerate_calendar_dates_request& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::regenerate_calendar_dates_request
wire_traits<ores::refdata::messaging::regenerate_calendar_dates_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::regenerate_calendar_dates_request>(data);
}

std::string wire_traits<ores::refdata::messaging::regenerate_calendar_dates_response>::write_json(
    const ores::refdata::messaging::regenerate_calendar_dates_response& v) {
    return object::write_json(v);
}

ores::refdata::messaging::regenerate_calendar_dates_response
wire_traits<ores::refdata::messaging::regenerate_calendar_dates_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::refdata::messaging::regenerate_calendar_dates_response>(text);
}

std::string
wire_traits<ores::refdata::messaging::regenerate_calendar_dates_response>::write_msgpack(
    const ores::refdata::messaging::regenerate_calendar_dates_response& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::regenerate_calendar_dates_response
wire_traits<ores::refdata::messaging::regenerate_calendar_dates_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::regenerate_calendar_dates_response>(data);
}

std::string wire_traits<ores::refdata::messaging::purge_calendar_date_copies_request>::write_json(
    const ores::refdata::messaging::purge_calendar_date_copies_request& v) {
    return object::write_json(v);
}

ores::refdata::messaging::purge_calendar_date_copies_request
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::refdata::messaging::purge_calendar_date_copies_request>(text);
}

std::string
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_request>::write_msgpack(
    const ores::refdata::messaging::purge_calendar_date_copies_request& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::purge_calendar_date_copies_request
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::purge_calendar_date_copies_request>(data);
}

std::string wire_traits<ores::refdata::messaging::purge_calendar_date_copies_response>::write_json(
    const ores::refdata::messaging::purge_calendar_date_copies_response& v) {
    return object::write_json(v);
}

ores::refdata::messaging::purge_calendar_date_copies_response
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::refdata::messaging::purge_calendar_date_copies_response>(text);
}

std::string
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_response>::write_msgpack(
    const ores::refdata::messaging::purge_calendar_date_copies_response& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::purge_calendar_date_copies_response
wire_traits<ores::refdata::messaging::purge_calendar_date_copies_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::purge_calendar_date_copies_response>(
        data);
}

std::string wire_traits<ores::refdata::messaging::calendar_days_change>::write_json(
    const ores::refdata::messaging::calendar_days_change& v) {
    return object::write_json(v);
}

ores::refdata::messaging::calendar_days_change
wire_traits<ores::refdata::messaging::calendar_days_change>::read_json(std::string_view text) {
    return object::read_json<ores::refdata::messaging::calendar_days_change>(text);
}

std::string wire_traits<ores::refdata::messaging::calendar_days_change>::write_msgpack(
    const ores::refdata::messaging::calendar_days_change& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::calendar_days_change
wire_traits<ores::refdata::messaging::calendar_days_change>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::calendar_days_change>(data);
}

std::string wire_traits<ores::refdata::messaging::calendar_days_changed_event>::write_json(
    const ores::refdata::messaging::calendar_days_changed_event& v) {
    return object::write_json(v);
}

ores::refdata::messaging::calendar_days_changed_event
wire_traits<ores::refdata::messaging::calendar_days_changed_event>::read_json(
    std::string_view text) {
    return object::read_json<ores::refdata::messaging::calendar_days_changed_event>(text);
}

std::string wire_traits<ores::refdata::messaging::calendar_days_changed_event>::write_msgpack(
    const ores::refdata::messaging::calendar_days_changed_event& v) {
    return object::write_msgpack(v);
}

ores::refdata::messaging::calendar_days_changed_event
wire_traits<ores::refdata::messaging::calendar_days_changed_event>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::refdata::messaging::calendar_days_changed_event>(data);
}

}
