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
#include "ores.iam.api/messaging/external_link_protocol.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"

namespace ores::utility::codec {

std::string wire_traits<ores::iam::messaging::external_link>::write_json(
    const ores::iam::messaging::external_link& v) {
    return object::write_json(v);
}

ores::iam::messaging::external_link
wire_traits<ores::iam::messaging::external_link>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::external_link>(text);
}

std::string wire_traits<ores::iam::messaging::external_link>::write_msgpack(
    const ores::iam::messaging::external_link& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::external_link
wire_traits<ores::iam::messaging::external_link>::read_msgpack(std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::external_link>(data);
}

std::string wire_traits<ores::iam::messaging::verify_my_password_request>::write_json(
    const ores::iam::messaging::verify_my_password_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::verify_my_password_request
wire_traits<ores::iam::messaging::verify_my_password_request>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::verify_my_password_request>(text);
}

std::string wire_traits<ores::iam::messaging::verify_my_password_request>::write_msgpack(
    const ores::iam::messaging::verify_my_password_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::verify_my_password_request
wire_traits<ores::iam::messaging::verify_my_password_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::verify_my_password_request>(data);
}

std::string wire_traits<ores::iam::messaging::verify_my_password_response>::write_json(
    const ores::iam::messaging::verify_my_password_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::verify_my_password_response
wire_traits<ores::iam::messaging::verify_my_password_response>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::verify_my_password_response>(text);
}

std::string wire_traits<ores::iam::messaging::verify_my_password_response>::write_msgpack(
    const ores::iam::messaging::verify_my_password_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::verify_my_password_response
wire_traits<ores::iam::messaging::verify_my_password_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::verify_my_password_response>(data);
}

std::string wire_traits<ores::iam::messaging::link_external_account_request>::write_json(
    const ores::iam::messaging::link_external_account_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::link_external_account_request
wire_traits<ores::iam::messaging::link_external_account_request>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::link_external_account_request>(text);
}

std::string wire_traits<ores::iam::messaging::link_external_account_request>::write_msgpack(
    const ores::iam::messaging::link_external_account_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::link_external_account_request
wire_traits<ores::iam::messaging::link_external_account_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::link_external_account_request>(data);
}

std::string wire_traits<ores::iam::messaging::link_external_account_response>::write_json(
    const ores::iam::messaging::link_external_account_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::link_external_account_response
wire_traits<ores::iam::messaging::link_external_account_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::link_external_account_response>(text);
}

std::string wire_traits<ores::iam::messaging::link_external_account_response>::write_msgpack(
    const ores::iam::messaging::link_external_account_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::link_external_account_response
wire_traits<ores::iam::messaging::link_external_account_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::link_external_account_response>(data);
}

std::string wire_traits<ores::iam::messaging::list_external_links_request>::write_json(
    const ores::iam::messaging::list_external_links_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_external_links_request
wire_traits<ores::iam::messaging::list_external_links_request>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::list_external_links_request>(text);
}

std::string wire_traits<ores::iam::messaging::list_external_links_request>::write_msgpack(
    const ores::iam::messaging::list_external_links_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_external_links_request
wire_traits<ores::iam::messaging::list_external_links_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::list_external_links_request>(data);
}

std::string wire_traits<ores::iam::messaging::list_external_links_response>::write_json(
    const ores::iam::messaging::list_external_links_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::list_external_links_response
wire_traits<ores::iam::messaging::list_external_links_response>::read_json(std::string_view text) {
    return object::read_json<ores::iam::messaging::list_external_links_response>(text);
}

std::string wire_traits<ores::iam::messaging::list_external_links_response>::write_msgpack(
    const ores::iam::messaging::list_external_links_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::list_external_links_response
wire_traits<ores::iam::messaging::list_external_links_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::list_external_links_response>(data);
}

std::string wire_traits<ores::iam::messaging::unlink_external_account_request>::write_json(
    const ores::iam::messaging::unlink_external_account_request& v) {
    return object::write_json(v);
}

ores::iam::messaging::unlink_external_account_request
wire_traits<ores::iam::messaging::unlink_external_account_request>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::unlink_external_account_request>(text);
}

std::string wire_traits<ores::iam::messaging::unlink_external_account_request>::write_msgpack(
    const ores::iam::messaging::unlink_external_account_request& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::unlink_external_account_request
wire_traits<ores::iam::messaging::unlink_external_account_request>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::unlink_external_account_request>(data);
}

std::string wire_traits<ores::iam::messaging::unlink_external_account_response>::write_json(
    const ores::iam::messaging::unlink_external_account_response& v) {
    return object::write_json(v);
}

ores::iam::messaging::unlink_external_account_response
wire_traits<ores::iam::messaging::unlink_external_account_response>::read_json(
    std::string_view text) {
    return object::read_json<ores::iam::messaging::unlink_external_account_response>(text);
}

std::string wire_traits<ores::iam::messaging::unlink_external_account_response>::write_msgpack(
    const ores::iam::messaging::unlink_external_account_response& v) {
    return object::write_msgpack(v);
}

ores::iam::messaging::unlink_external_account_response
wire_traits<ores::iam::messaging::unlink_external_account_response>::read_msgpack(
    std::span<const std::byte> data) {
    return object::read_msgpack<ores::iam::messaging::unlink_external_account_response>(data);
}

}
