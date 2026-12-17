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
 * Template: cpp_domain_type_codec_roundtrip_tests.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.compute.api/domain/app_version_expected_change_codec.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/sample.hpp"
#include <catch2/catch_test_macros.hpp>
#include <cstddef>
#include <span>
#include <string>

namespace {

using app_version_expected_change_roundtrip_type =
    ores::compute::domain::app_version_expected_change;
using app_version_expected_change_roundtrip_traits =
    ores::utility::codec::wire_traits<app_version_expected_change_roundtrip_type>;

const std::string app_version_expected_change_roundtrip_tags("[codec][roundtrip]");

std::span<const std::byte> app_version_expected_change_roundtrip_bytes(const std::string& s) {
    return {reinterpret_cast<const std::byte*>(s.data()), s.size()};
}

}

static_assert(
    ores::utility::codec::names_every_member<app_version_expected_change_roundtrip_type>(0),
    "app_version_expected_change has a member its wire shape does not name");

TEST_CASE("app_version_expected_change_codec_roundtrip_json_sample",
          app_version_expected_change_roundtrip_tags) {
    const auto v = ores::utility::codec::sample<app_version_expected_change_roundtrip_type>(0);
    CHECK(app_version_expected_change_roundtrip_traits::read_json(
              app_version_expected_change_roundtrip_traits::write_json(v)) == v);
}

TEST_CASE("app_version_expected_change_codec_roundtrip_msgpack_sample",
          app_version_expected_change_roundtrip_tags) {
    const auto v = ores::utility::codec::sample<app_version_expected_change_roundtrip_type>(0);
    const auto packed = app_version_expected_change_roundtrip_traits::write_msgpack(v);
    CHECK(app_version_expected_change_roundtrip_traits::read_msgpack(
              app_version_expected_change_roundtrip_bytes(packed)) == v);
}

TEST_CASE("app_version_expected_change_codec_roundtrip_json_default",
          app_version_expected_change_roundtrip_tags) {
    const app_version_expected_change_roundtrip_type v{};
    CHECK(app_version_expected_change_roundtrip_traits::read_json(
              app_version_expected_change_roundtrip_traits::write_json(v)) == v);
}

TEST_CASE("app_version_expected_change_codec_roundtrip_msgpack_default",
          app_version_expected_change_roundtrip_tags) {
    const app_version_expected_change_roundtrip_type v{};
    const auto packed = app_version_expected_change_roundtrip_traits::write_msgpack(v);
    CHECK(app_version_expected_change_roundtrip_traits::read_msgpack(
              app_version_expected_change_roundtrip_bytes(packed)) == v);
}
