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
 * Template: cpp_domain_type_codec.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_REFDATA_API_DOMAIN_IR_VOL_SURFACE_BLUEPRINT_CODEC_HPP
#define ORES_REFDATA_API_DOMAIN_IR_VOL_SURFACE_BLUEPRINT_CODEC_HPP

#include "ores.refdata.api/domain/ir_vol_surface_blueprint.hpp"
#include "ores.refdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::refdata::domain {

/**
 * @brief The members of ir_vol_surface_blueprint, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the type's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message whose
 * member is this type encodes it as its own object without knowing the type.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_vol_surface_blueprint>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &ir_vol_surface_blueprint::version},
        utility::codec::field{"tenant_id", &ir_vol_surface_blueprint::tenant_id},
        utility::codec::field{"id", &ir_vol_surface_blueprint::id},
        utility::codec::field{"output_series_id", &ir_vol_surface_blueprint::output_series_id},
        utility::codec::field{"party_id", &ir_vol_surface_blueprint::party_id},
        utility::codec::field{"name", &ir_vol_surface_blueprint::name},
        utility::codec::field{"currency_code", &ir_vol_surface_blueprint::currency_code},
        utility::codec::field{"volatility_type", &ir_vol_surface_blueprint::volatility_type},
        utility::codec::field{"shift", &ir_vol_surface_blueprint::shift},
        utility::codec::field{"smile_model", &ir_vol_surface_blueprint::smile_model},
        utility::codec::field{"expiry_interpolation",
                              &ir_vol_surface_blueprint::expiry_interpolation},
        utility::codec::field{"source_series_id", &ir_vol_surface_blueprint::source_series_id},
        utility::codec::field{"output_expiries", &ir_vol_surface_blueprint::output_expiries},
        utility::codec::field{"output_terms", &ir_vol_surface_blueprint::output_terms},
        utility::codec::field{"output_strike_levels",
                              &ir_vol_surface_blueprint::output_strike_levels},
        utility::codec::field{"modified_by", &ir_vol_surface_blueprint::modified_by},
        utility::codec::field{"performed_by", &ir_vol_surface_blueprint::performed_by},
        utility::codec::field{"change_reason_code", &ir_vol_surface_blueprint::change_reason_code},
        utility::codec::field{"change_commentary", &ir_vol_surface_blueprint::change_commentary},
        utility::codec::field{"recorded_at", &ir_vol_surface_blueprint::recorded_at},
    };
}

}

namespace ores::utility::codec {

/**
 * @brief The generated codec: what the wire codec resolves to for this type.
 *
 * The functions are declared here and defined in this type's own translation
 * unit, so a translation unit that only sends the type compiles a declaration
 * rather than a second copy of the encoder.
 */
template <>
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::domain::ir_vol_surface_blueprint> {
    /**
     * @brief States that this is a generated codec.
     *
     * A test asserts this rather than the encoding, because the encoding is
     * what the type's own case already round-trips: what it
     * cannot see is whether the seam resolved to this specialisation or fell
     * through to the primary template, and a marker that only this
     * specialisation declares is that answer at compile time.
     */
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::refdata::domain::ir_vol_surface_blueprint& v);

    static ores::refdata::domain::ir_vol_surface_blueprint read_json(std::string_view text);

    static std::string write_msgpack(const ores::refdata::domain::ir_vol_surface_blueprint& v);

    static ores::refdata::domain::ir_vol_surface_blueprint
    read_msgpack(std::span<const std::byte> data);
};

}

#endif
