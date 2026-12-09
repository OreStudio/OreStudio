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
#ifndef ORES_MARKETDATA_API_DOMAIN_IR_CURVE_CANDIDATE_CODEC_HPP
#define ORES_MARKETDATA_API_DOMAIN_IR_CURVE_CANDIDATE_CODEC_HPP

#include "ores.marketdata.api/domain/ir_curve_candidate.hpp"
#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::marketdata::domain {

/**
 * @brief The members of ir_curve_candidate, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the type's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message whose
 * member is this type encodes it as its own object without knowing the type.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<ir_curve_candidate>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &ir_curve_candidate::version},
        utility::codec::field{"tenant_id", &ir_curve_candidate::tenant_id},
        utility::codec::field{"id", &ir_curve_candidate::id},
        utility::codec::field{"bootstrap_config_id", &ir_curve_candidate::bootstrap_config_id},
        utility::codec::field{"as_of", &ir_curve_candidate::as_of},
        utility::codec::field{"party_id", &ir_curve_candidate::party_id},
        utility::codec::field{"bootstrap_config_version",
                              &ir_curve_candidate::bootstrap_config_version},
        utility::codec::field{"failure_reason", &ir_curve_candidate::failure_reason},
        utility::codec::field{"health_pillars", &ir_curve_candidate::health_pillars},
        utility::codec::field{"modified_by", &ir_curve_candidate::modified_by},
        utility::codec::field{"performed_by", &ir_curve_candidate::performed_by},
        utility::codec::field{"change_reason_code", &ir_curve_candidate::change_reason_code},
        utility::codec::field{"change_commentary", &ir_curve_candidate::change_commentary},
        utility::codec::field{"recorded_at", &ir_curve_candidate::recorded_at},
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
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::domain::ir_curve_candidate> {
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

    static std::string write_json(const ores::marketdata::domain::ir_curve_candidate& v);

    static ores::marketdata::domain::ir_curve_candidate read_json(std::string_view text);

    static std::string write_msgpack(const ores::marketdata::domain::ir_curve_candidate& v);

    static ores::marketdata::domain::ir_curve_candidate
    read_msgpack(std::span<const std::byte> data);
};

}

#endif
