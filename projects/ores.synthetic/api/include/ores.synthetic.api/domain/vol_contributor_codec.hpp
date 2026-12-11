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
#ifndef ORES_SYNTHETIC_API_DOMAIN_VOL_CONTRIBUTOR_CODEC_HPP
#define ORES_SYNTHETIC_API_DOMAIN_VOL_CONTRIBUTOR_CODEC_HPP

#include "ores.synthetic.api/domain/vol_contributor.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::synthetic::domain {

/**
 * @brief The members of vol_contributor, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the type's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message whose
 * member is this type encodes it as its own object without knowing the type.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<vol_contributor>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &vol_contributor::version},
        utility::codec::field{"tenant_id", &vol_contributor::tenant_id},
        utility::codec::field{"id", &vol_contributor::id},
        utility::codec::field{"party_id", &vol_contributor::party_id},
        utility::codec::field{"provider_code", &vol_contributor::provider_code},
        utility::codec::field{"surface_kind", &vol_contributor::surface_kind},
        utility::codec::field{"noise", &vol_contributor::noise},
        utility::codec::field{"wing_widening", &vol_contributor::wing_widening},
        utility::codec::field{"expiry_widening", &vol_contributor::expiry_widening},
        utility::codec::field{"quote_step", &vol_contributor::quote_step},
        utility::codec::field{"missing_probability", &vol_contributor::missing_probability},
        utility::codec::field{"stale_probability", &vol_contributor::stale_probability},
        utility::codec::field{"outlier_probability", &vol_contributor::outlier_probability},
        utility::codec::field{"outlier_size", &vol_contributor::outlier_size},
        utility::codec::field{"bias", &vol_contributor::bias},
        utility::codec::field{"modified_by", &vol_contributor::modified_by},
        utility::codec::field{"performed_by", &vol_contributor::performed_by},
        utility::codec::field{"change_reason_code", &vol_contributor::change_reason_code},
        utility::codec::field{"change_commentary", &vol_contributor::change_commentary},
        utility::codec::field{"recorded_at", &vol_contributor::recorded_at},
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
struct ORES_SYNTHETIC_API_EXPORT wire_traits<ores::synthetic::domain::vol_contributor> {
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

    static std::string write_json(const ores::synthetic::domain::vol_contributor& v);

    static ores::synthetic::domain::vol_contributor read_json(std::string_view text);

    static std::string write_msgpack(const ores::synthetic::domain::vol_contributor& v);

    static ores::synthetic::domain::vol_contributor read_msgpack(std::span<const std::byte> data);
};

}

#endif
