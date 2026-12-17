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
#ifndef ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_CODEC_HPP
#define ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_CODEC_HPP

#include "ores.trading.api/domain/generated_schedule.hpp"
#include "ores.trading.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::trading::domain {

/**
 * @brief The members of generated_schedule, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the type's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message whose
 * member is this type encodes it as its own object without knowing the type.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<generated_schedule>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &generated_schedule::version},
        utility::codec::field{"tenant_id", &generated_schedule::tenant_id},
        utility::codec::field{"trade_id", &generated_schedule::trade_id},
        utility::codec::field{"owner_role", &generated_schedule::owner_role},
        utility::codec::field{"owner_number", &generated_schedule::owner_number},
        utility::codec::field{"generated_kind", &generated_schedule::generated_kind},
        utility::codec::field{"source_schedule_role", &generated_schedule::source_schedule_role},
        utility::codec::field{"source_sequence_number",
                              &generated_schedule::source_sequence_number},
        utility::codec::field{"horizon_first", &generated_schedule::horizon_first},
        utility::codec::field{"horizon_last", &generated_schedule::horizon_last},
        utility::codec::field{"calendar_codes", &generated_schedule::calendar_codes},
        utility::codec::field{"computed_at", &generated_schedule::computed_at},
        utility::codec::field{"is_stale", &generated_schedule::is_stale},
        utility::codec::field{"modified_by", &generated_schedule::modified_by},
        utility::codec::field{"performed_by", &generated_schedule::performed_by},
        utility::codec::field{"change_reason_code", &generated_schedule::change_reason_code},
        utility::codec::field{"change_commentary", &generated_schedule::change_commentary},
        utility::codec::field{"recorded_at", &generated_schedule::recorded_at},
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
struct ORES_TRADING_API_EXPORT wire_traits<ores::trading::domain::generated_schedule> {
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

    static std::string write_json(const ores::trading::domain::generated_schedule& v);

    static ores::trading::domain::generated_schedule read_json(std::string_view text);

    static std::string write_msgpack(const ores::trading::domain::generated_schedule& v);

    static ores::trading::domain::generated_schedule read_msgpack(std::span<const std::byte> data);
};

}

#endif
