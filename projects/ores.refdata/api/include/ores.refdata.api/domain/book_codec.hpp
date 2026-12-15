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
#ifndef ORES_REFDATA_API_DOMAIN_BOOK_CODEC_HPP
#define ORES_REFDATA_API_DOMAIN_BOOK_CODEC_HPP

#include "ores.refdata.api/domain/book.hpp"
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
 * @brief The members of book, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the type's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message whose
 * member is this type encodes it as its own object without knowing the type.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<book>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &book::version},
        utility::codec::field{"tenant_id", &book::tenant_id},
        utility::codec::field{"id", &book::id},
        utility::codec::field{"party_id", &book::party_id},
        utility::codec::field{"name", &book::name},
        utility::codec::field{"description", &book::description},
        utility::codec::field{"parent_portfolio_id", &book::parent_portfolio_id},
        utility::codec::field{"owner_unit_id", &book::owner_unit_id},
        utility::codec::field{"functional_currency", &book::functional_currency},
        utility::codec::field{"gl_account_ref", &book::gl_account_ref},
        utility::codec::field{"cost_center", &book::cost_center},
        utility::codec::field{"book_status", &book::book_status},
        utility::codec::field{"regulatory_book_type", &book::regulatory_book_type},
        utility::codec::field{"book_purpose_type", &book::book_purpose_type},
        utility::codec::field{"ledger_feed_type", &book::ledger_feed_type},
        utility::codec::field{"valuation_route", &book::valuation_route},
        utility::codec::field{"is_sweepable", &book::is_sweepable},
        utility::codec::field{"restricts_product_types", &book::restricts_product_types},
        utility::codec::field{"rates_centre_code", &book::rates_centre_code},
        utility::codec::field{"sandbox_id", &book::sandbox_id},
        utility::codec::field{"modified_by", &book::modified_by},
        utility::codec::field{"performed_by", &book::performed_by},
        utility::codec::field{"change_reason_code", &book::change_reason_code},
        utility::codec::field{"change_commentary", &book::change_commentary},
        utility::codec::field{"recorded_at", &book::recorded_at},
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
struct ORES_REFDATA_API_EXPORT wire_traits<ores::refdata::domain::book> {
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

    static std::string write_json(const ores::refdata::domain::book& v);

    static ores::refdata::domain::book read_json(std::string_view text);

    static std::string write_msgpack(const ores::refdata::domain::book& v);

    static ores::refdata::domain::book read_msgpack(std::span<const std::byte> data);
};

}

#endif
