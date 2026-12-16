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
#ifndef ORES_ORE_CORE_DOMAIN_CONVENTIONS_FAMILY_PACK_HPP
#define ORES_ORE_CORE_DOMAIN_CONVENTIONS_FAMILY_PACK_HPP

#include "conventions_family_units.hpp"
#include "ores.ore.core/domain/calendar_fields.hpp"
#include "ores.ore.core/xml/generated/conventions.hpp"
#include "ores.refdata.api/domain/average_ois_convention_codec.hpp"
#include "ores.refdata.api/domain/bma_basis_swap_convention_codec.hpp"
#include "ores.refdata.api/domain/bond_yield_convention_codec.hpp"
#include "ores.refdata.api/domain/cds_convention_codec.hpp"
#include "ores.refdata.api/domain/cms_spread_option_convention_codec.hpp"
#include "ores.refdata.api/domain/commodity_forward_convention_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_averaging_terms_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_contract_terms_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_expiry_anchor_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_off_peak_index_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_option_expiry_codec.hpp"
#include "ores.refdata.api/domain/convention_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_calendar_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_flat_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_spread_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_swap_terms_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_calendar_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_fixed_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_float_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_swap_terms_codec.hpp"
#include "ores.refdata.api/domain/deposit_convention_codec.hpp"
#include "ores.refdata.api/domain/fra_convention_codec.hpp"
#include "ores.refdata.api/domain/future_convention_codec.hpp"
#include "ores.refdata.api/domain/fx_option_convention_codec.hpp"
#include "ores.refdata.api/domain/ibor_index_convention_codec.hpp"
#include "ores.refdata.api/domain/ibor_index_convention_fixing_calendar_codec.hpp"
#include "ores.refdata.api/domain/inflation_swap_convention_codec.hpp"
#include "ores.refdata.api/domain/intraday_power_load_convention_codec.hpp"
#include "ores.refdata.api/domain/ois_convention_codec.hpp"
#include "ores.refdata.api/domain/overnight_index_convention_codec.hpp"
#include "ores.refdata.api/domain/swap_convention_codec.hpp"
#include "ores.refdata.api/domain/swap_convention_fixed_calendar_codec.hpp"
#include "ores.refdata.api/domain/swap_index_convention_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_long_short_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_pay_receive_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_two_swap_convention_codec.hpp"
#include "ores.refdata.api/domain/zero_convention_codec.hpp"
#include "ores.refdata.api/domain/zero_inflation_index_convention_codec.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <format>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

/**
 * @file conventions_family_pack.hpp
 * @brief Packs a family's rows into the bundle and unpacks them again.
 *
 * These are templates over the family's value type, so reflecting a family
 * happens in the unit that names the type and nowhere else.
 */
namespace ores::ore::domain::conventions_family {

/**
 * @brief Logs a convention left out of the import because a calendar it names
 * stands for no platform calendar.
 *
 * The rest of the document still loads; the warning names the convention and
 * the calendar, so the loss is visible.
 */
void refuse_convention(std::string_view family,
                       const xml::record_reader& row,
                       const calendar_refused& refusal);

/**
 * @brief Logs a convention left out of the export because a calendar it names
 * is one ORE reads no name for.
 */
void refuse_export(std::string_view family, std::string_view id, const calendar_refused& refusal);

/**
 * @brief Writes one convention with @p write, first into a scratch document,
 * so a calendar ORE reads no name for leaves this convention out of the
 * export, named, without leaving half of it in the document.
 */
template <typename Write>
void join_or_refuse(xml::record_writer& root,
                    std::string_view family,
                    std::string_view id,
                    Write write) {
    try {
        xml::generated::conventions::conventions trial;
        auto trial_root = xml::record_writer(root.type(), &trial).with_calendars(root.calendars());
        write(trial_root);
    } catch (const calendar_refused& e) {
        refuse_export(family, id, e);
        return;
    }
    write(root);
}

/**
 * @brief One family's elements, mapped and packed in document order.
 */
template <typename Convert>
void pack_family(refdata::messaging::conventions_bundle& bundle,
                 std::string_view family,
                 const std::vector<xml::record_reader>& rows,
                 Convert convert) {
    int sequence = 0;
    for (const auto& row : rows) {
        try {
            bundle.rows.push_back(
                {std::string(family), sequence, ores::utility::codec::json::write(convert(row))});
            ++sequence;
        } catch (const calendar_refused& e) {
            refuse_convention(family, row, e);
        }
    }
}

template <typename Row>
void pack_row(refdata::messaging::conventions_bundle& bundle,
              std::string_view family,
              int sequence,
              const Row& row) {
    bundle.rows.push_back({std::string(family), sequence, ores::utility::codec::json::write(row)});
}

/**
 * @brief One payload as the family's own type.
 *
 * A payload that does not decode is a family that cannot be written, so it
 * throws rather than disappearing from the document.
 */
template <typename Row>
Row unpack_row(const package_row& row) {
    auto decoded = ores::utility::codec::json::read_expected<Row>(row.payload);
    if (!decoded)
        throw std::runtime_error(
            std::format("Conventions payload for family \"{}\" does not decode.", row.family));
    return std::move(*decoded);
}

}

#endif
