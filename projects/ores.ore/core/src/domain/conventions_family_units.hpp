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
#ifndef ORES_ORE_CORE_DOMAIN_CONVENTIONS_FAMILY_UNITS_HPP
#define ORES_ORE_CORE_DOMAIN_CONVENTIONS_FAMILY_UNITS_HPP

#include "ores.ore.core/xml/record.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_calendar.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_calendar.hpp"
#include "ores.refdata.api/domain/ibor_index_convention_fixing_calendar.hpp"
#include "ores.refdata.api/domain/swap_convention_fixed_calendar.hpp"
#include "ores.refdata.api/messaging/configuration_document_protocol.hpp"
#include "ores.refdata.api/messaging/conventions_bundle.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <map>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

/**
 * @file conventions_family_units.hpp
 * @brief What each convention family's unit offers the package.
 *
 * Each family has a translation unit of its own that reads the family's
 * elements out of the codec's record and packs them, and unpacks a row and
 * writes it back. The declarations take records and strings alone and name no
 * family type, so the code that walks all the families reflects none of them.
 *
 * The tenor basis swap, the two cross-currency swaps and the commodity future
 * are each one document element held by a central row and its parts, and the FX conventions are a
 * projection that no family holds, so each has a unit of its own that is not
 * part of the table.
 */
namespace ores::ore::domain::conventions_family {

using package_row = refdata::messaging::conventions_bundle_row;

/**
 * @brief How one family packs and joins, as the table in the package states.
 */
struct family_codec {
    std::string_view family;
    void (*pack)(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
    void (*join)(const package_row& row, xml::record_writer& root);
};

void pack_average_ois(const xml::record_reader& root,
                      refdata::messaging::conventions_bundle& bundle);
void join_average_ois(const package_row& row, xml::record_writer& root);

void pack_bma_basis_swap(const xml::record_reader& root,
                         refdata::messaging::conventions_bundle& bundle);
void join_bma_basis_swap(const package_row& row, xml::record_writer& root);

void pack_bond_yield(const xml::record_reader& root,
                     refdata::messaging::conventions_bundle& bundle);
void join_bond_yield(const package_row& row, xml::record_writer& root);

void pack_cds(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_cds(const package_row& row, xml::record_writer& root);

void pack_cms_spread_option(const xml::record_reader& root,
                            refdata::messaging::conventions_bundle& bundle);
void join_cms_spread_option(const package_row& row, xml::record_writer& root);

void pack_commodity_forward(const xml::record_reader& root,
                            refdata::messaging::conventions_bundle& bundle);
void join_commodity_forward(const package_row& row, xml::record_writer& root);

void pack_deposit(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_deposit(const package_row& row, xml::record_writer& root);

void pack_fra(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_fra(const package_row& row, xml::record_writer& root);

void pack_future(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_future(const package_row& row, xml::record_writer& root);

void pack_fx_option(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_fx_option(const package_row& row, xml::record_writer& root);

void pack_ibor_index(const xml::record_reader& root,
                     refdata::messaging::conventions_bundle& bundle);
void join_ibor_index(const std::vector<const package_row*>& rows, xml::record_writer& root);

/// Packs the member rows of IBOR fixing calendars, one family row each.
void pack_ibor_index_fixing_calendar(
    const std::vector<refdata::domain::ibor_index_convention_fixing_calendar>& members,
    refdata::messaging::conventions_bundle& bundle,
    int& sequence);
/// The convention id and the calendar code of one member row.
std::pair<std::string, std::string> unpack_ibor_index_fixing_calendar(const package_row& row);

void pack_inflation_swap(const xml::record_reader& root,
                         refdata::messaging::conventions_bundle& bundle);
void join_inflation_swap(const package_row& row, xml::record_writer& root);

void pack_intraday_power_load(const xml::record_reader& root,
                              refdata::messaging::conventions_bundle& bundle);
void join_intraday_power_load(const package_row& row, xml::record_writer& root);

void pack_ois(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_ois(const package_row& row, xml::record_writer& root);

void pack_overnight_index(const xml::record_reader& root,
                          refdata::messaging::conventions_bundle& bundle);
void join_overnight_index(const package_row& row, xml::record_writer& root);

void pack_swap(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_swap(const std::vector<const package_row*>& rows, xml::record_writer& root);

/// Packs the settlement calendar member rows of cross-currency basis conventions.
void pack_cross_currency_basis_calendar(
    const std::vector<refdata::domain::cross_currency_basis_calendar>& members,
    refdata::messaging::conventions_bundle& bundle,
    int& sequence);
/// The convention id and the calendar code of one member row.
std::pair<boost::uuids::uuid, std::string>
unpack_cross_currency_basis_calendar(const package_row& row);

/// Packs the settlement calendar member rows of cross-currency fix-float conventions.
void pack_cross_currency_fix_float_calendar(
    const std::vector<refdata::domain::cross_currency_fix_float_calendar>& members,
    refdata::messaging::conventions_bundle& bundle,
    int& sequence);
/// The convention id and the calendar code of one member row.
std::pair<boost::uuids::uuid, std::string>
unpack_cross_currency_fix_float_calendar(const package_row& row);

/// Packs the member rows of swap fixed calendars, one family row each.
void pack_swap_fixed_calendar(
    const std::vector<refdata::domain::swap_convention_fixed_calendar>& members,
    refdata::messaging::conventions_bundle& bundle,
    int& sequence);
/// The convention id and the calendar code of one member row.
std::pair<std::string, std::string> unpack_swap_fixed_calendar(const package_row& row);

void pack_swap_index(const xml::record_reader& root,
                     refdata::messaging::conventions_bundle& bundle);
void join_swap_index(const package_row& row, xml::record_writer& root);

void pack_tenor_basis_two_swap(const xml::record_reader& root,
                               refdata::messaging::conventions_bundle& bundle);
void join_tenor_basis_two_swap(const package_row& row, xml::record_writer& root);

void pack_zero(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
void join_zero(const package_row& row, xml::record_writer& root);

void pack_zero_inflation_index(const xml::record_reader& root,
                               refdata::messaging::conventions_bundle& bundle);
void join_zero_inflation_index(const package_row& row, xml::record_writer& root);

void pack_tenor_basis_swap(const xml::record_reader& root,
                           refdata::messaging::conventions_bundle& bundle);

/// The five families a cross-currency fix-float element is: the central
/// convention row, one part per leg, the swap terms both legs share and one
/// row per member of its settlement calendar.
void pack_cross_currency_fix_float(const xml::record_reader& root,
                                   refdata::messaging::conventions_bundle& bundle);

/// Writes the elements of the rows that belong to the five fix-float families.
void join_cross_currency_fix_float(const std::vector<const package_row*>& rows,
                                   xml::record_writer& root);

/// The facts of each cross-currency fix-float swap the rows hold, keyed by the
/// identity the mapper states and without the provisional keys, so two maps of
/// one document compare equal.
std::map<std::string, std::string>
cross_currency_fix_float_facts(const refdata::messaging::conventions_bundle& bundle);

/// The kind of the central convention row of a cross-currency fix-float swap.
inline constexpr std::string_view cross_currency_fix_float_kind = "CROSS_CURRENCY_FIX_FLOAT";

/// The families that are one document element, the cross-currency fix-float.
inline constexpr std::string_view cross_currency_fix_float_families[] = {
    "convention",
    "cross_currency_fix_float_fixed_leg",
    "cross_currency_fix_float_float_leg",
    "cross_currency_fix_float_swap_terms",
    "cross_currency_fix_float_calendar"};

/// The five families a cross-currency basis element is: the central convention
/// row, one part per leg, the swap terms both legs share and one row per
/// member of its settlement calendar.
void pack_cross_currency_basis(const xml::record_reader& root,
                               refdata::messaging::conventions_bundle& bundle);

/// Writes the elements of the rows that belong to the five basis families.
void join_cross_currency_basis(const std::vector<const package_row*>& rows,
                               xml::record_writer& root);

/// The facts of each cross-currency basis swap the rows hold, keyed as the
/// fix-float swap's are.
std::map<std::string, std::string>
cross_currency_basis_facts(const refdata::messaging::conventions_bundle& bundle);

/// The kind of the central convention row of a cross-currency basis swap.
inline constexpr std::string_view cross_currency_basis_kind = "CROSS_CURRENCY_BASIS";

/// The families that are one document element, the cross-currency basis.
inline constexpr std::string_view cross_currency_basis_families[] = {
    "convention",
    "cross_currency_basis_flat_leg",
    "cross_currency_basis_spread_leg",
    "cross_currency_basis_swap_terms",
    "cross_currency_basis_calendar"};

/// The six families a commodity future element is: the central convention row,
/// the contract terms every convention fills, and four optional parts.
void pack_commodity_future(const xml::record_reader& root,
                           refdata::messaging::conventions_bundle& bundle);

/// Writes the elements of the rows that belong to the six commodity future
/// families.
void join_commodity_future(const std::vector<const package_row*>& rows, xml::record_writer& root);

/// The facts of each commodity future the rows hold, keyed as the fix-float
/// swap's are.
std::map<std::string, std::string>
commodity_future_facts(const refdata::messaging::conventions_bundle& bundle);

/// The kind of the central convention row of a commodity future.
inline constexpr std::string_view commodity_future_kind = "COMMODITY_FUTURE";

/// The families that are one document element, the commodity future.
inline constexpr std::string_view commodity_future_families[] = {"convention",
                                                                 "commodity_future_averaging_terms",
                                                                 "commodity_future_contract_terms",
                                                                 "commodity_future_expiry_anchor",
                                                                 "commodity_future_off_peak_index",
                                                                 "commodity_future_option_expiry"};

/// Writes the elements of the rows that belong to the three tenor families.
void join_tenor_basis_swap(const std::vector<const package_row*>& rows, xml::record_writer& root);

/// The families that are one swap element: the convention and its fixed
/// calendar's members.
inline constexpr std::string_view swap_families[] = {"swap", "swap_fixed_calendar"};

/// The families that are one ibor index element: the convention and its
/// fixing calendar's members.
inline constexpr std::string_view ibor_index_families[] = {"ibor_index",
                                                           "ibor_index_fixing_calendar"};

/// The kind of the central convention row of a tenor basis swap.
inline constexpr std::string_view tenor_basis_swap_kind = "TENOR_BASIS_SWAP";

/// The families that are one document element, the tenor basis swap.
inline constexpr std::string_view tenor_basis_swap_families[] = {
    "convention", "tenor_basis_swap_long_short", "tenor_basis_swap_pay_receive"};

/**
 * @brief How one joined kind packs and joins: a document element held by a
 * central convention row and its parts.
 *
 * The central family is in every joined kind's list, so its rows go to each
 * kind's join, and each join keeps the central rows of its own kind.
 */
struct joined_kind {
    std::span<const std::string_view> families;
    void (*pack)(const xml::record_reader& root, refdata::messaging::conventions_bundle& bundle);
    void (*join)(const std::vector<const package_row*>& rows, xml::record_writer& root);
};

inline constexpr joined_kind joined_kinds[] = {
    {tenor_basis_swap_families, &pack_tenor_basis_swap, &join_tenor_basis_swap},
    {swap_families, &pack_swap, &join_swap},
    {ibor_index_families, &pack_ibor_index, &join_ibor_index},
    {cross_currency_fix_float_families,
     &pack_cross_currency_fix_float,
     &join_cross_currency_fix_float},
    {cross_currency_basis_families, &pack_cross_currency_basis, &join_cross_currency_basis},
    {commodity_future_families, &pack_commodity_future, &join_commodity_future},
};

constexpr bool is_in(const joined_kind& kind, std::string_view family) {
    for (const auto f : kind.families)
        if (f == family)
            return true;
    return false;
}

/// Whether a family belongs to a joined kind rather than to the table.
constexpr bool is_joined_family(std::string_view family) {
    for (const auto& kind : joined_kinds)
        if (is_in(kind, family))
            return true;
    return false;
}

std::vector<refdata::messaging::fx_convention> project_fx(const xml::record_reader& root);

void join_fx(const std::vector<refdata::messaging::fx_convention>& fx, xml::record_writer& root);

}

#endif
