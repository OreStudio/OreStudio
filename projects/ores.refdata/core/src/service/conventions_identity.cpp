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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "conventions_identity.hpp"
#include "conventions_row_helpers.hpp"
#include "ores.refdata.api/domain/commodity_future_averaging_terms_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_contract_terms_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_expiry_anchor_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_off_peak_index_codec.hpp"
#include "ores.refdata.api/domain/commodity_future_option_expiry_codec.hpp"
#include "ores.refdata.api/domain/convention_codec.hpp"
#include "ores.refdata.api/domain/convention_family_registry.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_calendar_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_flat_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_spread_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_basis_swap_terms_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_calendar_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_fixed_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_float_leg_codec.hpp"
#include "ores.refdata.api/domain/cross_currency_fix_float_swap_terms_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_long_short_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_pay_receive_codec.hpp"
#include "ores.refdata.core/repository/commodity_future_averaging_terms_repository.hpp"
#include "ores.refdata.core/repository/commodity_future_contract_terms_repository.hpp"
#include "ores.refdata.core/repository/commodity_future_expiry_anchor_repository.hpp"
#include "ores.refdata.core/repository/commodity_future_off_peak_index_repository.hpp"
#include "ores.refdata.core/repository/commodity_future_option_expiry_repository.hpp"
#include "ores.refdata.core/repository/convention_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_basis_calendar_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_basis_flat_leg_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_basis_spread_leg_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_basis_swap_terms_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_fix_float_calendar_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_fix_float_fixed_leg_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_fix_float_float_leg_repository.hpp"
#include "ores.refdata.core/repository/cross_currency_fix_float_swap_terms_repository.hpp"
#include "ores.refdata.core/repository/tenor_basis_swap_long_short_repository.hpp"
#include "ores.refdata.core/repository/tenor_basis_swap_pay_receive_repository.hpp"
#include "ores.refdata.core/service/convention_service.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "shared_helpers.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <set>
#include <stdexcept>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

namespace ores::refdata::service {

using namespace ores::refdata::repository;

namespace {

constexpr std::string_view composite_central_family = "convention";

/**
 * @brief One family of rows that name a composite convention's central row by id.
 */
template <typename Row, typename Repository>
struct composite_part {
    using row_type = Row;
    using repository_type = Repository;
    std::string_view family;
};

constexpr auto composite_parts = std::tuple{
    composite_part<domain::commodity_future_averaging_terms,
                   commodity_future_averaging_terms_repository>{"commodity_future_averaging_terms"},
    composite_part<domain::commodity_future_contract_terms,
                   commodity_future_contract_terms_repository>{"commodity_future_contract_terms"},
    composite_part<domain::commodity_future_expiry_anchor,
                   commodity_future_expiry_anchor_repository>{"commodity_future_expiry_anchor"},
    composite_part<domain::commodity_future_off_peak_index,
                   commodity_future_off_peak_index_repository>{"commodity_future_off_peak_index"},
    composite_part<domain::commodity_future_option_expiry,
                   commodity_future_option_expiry_repository>{"commodity_future_option_expiry"},
    composite_part<domain::cross_currency_basis_calendar, cross_currency_basis_calendar_repository>{
        "cross_currency_basis_calendar"},
    composite_part<domain::cross_currency_basis_flat_leg, cross_currency_basis_flat_leg_repository>{
        "cross_currency_basis_flat_leg"},
    composite_part<domain::cross_currency_basis_spread_leg,
                   cross_currency_basis_spread_leg_repository>{"cross_currency_basis_spread_leg"},
    composite_part<domain::cross_currency_basis_swap_terms,
                   cross_currency_basis_swap_terms_repository>{"cross_currency_basis_swap_terms"},
    composite_part<domain::cross_currency_fix_float_calendar,
                   cross_currency_fix_float_calendar_repository>{
        "cross_currency_fix_float_calendar"},
    composite_part<domain::cross_currency_fix_float_fixed_leg,
                   cross_currency_fix_float_fixed_leg_repository>{
        "cross_currency_fix_float_fixed_leg"},
    composite_part<domain::cross_currency_fix_float_float_leg,
                   cross_currency_fix_float_float_leg_repository>{
        "cross_currency_fix_float_float_leg"},
    composite_part<domain::cross_currency_fix_float_swap_terms,
                   cross_currency_fix_float_swap_terms_repository>{
        "cross_currency_fix_float_swap_terms"},
    composite_part<domain::tenor_basis_swap_long_short, tenor_basis_swap_long_short_repository>{
        "tenor_basis_swap_long_short"},
    composite_part<domain::tenor_basis_swap_pay_receive, tenor_basis_swap_pay_receive_repository>{
        "tenor_basis_swap_pay_receive"}};

consteval bool is_by_id_family(std::string_view key) {
    for (const auto& f : domain::convention_families)
        if (f.key == key)
            return f.write_mode == domain::convention_write_mode::by_id;
    return false;
}

consteval std::size_t by_id_family_count() {
    std::size_t n = 0;
    for (const auto& f : domain::convention_families)
        if (f.write_mode == domain::convention_write_mode::by_id)
            ++n;
    return n;
}

// Every by_id family but the central one is a part, and every part is by_id,
// so a family added to the registry must be added here too.
static_assert(is_by_id_family(composite_central_family), "The central family is written by id.");
static_assert(std::tuple_size_v<decltype(composite_parts)> + 1 == by_id_family_count(),
              "Every by_id family but the central one is a composite part.");
static_assert(std::apply([](const auto&... p) { return (is_by_id_family(p.family) && ...); },
                         composite_parts),
              "Every composite part is written by id.");

/**
 * @brief Decodes and stamps every payload a family carries.
 */
template <typename Row>
std::vector<Row> decode_family(const ores::database::context& ctx,
                               const conventions_bundle& bundle,
                               std::string_view family) {
    std::vector<Row> rows;
    for (const auto& row : bundle.rows) {
        if (row.family != family)
            continue;
        auto decoded = ores::utility::codec::json::try_read<Row>(row.payload);
        if (!decoded)
            throw std::runtime_error("Bundle payload for family \"" + std::string(family) +
                                     "\" does not decode.");
        // A grouped row keeps its security fields in a member, so the stamp
        // has to walk into it; stamp_document does, and does nothing extra
        // to a flat row.
        ores::service::messaging::stamp_document(*decoded, ctx);
        rows.push_back(std::move(*decoded));
    }
    return rows;
}

/**
 * @brief Relinks one family's rows to the conventions their keys resolved to,
 * and gives each the key of the row the party already holds.
 *
 * A joint calendar holds one member per calendar code, so a member keeps the
 * key of the held member with the same code; every other part holds one live
 * row per convention, which it keeps.
 */
template <typename Row, typename Repository>
void relink(const ores::database::context& ctx,
            Repository& repo,
            std::vector<Row>& rows,
            const std::map<std::string, boost::uuids::uuid>& resolved) {
    for (auto& row : rows) {
        auto& key = row_identity(row);
        const auto it = resolved.find(boost::uuids::to_string(key.convention_id));
        if (it == resolved.end())
            throw std::runtime_error("A convention part names a central row the bundle does "
                                     "not carry.");
        key.convention_id = it->second;
        const auto held =
            repo.read_latest_by_convention_id(ctx,
                                              boost::uuids::to_string(it->second),
                                              0,
                                              std::numeric_limits<std::uint32_t>::max(),
                                              {},
                                              std::nullopt);
        key.id = new_uuid();
        for (const auto& h : held) {
            if constexpr (requires { row.calendar_code; }) {
                if (h.calendar_code != row.calendar_code)
                    continue;
            }
            key.id = row_identity(h).id;
            break;
        }
    }
}

/**
 * @brief Closes each live row of a carried convention that the bundle omits.
 */
template <typename Repository>
void close_omitted(const ores::database::context& ctx,
                   Repository& repo,
                   const std::set<std::string>& conventions,
                   const std::set<std::string>& written) {
    for (const auto& convention : conventions) {
        const auto live = repo.read_latest_by_convention_id(
            ctx, convention, 0, std::numeric_limits<std::uint32_t>::max(), {}, std::nullopt);
        for (const auto& row : live) {
            const auto id = boost::uuids::to_string(row_identity(row).id);
            if (!written.contains(id))
                repo.remove(ctx, id);
        }
    }
}

}

bool is_composite_family(std::string_view family) {
    if (family == composite_central_family)
        return true;
    return std::apply([&](const auto&... p) { return ((p.family == family) || ...); },
                      composite_parts);
}

void apply_composite_conventions(const ores::database::context& ctx,
                                 const conventions_bundle& bundle) {
    auto central = decode_family<domain::convention>(ctx, bundle, composite_central_family);

    convention_service conventions(ctx);
    std::map<std::string, boost::uuids::uuid> resolved;
    std::set<std::string> carried;
    for (auto& c : central) {
        const auto provisional = boost::uuids::to_string(c.identity.id);
        const auto existing = conventions.find_convention_by_code(
            c.identity.party_id, c.identity.kind_code, c.payload.name);
        c.identity.id = existing ? existing->identity.id : new_uuid();
        resolved[provisional] = c.identity.id;
        carried.insert(boost::uuids::to_string(c.identity.id));
    }

    // Every part is decoded and relinked before any write, so a part that names
    // no carried convention refuses the bundle before the store changes.
    auto parts = std::apply(
        [&](const auto&... p) {
            return std::tuple{[&](const auto& part) {
                using part_type = std::remove_cvref_t<decltype(part)>;
                typename part_type::repository_type repo;
                auto rows = decode_family<typename part_type::row_type>(ctx, bundle, part.family);
                relink(ctx, repo, rows, resolved);
                return rows;
            }(p)...};
        },
        composite_parts);

    // The central rows are written before their parts, because a part names
    // its central row.
    replace_rows_by_id(ctx, convention_repository(), std::move(central));
    [&]<std::size_t... I>(std::index_sequence<I...>) {
        (
            [&] {
                using part_type = std::tuple_element_t<I, decltype(composite_parts)>;
                typename part_type::repository_type repo;
                auto& rows = std::get<I>(parts);
                std::set<std::string> written;
                for (const auto& row : rows)
                    written.insert(boost::uuids::to_string(row_identity(row).id));
                replace_rows_by_id(ctx, repo, std::move(rows));
                close_omitted(ctx, repo, carried, written);
            }(),
            ...);
    }(std::make_index_sequence<std::tuple_size_v<decltype(composite_parts)>>{});
}

}
