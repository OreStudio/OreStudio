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
#ifndef ORES_REFDATA_CORE_SERVICE_CONVENTIONS_IDENTITY_HPP
#define ORES_REFDATA_CORE_SERVICE_CONVENTIONS_IDENTITY_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.refdata.core/service/conventions_bundle.hpp"
#include <string_view>

namespace ores::refdata::service {

/**
 * @brief The kind a tenor basis swap central row carries.
 */
inline constexpr std::string_view tenor_basis_swap_kind = "TENOR_BASIS_SWAP";

/**
 * @brief Whether a family is the central convention row or a part that names
 * one by id.
 *
 * These are the families apply_composite_conventions writes; the bundle apply
 * passes every other family to its generated unit.
 */
bool is_composite_family(std::string_view family);

/**
 * @brief Writes the central convention rows a bundle carries and every part
 * that names one, resolved to the conventions the party already holds.
 *
 * A convention is identified by its party, its kind and the name it carries in
 * the source document. The mapper states the kind and the name but cannot state
 * the party, so it gives each central row a provisional key and the part rows
 * name their central row by that key. Here the party is known: a central row
 * the party already holds keeps its key, and only a genuinely new convention is
 * given one. Each part is relinked to the key its convention resolved to and
 * takes the key of the part the party already holds for that convention: the
 * one live row of a single part, or the member with the same calendar code of a
 * joint calendar. A second import therefore replaces the rows the first wrote
 * rather than adding a second convention.
 *
 * A document states a convention whole, so after the writes every live part of
 * a carried convention that the bundle omits is closed: a tenor basis swap that
 * moves to the other leg form leaves one form live, and a member a later
 * document drops from a settlement calendar is closed. The close is bitemporal,
 * and a convention the bundle does not carry keeps its parts.
 *
 * The rows are stamped here, because the identity includes the party.
 */
void apply_composite_conventions(const ores::database::context& ctx,
                                 const conventions_bundle& bundle);

}

#endif
