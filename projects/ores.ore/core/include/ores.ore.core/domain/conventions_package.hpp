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
#ifndef ORES_ORE_CORE_DOMAIN_CONVENTIONS_PACKAGE_HPP
#define ORES_ORE_CORE_DOMAIN_CONVENTIONS_PACKAGE_HPP

#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.ore.core/export.hpp"
#include "ores.ore.core/xml/generated/conventions.hpp"
#include "ores.refdata.api/domain/currency_pair_convention.hpp"
#include "ores.refdata.api/messaging/configuration_document_protocol.hpp"
#include "ores.refdata.api/messaging/conventions_bundle.hpp"
#include <string>
#include <vector>

namespace ores::ore::domain {

/// The codec's record for one ORE conventions document.
using conventions = xml::generated::conventions::conventions;

/**
 * @brief One ORE conventions document, split at the family boundary.
 *
 * The bundle carries every family the document holds, one row per stored row,
 * and each row is that family's own payload. A document element that is more
 * than one row of a table, as a tenor basis swap is, arrives as one row per
 * table. This type names no family, so it does not change when the document
 * gains one; the two directions do, and each names every family it carries.
 *
 * The FX conventions are the exception, and are a projection rather than a
 * store. What the document calls one FX convention is a currency pair, that
 * pair's convention, and the calendars the pair advances on, and refdata
 * already holds all three. The projection therefore stays here, out of the
 * bundle, and never crosses to refdata.
 */
struct conventions_package {
    ores::refdata::messaging::conventions_bundle bundle;
    std::vector<ores::refdata::messaging::fx_convention> fx;
};

/**
 * @brief Reads one ORE document into the families it carries.
 *
 * The per-family field conversions are the mapper's, and the FX conventions
 * are kept aside rather than packed. The calendars are read through
 * @p calendars, the map the caller loaded from the reference data.
 */
ORES_ORE_CORE_EXPORT conventions_package split_conventions(const conventions& v,
                                                           const calendar_names& calendars);

/**
 * @brief Writes the families of one package back as an ORE document.
 *
 * The inverse of split_conventions, and the only path from a bundle back to a
 * document. A payload that does not decode into its family's type throws,
 * because a family that cannot be written must not be written as nothing.
 * The calendars are written through @p calendars, the map the caller loaded
 * from the reference data.
 */
ORES_ORE_CORE_EXPORT conventions join_conventions(const conventions_package& p,
                                                  const calendar_names& calendars);

/**
 * @brief The names of the FX conventions the package carries and the store
 * does not keep.
 */
ORES_ORE_CORE_EXPORT std::vector<std::string> skipped_fx_conventions(const conventions_package& p);

/**
 * @brief One currency pair and the reference data rows that make its FX convention.
 *
 * A document states an FX convention as one element, and refdata holds the same
 * facts across a currency pair, that pair's convention and the calendars the pair
 * advances on, so a reader of the store hands the three here.
 */
struct fx_pair_source {
    /// The pair code the convention and the calendars are keyed by.
    std::string pair_code;
    std::string base_currency;
    std::string quote_currency;
    /// Business days to settlement: the longer of the two currencies' own counts.
    int spot_days = 2;
    ores::refdata::domain::currency_pair_convention convention;
    std::vector<std::string> advance_calendars;
};

/**
 * @brief The FX conventions a conventions document states, from the pairs refdata holds.
 *
 * A document names each FX convention, and ORE resolves a name rather than a pair,
 * so one convention is written for each distinct name the document's FX option
 * conventions state, in the currency order that name states. A pair no FX option
 * convention names is written once more under the canonical spelling, which is
 * the one refdata's own readers expect.
 *
 * @param sources Every pair the store holds, with its convention and calendars.
 * @param references The name each FX option convention resolves, in the order the
 * store reads them; a name stated twice is written once.
 */
ORES_ORE_CORE_EXPORT std::vector<ores::refdata::messaging::fx_convention>
fx_conventions(const std::vector<fx_pair_source>& sources,
               const std::vector<std::string>& references);

}

#endif
