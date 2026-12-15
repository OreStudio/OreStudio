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
 * Template: cpp_domain_type_table.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.refdata.api/domain/book_table.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <fort.hpp>

namespace ores::refdata::domain {


std::string convert_to_table(const std::vector<book>& v) {
    fort::char_table table;
    table.set_border_style(FT_BASIC_STYLE);

    table << fort::header << "Name" << "Party" << "Currency" << "Status" << "Regulatory Book Type"
          << "Book Purpose Type" << "Ledger Feed Type" << "Valuation Route" << "Sweepable"
          << "Rates Centre" << "Modified By" << "Version" << fort::endr;

    for ([[maybe_unused]] const auto& bk : v) {
        table << bk.name << boost::uuids::to_string(bk.party_id) << bk.functional_currency
              << bk.book_status << bk.regulatory_book_type << bk.book_purpose_type
              << bk.ledger_feed_type << bk.valuation_route << (bk.is_sweepable ? "true" : "false")
              << bk.rates_centre_code << bk.modified_by << bk.version << fort::endr;
    }
    return table.to_string();
}

}
