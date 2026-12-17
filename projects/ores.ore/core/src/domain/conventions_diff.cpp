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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "conventions_family_units.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include "ores.ore.core/domain/conventions_package.hpp"
#include "ores.refdata.api/domain/convention_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_long_short_codec.hpp"
#include "ores.refdata.api/domain/tenor_basis_swap_pay_receive_codec.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid.hpp>
#include <algorithm>
#include <map>
#include <set>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::ore::domain {

namespace {

/// How often a document states each element, kept apart from how often it
/// leaves one empty.
///
/// ORE reads an empty optional element as an absent one, and a column holds
/// null for both, so an empty element in a document may be dropped by an
/// export or written with the value ORE reads for it.
struct element_tally {
    std::map<std::string, int> stated;
    std::map<std::string, int> empty;
};

element_tally element_counts(const std::string& xml) {
    element_tally tally;
    std::size_t at = 0;
    while ((at = xml.find('<', at)) != std::string::npos) {
        if (xml.compare(at, 4, "<!--") == 0) {
            const auto end = xml.find("-->", at);
            at = end == std::string::npos ? xml.size() : end + 3;
            continue;
        }
        if (at + 1 < xml.size() &&
            (xml[at + 1] == '?' || xml[at + 1] == '!' || xml[at + 1] == '/')) {
            const auto end = xml.find('>', at);
            at = end == std::string::npos ? xml.size() : end + 1;
            continue;
        }
        const std::size_t name_at = at + 1;
        const auto end = xml.find_first_of(" \t\r\n/>", name_at);
        const auto close = end == std::string::npos ? end : xml.find('>', end);
        if (close == std::string::npos) {
            at = xml.size();
            continue;
        }
        const auto name = xml.substr(name_at, end - name_at);
        const auto attributes = std::string_view(xml).substr(end, close - end);
        const bool bare = attributes.find_first_not_of(" \t\r\n/") == std::string_view::npos;
        const auto closing_tag = "</" + name + ">";
        const bool empty = bare && (xml[close - 1] == '/' ||
                                    xml.compare(close + 1, closing_tag.size(), closing_tag) == 0);
        if (!name.empty())
            ++(empty ? tally.empty : tally.stated)[name];
        at = close + 1;
    }
    return tally;
}

int count_of(const std::map<std::string, int>& counts, const std::string& name) {
    const auto found = counts.find(name);
    return found == counts.end() ? 0 : found->second;
}

/// The package without the joined kinds, whose central and part rows carry a
/// provisional key rather than a value.
std::string without_joined_kinds(const conventions_package& p) {
    std::string out;
    for (const auto& row : p.bundle.rows) {
        if (conventions_family::is_joined_family(row.family))
            continue;
        out += row.family + "\x1f" + std::to_string(row.sequence) + "\x1f" + row.payload + "\n";
    }
    return out + ores::utility::codec::json::write(p.fx);
}

template <typename Row>
Row decode(const refdata::messaging::conventions_bundle_row& row) {
    auto decoded = ores::utility::codec::json::read_expected<Row>(row.payload);
    if (!decoded)
        throw std::runtime_error("A conventions payload does not decode: " + row.family);
    return std::move(*decoded);
}

/// A tenor basis swap's facts, keyed by the identity the mapper states.
///
/// The mapper mints a provisional key for the central row and the part rows
/// reach it by that key, so two maps of one document agree on the key only
/// within a single map. What two maps do agree on is the stated identity, the
/// kind and the name, so the comparison pairs the conventions by that and drops
/// the provisional keys before it compares the rest.
std::map<std::string, std::string> tenor_basis_swap_facts(const conventions_package& p) {
    std::vector<refdata::domain::tenor_basis_swap_pay_receive> pay_receives;
    std::vector<refdata::domain::tenor_basis_swap_long_short> long_shorts;
    for (const auto& row : p.bundle.rows) {
        if (row.family == "tenor_basis_swap_pay_receive")
            pay_receives.push_back(decode<refdata::domain::tenor_basis_swap_pay_receive>(row));
        else if (row.family == "tenor_basis_swap_long_short")
            long_shorts.push_back(decode<refdata::domain::tenor_basis_swap_long_short>(row));
    }

    std::map<std::string, std::string> out;
    for (const auto& row : p.bundle.rows) {
        if (row.family != "convention")
            continue;
        const auto c = decode<refdata::domain::convention>(row);
        if (c.identity.kind_code != conventions_family::tenor_basis_swap_kind)
            continue;
        refdata::messaging::tenor_basis_swap_convention_item item;
        auto central = c;
        central.identity.id = boost::uuids::uuid{};
        item.convention = central;
        for (const auto& part : pay_receives) {
            if (part.identity.convention_id != c.identity.id)
                continue;
            auto copy = part;
            copy.identity.id = boost::uuids::uuid{};
            copy.identity.convention_id = boost::uuids::uuid{};
            item.pay_receive.push_back(copy);
        }
        for (const auto& part : long_shorts) {
            if (part.identity.convention_id != c.identity.id)
                continue;
            auto copy = part;
            copy.identity.id = boost::uuids::uuid{};
            copy.identity.convention_id = boost::uuids::uuid{};
            item.long_short.push_back(copy);
        }
        out[c.identity.kind_code + "\x1f" + c.payload.name] =
            ores::utility::codec::json::write(item);
    }
    return out;
}

} // namespace

std::string conventions_difference(const conventions& original,
                                   const conventions& exported,
                                   const std::string& path,
                                   const calendar_names& calendars) {
    // Nothing the document carries may be missing from the export, and the
    // export may not invent an element the document did not have. This is what
    // catches a category the mapper reads and does not model: the mapper is
    // free to normalise a value, and not free to drop one.
    const auto from_document = element_counts(conventions_mapper::write(original));
    const auto from_export = element_counts(conventions_mapper::write(exported));
    std::set<std::string> names;
    for (const auto* counts :
         {&from_document.stated, &from_document.empty, &from_export.stated, &from_export.empty})
        for (const auto& [name, count] : *counts)
            names.insert(name);
    for (const auto& name : names) {
        const int stated = count_of(from_document.stated, name);
        const int empty = count_of(from_document.empty, name);
        const int written = count_of(from_export.stated, name) + count_of(from_export.empty, name);
        if (stated + empty == 0)
            return path + ": the export writes <" + name + ">, which the document did not have";
        if (written < stated || written > stated + empty)
            return path + ": <" + name + "> appears " + std::to_string(stated + empty) +
                   " time(s) in the document and " + std::to_string(written) + " in the export";
    }

    // The two documents are the same when the same mapper reads the same
    // conventions out of each, field for field. The mapper collapses ORE's boolean spellings and
    // its enum aliases to the canonical codes the refdata columns hold, and
    // that normalisation is deliberate and carries the same information, so
    // comparing the mapped values tolerates it. A value the mapper got wrong
    // survives neither direction, so this catches it.
    const auto mapped_document = split_conventions(original, calendars);
    const auto mapped_export = split_conventions(exported, calendars);
    if (without_joined_kinds(mapped_document) != without_joined_kinds(mapped_export))
        return path + ": the export reads back as different conventions";

    if (tenor_basis_swap_facts(mapped_document) != tenor_basis_swap_facts(mapped_export))
        return path + ": the export reads back as a different tenor basis swap";

    if (conventions_family::cross_currency_fix_float_facts(mapped_document.bundle) !=
        conventions_family::cross_currency_fix_float_facts(mapped_export.bundle))
        return path + ": the export reads back as a different cross-currency fix-float swap";

    if (conventions_family::cross_currency_basis_facts(mapped_document.bundle) !=
        conventions_family::cross_currency_basis_facts(mapped_export.bundle))
        return path + ": the export reads back as a different cross-currency basis swap";

    if (conventions_family::commodity_future_facts(mapped_document.bundle) !=
        conventions_family::commodity_future_facts(mapped_export.bundle))
        return path + ": the export reads back as a different commodity future";

    return {};
}

}
