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
#include "conventions_family_pack.hpp"
#include "conventions_family_units.hpp"
#include "conventions_fields.hpp"
#include "ores.ore.core/domain/calendar_fields.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include <algorithm>
#include <format>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::ore::domain {

using namespace ores::logging;
using namespace conventions_fields;

refdata::domain::ibor_index_convention conventions_mapper::map_ibor_index(const record_reader& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping IBOR index convention: " << text_of(v, "Id");

    refdata::domain::ibor_index_convention r;
    r.id = text_of(v, "Id");
    r.day_count_fraction = day_counter_of(v, "DayCounter");
    r.settlement_days = integer_of(v, "SettlementDays");
    r.business_day_convention = bdc_of(v, "BusinessDayConvention");
    r.end_of_month = flag_of(v, "EndOfMonth");
    set_audit(r);
    return r;
}

conventions_mapper::ibor_index_fixing_calendar_rows
conventions_mapper::map_ibor_index_fixing_calendar(const record_reader& v,
                                                   const std::string& convention_id) {
    // The element states the whole calendar; the store holds one row per
    // member, so the joint row is split once it is read.
    ibor_index_fixing_calendar_reading reading;
    auto& fixing_calendar_member = reading.fixing_calendar_member;
    fixing_calendar_member.convention_id = convention_id;
    fixing_calendar_member.calendar_code = calendar_of(v, "FixingCalendar");
    set_audit(fixing_calendar_member);

    ibor_index_fixing_calendar_rows r;
    for (auto& code : calendar_members(fixing_calendar_member.calendar_code)) {
        // Two of ORE's names for one calendar give its code twice, and the
        // calendar is a member once.
        if (std::ranges::any_of(r, [&](const auto& x) { return x.calendar_code == code; }))
            continue;
        auto member = fixing_calendar_member;
        member.id = convention_id + "|" + code;
        member.calendar_code = std::move(code);
        r.push_back(std::move(member));
    }
    return r;
}

void conventions_mapper::reverse_ibor_index(const refdata::domain::ibor_index_convention& v,
                                            const std::string& fixing_calendar,
                                            record_writer w) {
    w.set_text("Id", v.id);
    w.set_text("FixingCalendar", fixing_calendar);
    put_day_counter(w, "DayCounter", v.day_count_fraction);
    w.set_integer("SettlementDays", v.settlement_days);
    put_bdc(w, "BusinessDayConvention", v.business_day_convention);
    w.set_flag("EndOfMonth", v.end_of_month);
}

namespace conventions_family {

void pack_ibor_index(const record_reader& root, refdata::messaging::conventions_bundle& bundle) {
    int conventions_seen = 0;
    int members_seen = 0;
    for (const auto& x : root.children("IborIndex")) {
        try {
            auto index = conventions_mapper::map_ibor_index(x);
            const auto members = conventions_mapper::map_ibor_index_fixing_calendar(x, index.id);
            if (members.empty())
                throw calendar_refused("The IborIndex " + index.id + " states no fixing calendar.");
            pack_row(bundle, "ibor_index", conventions_seen++, index);
            pack_ibor_index_fixing_calendar(members, bundle, members_seen);
        } catch (const calendar_refused& e) {
            refuse_convention("ibor_index", x, e);
        }
    }
}

void join_ibor_index(const std::vector<const package_row*>& rows, record_writer& root) {
    std::vector<refdata::domain::ibor_index_convention> indices;
    std::map<std::string, std::vector<std::string>> members;
    for (const auto* row : rows) {
        if (row->family == "ibor_index") {
            indices.push_back(unpack_row<refdata::domain::ibor_index_convention>(*row));
        } else if (row->family == "ibor_index_fixing_calendar") {
            auto [convention_id, code] = unpack_ibor_index_fixing_calendar(*row);
            members[convention_id].push_back(std::move(code));
        } else {
            throw std::runtime_error(
                std::format("Family \"{}\" is not an ibor index family.", row->family));
        }
    }
    for (const auto& index : indices) {
        std::string fixing_calendar;
        try {
            auto found = members.find(index.id);
            if (found == members.end())
                throw calendar_refused("The ibor index " + index.id + " holds no fixing calendar.");
            std::ranges::sort(found->second);
            fixing_calendar = ore_calendar(
                root.calendars(), calendar_expression(found->second), "FixingCalendar");
        } catch (const calendar_refused& e) {
            refuse_export("ibor_index", index.id, e);
            continue;
        }
        conventions_mapper::reverse_ibor_index(index, fixing_calendar, root.append("IborIndex"));
    }
}

}

}
