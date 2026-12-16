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
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::ore::domain {

using namespace ores::logging;
using namespace conventions_fields;

refdata::domain::swap_convention conventions_mapper::map_swap(const record_reader& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping swap convention: " << text_of(v, "Id");

    refdata::domain::swap_convention r;
    r.id = text_of(v, "Id");
    r.fixed_frequency = frequency_of(v, "FixedFrequency");
    assign(r.fixed_convention, opt_bdc(v, "FixedConvention"));
    r.fixed_day_count_fraction = day_counter_of(v, "FixedDayCounter");
    r.index = text_of(v, "Index");
    assign(r.float_frequency, opt_frequency(v, "FloatFrequency"));
    assign(r.sub_periods_coupon_type, opt_spelling(v, "SubPeriodsCouponType"));
    set_audit(r);
    return r;
}

conventions_mapper::swap_fixed_calendar_rows
conventions_mapper::map_swap_fixed_calendar(const record_reader& v,
                                            const std::string& convention_id) {
    // The element states the whole calendar; the store holds one row per
    // member, so the joint row is split once it is read.
    swap_fixed_calendar_reading reading;
    auto& fixed_calendar_member = reading.fixed_calendar_member;
    fixed_calendar_member.convention_id = convention_id;
    assign(fixed_calendar_member.calendar_code, opt_calendar(v, "FixedCalendar"));
    set_audit(fixed_calendar_member);

    swap_fixed_calendar_rows r;
    for (auto& code : calendar_members(fixed_calendar_member.calendar_code)) {
        // Two of ORE's names for one calendar give its code twice, and the
        // calendar is a member once.
        if (std::ranges::any_of(r, [&](const auto& x) { return x.calendar_code == code; }))
            continue;
        auto member = fixed_calendar_member;
        member.id = convention_id + "|" + code;
        member.calendar_code = std::move(code);
        r.push_back(std::move(member));
    }
    return r;
}

void conventions_mapper::reverse_swap(const refdata::domain::swap_convention& v,
                                      const std::optional<std::string>& fixed_calendar,
                                      record_writer w) {
    w.set_text("Id", v.id);
    w.set_optional_text("FixedCalendar", fixed_calendar);
    put_enum(w, "FixedFrequency", v.fixed_frequency, "frequency type");
    put_bdc(w, "FixedConvention", v.fixed_convention);
    put_day_counter(w, "FixedDayCounter", v.fixed_day_count_fraction);
    w.set_text("Index", v.index);
    put_enum(w, "FloatFrequency", v.float_frequency, "frequency type");
    put_enum(w, "SubPeriodsCouponType", v.sub_periods_coupon_type, "sub-periods coupon type");
}

namespace conventions_family {

void pack_swap(const record_reader& root, refdata::messaging::conventions_bundle& bundle) {
    int conventions_seen = 0;
    int members_seen = 0;
    for (const auto& x : root.children("Swap")) {
        try {
            auto swap = conventions_mapper::map_swap(x);
            const auto members = conventions_mapper::map_swap_fixed_calendar(x, swap.id);
            pack_row(bundle, "swap", conventions_seen++, swap);
            pack_swap_fixed_calendar(members, bundle, members_seen);
        } catch (const calendar_refused& e) {
            refuse_convention("swap", x, e);
        }
    }
}

void join_swap(const std::vector<const package_row*>& rows, record_writer& root) {
    std::vector<refdata::domain::swap_convention> swaps;
    std::map<std::string, std::vector<std::string>> members;
    for (const auto* row : rows) {
        if (row->family == "swap") {
            swaps.push_back(unpack_row<refdata::domain::swap_convention>(*row));
        } else if (row->family == "swap_fixed_calendar") {
            auto [convention_id, code] = unpack_swap_fixed_calendar(*row);
            members[convention_id].push_back(std::move(code));
        } else {
            throw std::runtime_error(
                std::format("Family \"{}\" is not a swap family.", row->family));
        }
    }
    for (const auto& swap : swaps) {
        std::optional<std::string> fixed_calendar;
        if (auto found = members.find(swap.id); found != members.end()) {
            std::ranges::sort(found->second);
            try {
                fixed_calendar = ore_calendar(
                    root.calendars(), calendar_expression(found->second), "FixedCalendar");
            } catch (const calendar_refused& e) {
                refuse_export("swap", swap.id, e);
                continue;
            }
        }
        conventions_mapper::reverse_swap(swap, fixed_calendar, root.append("Swap"));
    }
}

}

}
