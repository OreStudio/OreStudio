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
#ifndef ORES_REFDATA_CORE_SERVICE_BUSINESS_DAY_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_BUSINESS_DAY_SERVICE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.refdata.api/domain/calendar_date.hpp"
#include "ores.refdata.api/domain/calendar_name.hpp"
#include "ores.refdata.api/messaging/business_day_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include <cstddef>
#include <functional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::refdata::service {

/// The code of the calendar that never closes, as ORE names it.
inline constexpr std::string_view null_calendar_code = "NullCalendar";

/// The most expressions one request may hold.
inline constexpr std::size_t max_business_day_expressions = 1000;

/**
 * @brief Answers the business days of calendar expressions as one bit per
 * day, for a caller that computes dates in bulk.
 *
 * The days of a calendar are those the party of the caller reads: the read
 * of @c calendar_day_service, which this service does not repeat. A calendar
 * is read once for the whole request, whatever the count of expressions
 * that name it.
 *
 * An expression is one calendar code, or several joined by commas; white
 * space around a code is not part of it. A join answers over the days all of its
 * members hold, and a day is a business day when it is one in every member.
 * @c null_calendar_code closes no day and narrows no horizon; alone, it
 * answers over the years 1900 to 2199.
 *
 * A member is read first as the code of a calendar. A member with no days
 * under that code is read as a calendar name of ORE, such as @c UK or
 * @c London @c stock @c exchange, and answers with the calendar the name stands
 * for. A calendar code of the party therefore wins over an ORE name of the
 * same spelling. A name matches by its exact spelling, as the calendar
 * parser of ORE matches it. The names are read once for the request, and
 * only when a member needs them.
 *
 * An expression may wrap its members in @c JoinHolidays(...) or
 * @c JoinBusinessDays(...), as an index convention of ORE writes a joint
 * calendar. Both answer as a join by commas, because the calendar parser of
 * ORE reads both that way (OREData, calendarparser.cpp, parseCalendar).
 *
 * An expression is refused, with a reason that names what failed, when it
 * names no calendar, when a member has no days for this party, when a member
 * is a name that stands for no calendar the platform defines, when the days
 * of a member do not cover every day from its first to its last, and when the
 * members of a join share no day. A refusal answers that expression alone.
 * A failure to read the days or the names is not a refusal: it throws, and
 * the request fails.
 */
class ORES_REFDATA_CORE_EXPORT business_day_service {
public:
    using context = ores::database::context;

    /// Reads the days of one calendar in date order; empty when it has none.
    using day_source = std::function<std::vector<domain::calendar_date>(const std::string&)>;

    /// Reads the calendar names of ORE, each with the calendar it stands for.
    using name_source = std::function<std::vector<domain::calendar_name>()>;

    /// Reads the days of a calendar, and the calendar names, as the party of
    /// @p ctx reads them.
    explicit business_day_service(const context& ctx);

    /// Reads the days of a calendar from @p days and the calendar names from
    /// @p names; with no @p names, no member is read as a name.
    explicit business_day_service(day_source days, name_source names = {});

    /// One answer per expression, in the order given.
    ///
    /// @throws std::invalid_argument if there are more expressions than
    /// @c max_business_day_expressions.
    [[nodiscard]] std::vector<messaging::business_day_calendar>
    business_days(std::span<const std::string> expressions) const;

private:
    day_source days_;
    name_source names_;
};

} // namespace ores::refdata::service

#endif
