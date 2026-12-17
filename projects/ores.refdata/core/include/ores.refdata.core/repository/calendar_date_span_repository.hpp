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
#ifndef ORES_REFDATA_REPOSITORY_CALENDAR_DATE_SPAN_REPOSITORY_HPP
#define ORES_REFDATA_REPOSITORY_CALENDAR_DATE_SPAN_REPOSITORY_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.core/export.hpp"
#include <chrono>
#include <cstddef>
#include <string>
#include <string_view>
#include <vector>

namespace ores::refdata::repository {

/**
 * @brief The days of one calendar the session's tenant holds: the first, the
 * last and how many.
 *
 * When the count fills the span, the days are the whole span, so a builder that
 * extends a calendar knows which days exist without reading them.
 */
struct ORES_REFDATA_CORE_EXPORT calendar_date_span {
    std::string calendar_code;
    std::chrono::year_month_day first;
    std::chrono::year_month_day last;
    std::size_t days = 0;

    /**
     * @brief Whether every day from the first to the last is held.
     */
    [[nodiscard]] bool is_whole() const;
};

/**
 * @brief Reads the span of the current days of each calendar, in one query.
 */
class ORES_REFDATA_CORE_EXPORT calendar_date_span_repository {
private:
    inline static std::string_view logger_name =
        "ores.refdata.repository.calendar_date_span_repository";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief The span of each calendar the session's own tenant holds days of.
     *
     * The system tenant's shared days are left out: a tenant reads them, and
     * only the system tenant builds them.
     */
    std::vector<calendar_date_span> read_own(const context& ctx);
};

}

#endif
