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
#ifndef ORES_REPORTING_CORE_SERVICE_BOOK_READINESS_READ_SERVICE_HPP
#define ORES_REPORTING_CORE_SERVICE_BOOK_READINESS_READ_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.reporting.api/messaging/report_trade_market_readiness_protocol.hpp"
#include "ores.reporting.core/export.hpp"
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief What one run lost, per book, read from the readiness rows.
 *
 * The rows are the run's own account: a trade states the book it was decided in
 * and whether the market answered it, the gaps name the addresses that stopped
 * an incomplete trade, and the address rows state the market's own cause for
 * each. The read joins the three once, so a reader opens one answer instead of
 * three reads and a fold.
 *
 * It is a service of its own rather than a method of the readiness repository
 * because it answers a question about three tables at once, and a repository
 * method would make the entity's repository know about two others.
 */
class ORES_REPORTING_CORE_EXPORT book_readiness_read_service final {
public:
    explicit book_readiness_read_service(const ores::database::context& ctx);

    /**
     * @brief What the run lost, per book, in ascending book order.
     *
     * A book whose trades the market answered in full keeps its entry with its
     * counts and no unvalued trades; a run whose scope held no trade answers
     * none, which the screen draws as nothing to value.
     */
    [[nodiscard]] std::vector<messaging::report_book_trade_readiness>
    read(const std::string& report_instance_id);

private:
    ores::database::context ctx_;
};

}

#endif
