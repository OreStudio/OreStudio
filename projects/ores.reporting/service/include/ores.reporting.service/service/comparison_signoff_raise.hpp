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
#ifndef ORES_REPORTING_SERVICE_SERVICE_COMPARISON_SIGNOFF_RAISE_HPP
#define ORES_REPORTING_SERVICE_SERVICE_COMPARISON_SIGNOFF_RAISE_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.reporting.api/messaging/run_comparison_protocol.hpp"
#include "ores.reporting.core/service/run_comparison_service.hpp"
#include "ores.reporting.service/export.hpp"
#include <boost/uuid/uuid.hpp>

namespace ores::reporting::service {

/**
 * @brief Asks for the comparison of a diff composite to be signed off.
 *
 * The raise sorts the composite's differences against the candidate engine's
 * expected changes, raises an =reporting.engine_comparison_signoff= request, and
 * writes the request's subject with the counts, in one unit of work. Only the
 * person who started the composite may raise, or anybody when the service
 * started it; the inbox refuses a decision by the person who raised a request,
 * so the person who started a comparison never signs it off.
 */
class ORES_REPORTING_SERVICE_EXPORT comparison_signoff_raise_service final {
public:
    comparison_signoff_raise_service(const ores::database::context& ctx,
                                     boost::uuids::uuid completed);

    /**
     * @brief Raises the request, or refuses it with a result that says why.
     *
     * @param expected_of Reads the candidate engine's expected changes.
     */
    [[nodiscard]] ::ores::reporting::messaging::raise_comparison_signoff_response
    raise(const ::ores::reporting::messaging::raise_comparison_signoff_request& request,
          const run_comparison_service::expected_changes_reader& expected_of) const;

private:
    const ores::database::context& ctx_;
    boost::uuids::uuid completed_;
};

}

#endif
