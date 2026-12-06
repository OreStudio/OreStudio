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
#include "ores.workflow.core/repository/live_tenant_repository.hpp"
#include "ores.database/query_builder/execute.hpp"
#include <boost/uuid/uuid_io.hpp>

namespace ores::workflow::repository {

bool live_tenant_repository::is_live(const context& ctx, const boost::uuids::uuid& tenant_id) {
    return !ores::database::query_builder::execute_parameterized_multi_column_query(
                ctx,
                "select id from ores_iam_live_tenant_ids_fn() where id = $1::uuid",
                {boost::uuids::to_string(tenant_id)},
                lg(),
                "Reading whether a tenant is live")
                .empty();
}

}
