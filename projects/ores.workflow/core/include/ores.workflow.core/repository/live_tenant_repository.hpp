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
#ifndef ORES_WORKFLOW_CORE_REPOSITORY_LIVE_TENANT_REPOSITORY_HPP
#define ORES_WORKFLOW_CORE_REPOSITORY_LIVE_TENANT_REPOSITORY_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.logging/logger.hpp"
#include "ores.workflow.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <string_view>

namespace ores::workflow::repository {

/**
 * @brief Whether a tenant may still be written for: active or bootstrapping, as the database's
 * own tenant check accepts it.
 *
 * A start request can outlive its tenant, such as one queued while the engine was down, and a
 * write for a terminated tenant fails.
 */
class ORES_WORKFLOW_CORE_EXPORT live_tenant_repository {
private:
    inline static std::string_view logger_name = "ores.workflow.repository.live_tenant_repository";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    [[nodiscard]] bool is_live(const context& ctx, const boost::uuids::uuid& tenant_id);
};

}

#endif
