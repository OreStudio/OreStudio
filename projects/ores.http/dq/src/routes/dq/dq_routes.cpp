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
 */
#include "ores.http/routes/dq/dq_routes.hpp"
#include "ores.http/routes/dq/artefact_type_routes.hpp"
#include "ores.http/routes/dq/bundle_publish_plan_routes.hpp"
#include "ores.http/routes/dq/bundle_roster_routes.hpp"
#include "ores.http/routes/dq/dataset_bundle_member_routes.hpp"
#include "ores.http/routes/dq/dataset_bundle_routes.hpp"
#include "ores.http/routes/dq/dataset_contents_routes.hpp"
#include "ores.http/routes/dq/dataset_preview_routes.hpp"
#include "ores.http/routes/dq/dataset_profile_routes.hpp"
#include "ores.http/routes/dq/dataset_publication_routes.hpp"
#include "ores.http/routes/dq/dataset_routes.hpp"
#include "ores.http/routes/dq/dataset_rows_routes.hpp"
#include "ores.http/routes/dq/publication_run_routes.hpp"
#include "ores.http/routes/dq/publish_bundle_routes.hpp"
#include "ores.http/routes/dq/publish_datasets_routes.hpp"

namespace ores::http::routes::dq {

void dq_routes::register_routes(std::shared_ptr<ores::http::net::router> router,
                                std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                ores::nats::service::nats_client& session) {
    dataset_routes::register_routes(router, registry, session);
    dataset_bundle_routes::register_routes(router, registry, session);
    dataset_bundle_member_routes::register_routes(router, registry, session);
    artefact_type_routes::register_routes(router, registry, session);
    bundle_roster_routes::register_routes(router, registry, session);
    dataset_publication_routes::register_routes(router, registry, session);
    dataset_preview_routes::register_routes(router, registry, session);
    publish_bundle_routes::register_routes(router, registry, session);
    publish_datasets_routes::register_routes(router, registry, session);
    bundle_publish_plan_routes::register_routes(router, registry, session);
    publication_run_routes::register_routes(router, registry, session);
    dataset_contents_routes::register_routes(router, registry, session);
    dataset_profile_routes::register_routes(router, registry, session);
    dataset_rows_routes::register_routes(router, registry, session);
}

}
