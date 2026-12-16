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
#include "ores.compute.core/service/app_version_resolution.hpp"
#include "ores.compute.api/domain/app.hpp"
#include "ores.compute.core/repository/app_default_repository.hpp"
#include "ores.compute.core/repository/app_repository.hpp"
#include "ores.compute.core/repository/app_version_repository.hpp"
#include "ores.database/domain/context.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <array>
#include <format>
#include <utility>

namespace ores::compute::service {

std::string_view to_code(app_version_source source) {
    switch (source) {
        case app_version_source::run_pin:
            return "run_pin";
        case app_version_source::definition_pin:
            return "definition_pin";
        case app_version_source::tenant_default:
            return "tenant_default";
        case app_version_source::platform_default:
            return "platform_default";
    }
    return "unknown";
}

std::optional<app_version_choice> choose_app_version(const app_version_candidates& candidates) {
    using member = std::optional<boost::uuids::uuid> app_version_candidates::*;
    static constexpr std::array<std::pair<app_version_source, member>, 4> precedence{{
        {app_version_source::run_pin, &app_version_candidates::run_pin},
        {app_version_source::definition_pin, &app_version_candidates::definition_pin},
        {app_version_source::tenant_default, &app_version_candidates::tenant_default},
        {app_version_source::platform_default, &app_version_candidates::platform_default},
    }};
    for (const auto& [source, field] : precedence) {
        if (const auto& id = candidates.*field)
            return app_version_choice{.app_version_id = *id, .source = source};
    }
    return std::nullopt;
}

namespace {

/// The defaults the store holds for an app: the caller's own and the system tenant's.
app_version_candidates defaults_of(const ores::database::context& ctx,
                                   const boost::uuids::uuid& app_id) {
    app_version_candidates out;
    repository::app_default_repository defaults;
    // For the system tenant its own row is the platform default, read here as the tenant's.
    for (const auto& row : defaults.read_latest_by_app_id(ctx, boost::uuids::to_string(app_id))) {
        if (row.tenant_id == ctx.tenant_id())
            out.tenant_default = row.app_version_id;
        else if (row.tenant_id == utility::uuid::tenant_id::system())
            out.platform_default = row.app_version_id;
    }
    return out;
}

/// The app a run that pins nothing takes: the one the request names, or ORE.
std::expected<domain::app, std::string> default_app_of(const ores::database::context& ctx,
                                                       const app_version_request& request) {
    repository::app_repository apps;
    if (request.app_id) {
        const auto found = apps.read_latest(ctx, boost::uuids::to_string(*request.app_id));
        if (found.empty())
            return std::unexpected(std::format(
                "No app version can be chosen: the run pins none and its report names app {}, "
                "which does not exist.",
                boost::uuids::to_string(*request.app_id)));
        return found.front();
    }
    const auto found = apps.read_latest_by_name(ctx, std::string(default_app_name));
    if (found.empty())
        return std::unexpected(std::format(
            "No app version can be chosen: the run pins none and no app named {} exists.",
            default_app_name));
    return found.front();
}

}

std::expected<resolved_app_version, std::string>
resolve_app_version(const ores::database::context& ctx, const app_version_request& request) {
    std::optional<domain::app> default_app;
    app_version_candidates candidates{.run_pin = request.run_pin,
                                      .definition_pin = request.definition_pin};
    if (!request.run_pin && !request.definition_pin) {
        auto app = default_app_of(ctx, request);
        if (!app)
            return std::unexpected(app.error());
        default_app = std::move(*app);
        const auto defaults = defaults_of(ctx, default_app->id);
        candidates.tenant_default = defaults.tenant_default;
        candidates.platform_default = defaults.platform_default;
    }

    const auto choice = choose_app_version(candidates);
    if (!choice)
        return std::unexpected(
            std::format("No app version can be chosen: the run and its report pin none, and "
                        "neither the tenant nor the platform holds a default for {}.",
                        default_app ? default_app->name : std::string(default_app_name)));

    repository::app_version_repository versions;
    const auto read = versions.read_latest(ctx, boost::uuids::to_string(choice->app_version_id));
    if (read.empty())
        return std::unexpected(std::format("The {} names app version {}, which does not exist.",
                                           to_code(choice->source),
                                           boost::uuids::to_string(choice->app_version_id)));

    // A pin chooses its app as well as its version, so only a default must be a version of its app.
    if (default_app && read.front().app_id != default_app->id)
        return std::unexpected(std::format("The {} names app version {}, which is not a version "
                                           "of {}.",
                                           to_code(choice->source),
                                           boost::uuids::to_string(choice->app_version_id),
                                           default_app->name));

    return resolved_app_version{.version = read.front(), .source = choice->source};
}

}
