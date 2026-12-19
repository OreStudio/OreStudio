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
#ifndef ORES_COMPUTE_SERVICE_APP_VERSION_RESOLUTION_HPP
#define ORES_COMPUTE_SERVICE_APP_VERSION_RESOLUTION_HPP

#include "ores.compute.api/domain/app_version.hpp"
#include "ores.compute.core/export.hpp"
#include "ores.compute.core/service/gpu_work.hpp"
#include "ores.database/domain/context_fwd.hpp"
#include "ores.reporting.api/domain/run_device.hpp"
#include <boost/uuid/uuid.hpp>
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace ores::compute::service {

/**
 * @brief The app a run executes when nothing pins a version.
 *
 * A pin names a version and so its app. A run that pins nothing runs the app
 * its report names, or this one, which the platform seeds under this name.
 */
inline constexpr std::string_view default_app_name = "ORE";

/**
 * @brief What chose the app version a run executes, in order of precedence.
 */
enum class app_version_source { run_pin, definition_pin, tenant_default, platform_default };

/**
 * @brief The code a source travels under: run_pin, definition_pin,
 * tenant_default or platform_default.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::string_view to_code(app_version_source source);

/**
 * @brief The versions each source names, any of which may be absent.
 */
struct app_version_candidates final {
    std::optional<boost::uuids::uuid> run_pin;
    std::optional<boost::uuids::uuid> definition_pin;
    std::optional<boost::uuids::uuid> tenant_default;
    std::optional<boost::uuids::uuid> platform_default;
};

/**
 * @brief The version chosen and the source that chose it.
 */
struct app_version_choice final {
    boost::uuids::uuid app_version_id;
    app_version_source source;

    friend bool operator==(const app_version_choice&, const app_version_choice&) = default;
};

/**
 * @brief The first source, in order of precedence, that names a version.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::optional<app_version_choice>
choose_app_version(const app_version_candidates& candidates);

/**
 * @brief What a caller states about the version a run executes.
 */
struct app_version_request final {
    /** @brief The app whose defaults a run that pins nothing takes; absent for ORE. */
    std::optional<boost::uuids::uuid> app_id;
    std::optional<boost::uuids::uuid> run_pin;
    std::optional<boost::uuids::uuid> definition_pin;
    /** @brief The device the run or its report states. */
    std::optional<reporting::domain::run_device> device;
    /** @brief The device the system prefers when neither states one. */
    reporting::domain::run_device preferred_device = reporting::domain::run_device::cpu;
    /** @brief What the GPUs of the live nodes can do. */
    grid_gpus gpus;
};

/**
 * @brief The app version a run executes, what chose it, and the device it prices on.
 */
struct resolved_app_version final {
    domain::app_version version;
    app_version_source source;
    reporting::domain::run_device device = reporting::domain::run_device::cpu;
};

/**
 * @brief The device a run prices on, given the build that was chosen for it.
 *
 * A device the run or its report states is kept, or refused when the build or the
 * grid cannot serve it. Without one the build decides between the CPU and the GPU,
 * and the preference of the system decides the precision. A GPU build on a system that
 * prefers the CPU prices in double precision, which agrees with the CPU.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::expected<reporting::domain::run_device, std::string>
settle_device(const app_version_request& request,
              const std::string& engine_version,
              bool build_has_gpu);

/**
 * @brief Resolves the app version a run executes from its pins and the
 * defaults the store holds.
 *
 * A pinned version is read as it is. Without a pin the run takes the app the
 * request names, or ORE, reads the caller's own default for it and the system
 * tenant's, and prefers the caller's. A default whose version belongs to another
 * app is refused rather than run.
 *
 * @return the version, or the sentence that says why none could be chosen.
 */
[[nodiscard]] ORES_COMPUTE_CORE_EXPORT std::expected<resolved_app_version, std::string>
resolve_app_version(const ores::database::context& ctx, const app_version_request& request);

}

#endif
