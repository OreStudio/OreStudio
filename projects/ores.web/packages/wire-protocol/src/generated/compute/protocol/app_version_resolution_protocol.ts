/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
/**
 * @brief Asks which app version a run executes.
 */
export interface ResolveAppVersionRequest {
    /**
     * @brief The app version the run itself pins, empty when it pins none.
     */
    run_pin_id: string;
    /**
     * @brief The app version the run's report pins, empty when it pins none.
     */
    definition_pin_id: string;
    /**
     * @brief The app whose defaults a run that pins nothing takes, empty for ORE.
     */
    app_id: string;
    /**
     * @brief The device the run or its report states: cpu, gpu_double or gpu_single,
     * or empty when neither states one. A build that cannot serve it is refused.
     */
    device: string;
    /**
     * @brief The device the system prefers, empty for cpu. A pinned build that cannot
     * serve it keeps its own device.
     */
    preferred_device: string;
}

/**
 * @brief The app version the run executes, or why none could be chosen.
 */
export interface ResolveAppVersionResponse {
    success: boolean;
    /**
     * @brief Why no version was chosen, empty on success.
     */
    message: string;
    app_version_id: string;
    app_id: string;
    engine_version: string;
    wrapper_version: string;
    /**
     * @brief What chose the version: run_pin, definition_pin, tenant_default or
     * platform_default.
     */
    source: string;
    /**
     * @brief The device the run prices on: cpu, gpu_double or gpu_single.
     */
    device: string;
}

export const subjects = {
    resolve_app_version_request: 'compute.v1.ops.resolve_app_version',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    resolve_app_version_request: true,
} as const;
