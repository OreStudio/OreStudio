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
 * @brief Asks what publishing a bundle would dispatch.
 */
export interface BundlePublishPlanRequest {
    /**
     * @brief The bundle whose run to plan.
     */
    bundle_code: string;
    /**
     * @brief The optional members the caller would opt in to.
     *
     * An optional member runs only when it is named here, which is the same rule the
     * publish applies to the same list. Empty answers the plan of a run that takes
     * every always-included member and no optional one.
     */
    opted_in_datasets: string[];
}

/**
 * @brief One dataset of the run, or one the run leaves out.
 */
export interface BundlePublishPlanEntry {
    /**
     * @brief Where the dataset sits in the run, counting from one, or zero.
     *
     * A dataset the run leaves out states zero: it has no place in an order it is
     * not part of, and a row that claimed one would read as a step that never runs.
     */
    position: number;
    /**
     * @brief The dataset the run names.
     */
    dataset_code: string;
    /**
     * @brief The dataset's name, or empty when no dataset row names its code.
     */
    dataset_name: string;
    /**
     * @brief The artefact type whose table the dataset stages into.
     */
    artefact_type: string;
    /**
     * @brief The subject the step calls, or empty when no artefact type names one.
     */
    target_subject: string;
    /**
     * @brief Whether the bundle lists the dataset, rather than depending on it.
     */
    is_member: boolean;
    /**
     * @brief Whether the dataset publishes only when a caller opts in.
     */
    optional: boolean;
    /**
     * @brief Whether a dataset row names the code.
     */
    has_dataset: boolean;
    /**
     * @brief Whether the dataset's artefact type is one the store holds.
     */
    has_artefact_type: boolean;
    /**
     * @brief How many rows the dataset has staged, ready to publish.
     */
    staged_count: number;
    /**
     * @brief Whether this run dispatches the dataset.
     *
     * False for an optional member nobody opted in to, and false for a dataset whose
     * artefact type names no target subject: the publish drops both rather than
     * failing, so the plan states them instead of leaving a person to count.
     */
    in_run: boolean;
}

/**
 * @brief Reports the run a bundle publish would start, or why it would not.
 */
export interface BundlePublishPlanResponse {
    /**
     * @brief Whether the plan was read.
     */
    success: boolean;
    /**
     * @brief Why the plan could not be read, when it could not.
     *
     * A bundle that names a dataset the store does not hold is refused here in the
     * words the publish would refuse it in, because the publish resolves the same
     * members and would stop at the same one.
     */
    error_message: string;
    /**
     * @brief The level the bundle publishes at: platform, world or tenant.
     */
    level: string;
    /**
     * @brief Every dataset of the run in dispatch order, then the ones it leaves out.
     */
    entries: BundlePublishPlanEntry[];
}

export const subjects = {
    bundle_publish_plan_request: 'dq.v1.ops.bundle_publish_plan',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    bundle_publish_plan_request: true,
} as const;
