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
 * @brief Asks what publishing one dataset would do.
 */
export interface DatasetPreviewRequest {
    /**
     * @brief The dataset to preview.
     */
    dataset_code: string;
}

/**
 * @brief Reports what publishing the dataset would do, or why it cannot publish.
 */
export interface DatasetPreviewResponse {
    /**
     * @brief Whether the preview was read. False when no dataset row names the code.
     */
    success: boolean;
    /**
     * @brief Why the preview could not be read, when it could not.
     */
    error_message: string;
    /**
     * @brief The dataset the preview names.
     */
    dataset_code: string;
    /**
     * @brief The dataset's name, or empty when no row names its code.
     */
    dataset_name: string;
    /**
     * @brief The artefact type whose table the dataset stages into.
     */
    artefact_type: string;
    /**
     * @brief The table, or family of tables, the dataset stages into.
     */
    artefact_table: string;
    /**
     * @brief The subject a publish writes to, or empty when it names none.
     */
    target_subject: string;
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
     * @brief Whether the dataset has both a dataset row and a target subject.
     */
    is_publishable: boolean;
    /**
     * @brief The bundle that states the level, or empty when none carries the dataset.
     *
     * A dataset is published through the bundle that carries it, and the bundle's
     * level is what decides the tenant. A dataset may sit in more than one bundle and
     * those bundles may disagree about the level, so this names a bundle that states
     * the level the preview answers, and never the first carrier by code: naming one
     * that states another level would attribute the level to the wrong bundle.
     */
    bundle_code: string;
    /**
     * @brief The most restrictive level the carrying bundles state: platform, world
     * or tenant.
     */
    level: string;
    /**
     * @brief Whether that level admits the caller's tenant as a publisher.
     *
     * A tenant bundle writes where the caller works, and a platform or world bundle
     * writes into the system tenant once, so only the system tenant may publish it. A
     * screen that offered the publish and left the refusal to the verb would offer an
     * operation that cannot happen, and a screen that read the level alone would
     * refuse the system tenant the publish it alone may run.
     */
    caller_may_publish: boolean;
}

export const subjects = {
    dataset_preview_request: 'dq.v1.ops.dataset_preview',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    dataset_preview_request: true,
} as const;
