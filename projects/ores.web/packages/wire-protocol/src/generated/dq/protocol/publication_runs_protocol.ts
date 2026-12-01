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
 * @brief Asks for a page of the runs this tenant's log holds.
 */
export interface PublicationRunsRequest {
    /**
     * @brief The most runs to answer.
     */
    limit: number;
    /**
     * @brief How many runs to skip before the ones answered.
     */
    offset: number;
    /**
     * @brief The one run to answer, or empty for a page of them.
     *
     * A run's own page names its instance and nothing else about it, so the read that
     * states a run takes the instance. Without it a page would read a page of runs and
     * search through it, which answers a different question and answers it wrongly for
     * a run older than the page.
     */
    instance_id: string;
}

/**
 * @brief One act of publishing: the rows that share an instance, as one run.
 */
export interface PublicationRun {
    /**
     * @brief The workflow instance the run ran under, which names its rows.
     */
    instance_id: string;
    /**
     * @brief When the last dataset of the run finished, as the store states it.
     */
    published_at: string;
    /**
     * @brief The person who asked for the run.
     */
    published_by: string;
    /**
     * @brief How the run wrote its rows: upsert, insert_only or replace_all.
     */
    mode: string;
    /**
     * @brief How many datasets the run dispatched.
     */
    dataset_count: number;
    /**
     * @brief How many rows the run inserted, over every dataset it dispatched.
     */
    records_inserted: number;
    /**
     * @brief How many rows the run updated.
     */
    records_updated: number;
    /**
     * @brief How many rows the run chose not to write.
     */
    records_skipped: number;
    /**
     * @brief How many rows the run deleted.
     */
    records_deleted: number;
    /**
     * @brief How many of the run's datasets failed.
     *
     * A run whose steps failed is still a run: the steps before the failure stay
     * published, so the run is listed with the count rather than left out.
     */
    failed_count: number;
}

/**
 * @brief Reports the runs, or why they could not be read.
 */
export interface PublicationRunsResponse {
    /**
     * @brief Whether the runs were read.
     */
    success: boolean;
    /**
     * @brief Why they could not be read, when they could not.
     */
    error_message: string;
    /**
     * @brief How many runs the tenant's log holds, so a page can say how many there are.
     */
    total: number;
    /**
     * @brief The runs, newest first.
     */
    runs: PublicationRun[];
}

export const subjects = {
    publication_runs_request: 'dq.v1.ops.publication_runs',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    publication_runs_request: true,
} as const;
