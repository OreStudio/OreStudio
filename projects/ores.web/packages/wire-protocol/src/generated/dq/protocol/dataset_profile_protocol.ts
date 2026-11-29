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
 * @brief Asks for one dataset's row and the methodology it was produced under.
 */
export interface DatasetProfileRequest {
    /**
     * @brief The dataset whose profile to read.
     */
    dataset_code: string;
}

/**
 * @brief What the dataset is: its own row, less the parts another group answers.
 */
export interface DatasetRecord {
    /**
     * @brief The dataset's code, as the request named it.
     */
    code: string;
    /**
     * @brief The dataset's display name.
     */
    name: string;
    /**
     * @brief What the dataset holds.
     */
    description: string;
    /**
     * @brief Why the business holds this dataset.
     */
    business_context: string;
    /**
     * @brief The domain the dataset's subject area sits in.
     */
    domain_name: string;
    /**
     * @brief The subject area the dataset belongs to.
     */
    subject_area_name: string;
    /**
     * @brief The catalog the dataset belongs to, or empty when it belongs to none.
     */
    catalog_name: string;
}

/**
 * @brief How the dataset is classified, as the three codes its row states.
 *
 * The codes and not their labels: the label catalogue owns the words and the
 * colours, and it is read once for every badge a deployment paints, so a copy of
 * it here would be a vocabulary with two sources.
 */
export interface DatasetClassification {
    /**
     * @brief The origin dimension's code: where the rows come from.
     */
    origin_code: string;
    /**
     * @brief The nature dimension's code: how the values are arrived at.
     */
    nature_code: string;
    /**
     * @brief The treatment dimension's code: what was done to them.
     */
    treatment_code: string;
}

/**
 * @brief Where the row came from, and what the deployment may do with it.
 */
export interface DatasetProvenance {
    /**
     * @brief The system the rows were read from.
     */
    source_system: string;
    /**
     * @brief What the deployment may do with the rows, or empty when that is unstated.
     */
    license: string;
    /**
     * @brief The coding scheme the dataset's codes come from, or empty when they come from none.
     */
    coding_scheme: string;
    /**
     * @brief The code of the dataset this one is derived from, or empty when it is derived from none.
     */
    upstream_dataset_code: string;
    /**
     * @brief How many derivations away from a source the dataset sits.
     */
    lineage_depth: number;
    /**
     * @brief The date the rows state, not the date they reached the store.
     */
    as_of_date: string;
    /**
     * @brief When the rows reached the store.
     */
    ingestion_timestamp: string;
}

/**
 * @brief Who recorded the row, when, and why, as every record page ends.
 */
export interface DatasetAudit {
    /**
     * @brief The version of the dataset's row.
     */
    version: number;
    /**
     * @brief Who last changed the row.
     */
    modified_by: string;
    /**
     * @brief When the row was recorded: the start of the version it carries.
     */
    recorded_at: string;
    /**
     * @brief The reason the row was last changed.
     */
    change_reason_code: string;
    /**
     * @brief What the person changing it said about the change.
     */
    change_commentary: string;
}

/**
 * @brief The methodology a dataset's values are derived under.
 *
 * A methodology is a record and not a note: its logic is written down somewhere
 * and its implementation is described in steps, so a reader can tell how a value
 * was produced and not only that something produced it.
 */
export interface DatasetMethodology {
    /**
     * @brief The methodology's id, or empty when the dataset names none.
     */
    id: string;
    /**
     * @brief The methodology's name.
     */
    name: string;
    /**
     * @brief The version of the methodology a value was produced under.
     */
    version: number;
    /**
     * @brief What the methodology does, in prose.
     */
    description: string;
    /**
     * @brief Where the logic is written down, when it is written down somewhere.
     */
    logic_reference: string;
    /**
     * @brief How the values are arrived at, as the steps the methodology states.
     *
     * The steps are one text and not a list, because a step is a heading followed by
     * the prose under it. A screen that numbered them would have to decide where one
     * ends, so it reads the text as written.
     */
    implementation_details: string;
}

/**
 * @brief Reports the dataset's own row and the methodology it names.
 */
export interface DatasetProfileResponse {
    /**
     * @brief Whether the profile was read.
     */
    success: boolean;
    /**
     * @brief Why it could not be read, when it could not.
     */
    error_message: string;
    /**
     * @brief What the dataset is.
     */
    record: DatasetRecord;
    /**
     * @brief How it is classified.
     */
    classification: DatasetClassification;
    /**
     * @brief Where it came from.
     */
    provenance: DatasetProvenance;
    /**
     * @brief Who recorded it, when, and why.
     */
    audit: DatasetAudit;
    /**
     * @brief The methodology the dataset names, or the empty one when it names none.
     */
    methodology: DatasetMethodology;
}

export const subjects = {
    dataset_profile_request: 'dq.v1.ops.dataset_profile',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    dataset_profile_request: true,
} as const;
