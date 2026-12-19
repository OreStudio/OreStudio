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
import type { Result } from '../../../utility/protocol.js';

export interface ClearBootstrapModeRequest {}

export interface ClearBootstrapModeResponse {
    result: Result;
}

export interface CompleteSystemOnboardingRequest {}

export interface CompleteSystemOnboardingResponse {
    result: Result;
}

export interface CompletePartyOnboardingRequest {
    /*
     * The party being onboarded, which is not the caller's own party.
     */
    party_id: string;
}

export interface CompletePartyOnboardingResponse {
    result: Result;
}

export interface GetSettingRequest {
    /**
     * @brief The setting's name, which is its natural key.
     *
     * A setting is addressed by its name everywhere it is spoken about --
     * =iam.token.access_lifetime_seconds= is the setting, and nobody knows its
     * identifier -- so a caller that holds a name asks for it by name rather than
     * by looking it up in a list first.
     */
    name: string;
    /**
     * @brief The party whose value is read, empty for the tenant's. A party with no
     * value of its own answers with the tenant's, and then the platform's.
     */
    party_id: string;
}

export interface GetSettingResponse {
    result: Result;
    /**
     * @brief The setting's value as text, meaningful when the outcome is ok.
     *
     * The value is text whatever the type: =data_type= says how to read it, and a
     * caller that asked for a cron expression reads it as one.
     */
    value: string;
    /**
     * @brief The setting's declared type, an empty string when it does not exist.
     */
    data_type: string;
}

export interface SetPartySettingRequest {
    /**
     * @brief The name of a registered setting, whose type and description the
     * service already knows.
     */
    name: string;
    /**
     * @brief The party that takes the value, which can differ from the session's.
     */
    party_id: string;
    value: string;
}

export interface SetPartySettingResponse {
    result: Result;
}

export const subjects = {
    clear_bootstrap_mode_request: 'variability.v1.ops.clear_bootstrap_mode',
    complete_system_onboarding_request: 'variability.v1.ops.complete_system_onboarding',
    complete_party_onboarding_request: 'variability.v1.ops.complete_party_onboarding',
    get_setting_request: 'variability.v1.ops.get_setting',
    set_party_setting_request: 'variability.v1.ops.set_party_setting',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    clear_bootstrap_mode_request: true,
    complete_system_onboarding_request: true,
    complete_party_onboarding_request: true,
    get_setting_request: true,
    set_party_setting_request: true,
} as const;
