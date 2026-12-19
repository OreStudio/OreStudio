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
 *
 */

import type { ListSeedProfilesRequest as GeneratedListSeedProfilesRequest } from './generated/iam/protocol/seed_profile_protocol.js';
import type { ListSessionsRequest as GeneratedListSessionsRequest } from './generated/iam/protocol/session_protocol.js';
import type { ListLoginInfoRequest as GeneratedListLoginInfoRequest } from './generated/iam/protocol/login_info_protocol.js';
import type { ListAccountsRequest as GeneratedListAccountsRequest } from './generated/iam/protocol/account_protocol.js';
import { z } from 'zod';
import { databaseInfoSchema } from './contracts.js';
import {
    accountSchema,
    partySummarySchema,
    uuidSchema,
    type AuthEvent,
    type LoginInfo,
    type Session,
    type SessionStatisticsRow,
} from './domain.js';
import type { Account, PartySummary } from './domain.js';
import { subjects as httpInfoSubjects } from './generated/http/protocol/http_info_protocol.js';
import { subjects as bootstrapSubjects } from './generated/iam/protocol/bootstrap_protocol.js';
import { subjects as seedProfileSubjects } from './generated/iam/protocol/seed_profile_protocol.js';
import { subjects as seedProfileParameterSubjects } from './generated/iam/protocol/seed_profile_parameter_protocol.js';
import { subjects as seedProfileStepSubjects } from './generated/iam/protocol/seed_profile_step_protocol.js';
import { subjects as registrationPolicySubjects } from './generated/iam/protocol/registration_policy_protocol.js';
import { subjects as signupSubjects } from './generated/iam/protocol/signup_protocol.js';
import { subjects as tenantProvisioningSubjects } from './generated/iam/protocol/tenant_provisioning_protocol.js';
import type {
    ProvisionPartyCommand,
    ProvisionTenantCommand,
} from './generated/iam/protocol/tenant_provisioning_protocol.js';
import { subjects as partySubjects } from './generated/refdata/protocol/party_protocol.js';
import { subjects as businessCentreSubjects } from './generated/refdata/protocol/business_centre_protocol.js';
import { subjects as countrySubjects } from './generated/refdata/protocol/country_protocol.js';
import { subjects as imageSubjects } from './generated/assets/protocol/image_protocol.js';
import {
    subjects as serviceSampleSubjects,
    type GetServiceCatalogueRequest,
    type GetServiceCatalogueResponse,
    type GetServiceDetailsRequest,
    type GetServiceDetailsResponse,
    type GetServiceRosterRequest,
    type GetServiceRosterResponse,
    type ServiceDbAccess,
    type ServiceDetails,
    type ServiceGrant,
    type ServiceRosterSlot,
    type ServiceSecretRef,
    type ServiceSummary,
} from './generated/telemetry/protocol/service_samples_protocol.js';

export type {
    GetServiceCatalogueRequest,
    GetServiceCatalogueResponse,
    GetServiceDetailsRequest,
    GetServiceDetailsResponse,
    ServiceDbAccess,
    ServiceDetails,
    ServiceGrant,
    ServiceSecretRef,
    ServiceSummary,
} from './generated/telemetry/protocol/service_samples_protocol.js';
import {
    subjects as computeTelemetrySubjects,
    type GetGridSeriesRequest,
    type GetGridSeriesResponse,
    type GetGridUsageRequest,
    type GetGridUsageResponse,
    type GetGridStatsRequest,
    type GetGridStatsResponse,
    type GetNodeSeriesRequest,
    type GetNodeSeriesResponse,
    type NodeSeriesNode,
    type NodeStatsSummary,
} from './generated/compute/protocol/telemetry_protocol.js';
import {
    subjects as hostSubjects,
    type ListHostsRequest,
    type ListHostsResponse,
} from './generated/compute/protocol/host_protocol.js';
import {
    subjects as natsSubjects,
    type GetNatsServerSamplesRequest,
    type GetNatsServerSamplesResponse,
    type GetNatsStreamSamplesRequest,
    type GetNatsStreamSamplesResponse,
    type NatsServerSample,
    type NatsStreamSample,
} from './generated/telemetry/protocol/nats_samples_protocol.js';
import {
    subjects as logSubjects,
    type GetTelemetryLogsHistogramRequest,
    type GetTelemetryLogsHistogramResponse,
    type GetTelemetryLogsRequest,
    type GetTelemetryLogsResponse,
    type TelemetryLogEntry,
    type TelemetryQuery,
} from './generated/telemetry/protocol/logs_protocol.js';
import type { Host } from './generated/compute/domain/host.js';
import {
    subjects as workflowSubjects,
    type GetWorkflowStepsRequest,
    type GetWorkflowStepsResponse,
    type RetryWorkflowInstanceRequest as WireRetryWorkflowInstanceRequest,
    type RetryWorkflowInstanceResponse,
    type WorkflowStepSummary as WireWorkflowStepSummary,
} from './generated/workflow/protocol/workflow_protocol.js';
import type { PartyChange } from './generated/refdata/protocol/party_protocol.js';
import type { Uuid } from './primitives.js';
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';

/**
 * The request and response bodies for every subject this client speaks.
 *
 * A subject another component generates is imported from that component's
 * generated protocol rather than copied here, so a rename reaches this client
 * through the generator. The remaining literals are mirrored, and a rename in
 * C++ must be mirrored here or the boundary test fails. Subjects are relative;
 * the transport prepends the configured prefix.
 */

export const SUBJECTS = {
    login: 'iam.v1.ops.login',
    logout: 'iam.v1.ops.logout',
    refresh: 'iam.v1.ops.refresh',
    selectParty: 'iam.v1.ops.select_party',
    switchParty: 'iam.v1.ops.switch_party',
    listAccounts: 'iam.v1.accounts.list',
    listChangeReasons: 'dq.v1.change_reasons.list',
    listImages: imageSubjects.list_images_request,
    serviceRoster: serviceSampleSubjects.get_service_roster_request,
    serviceDetails: serviceSampleSubjects.get_service_details_request,
    serviceCatalogue: serviceSampleSubjects.get_service_catalogue_request,
    gridStats: computeTelemetrySubjects.get_grid_stats_request,
    gridSeries: computeTelemetrySubjects.get_grid_series_request,
    gridUsage: computeTelemetrySubjects.get_grid_usage_request,
    nodeSeries: computeTelemetrySubjects.get_node_series_request,
    listHosts: hostSubjects.list_hosts_request,
    natsServerSamples: natsSubjects.get_nats_server_samples_request,
    natsStreamSamples: natsSubjects.get_nats_stream_samples_request,
    logsList: logSubjects.get_telemetry_logs_request,
    logsHistogram: logSubjects.get_telemetry_logs_histogram_request,
    bootstrapStatus: bootstrapSubjects.bootstrap_status_request,
    createInitialAdmin: bootstrapSubjects.create_initial_admin_request,
    httpInfo: httpInfoSubjects.get_http_info_request,
    listSeedProfiles: seedProfileSubjects.list_seed_profiles_request,
    listSeedProfileSteps:
        seedProfileStepSubjects.list_by_seed_profile_id_seed_profile_steps_request,
    listSeedProfileParameters:
        seedProfileParameterSubjects.list_by_seed_profile_id_seed_profile_parameters_request,
    provisionTenant: tenantProvisioningSubjects.provision_tenant_command,
    provisionParty: tenantProvisioningSubjects.provision_party_command,
    listParties: partySubjects.list_parties_request,
    putParty: partySubjects.put_party_request,
    listBusinessCentres: businessCentreSubjects.list_business_centres_request,
    listCountries: countrySubjects.list_countries_request,
    workflowInstanceSteps: workflowSubjects.get_workflow_steps_request,
    retryWorkflowInstance: workflowSubjects.retry_workflow_instance_request,
    passwordPolicy: 'iam.v1.ops.get_password_policy',
    registrationPolicy: registrationPolicySubjects.registration_policy_request,
    signup: signupSubjects.signup_request,
    leiEntitiesSummary: 'dq.v1.ops.get_lei_entities_summary',
    leiEntitiesSearch: 'dq.v1.ops.search_lei_entities',
} as const;

/**
 * Whether the deployment still needs provisioning.
 *
 * The IAM service answers the flags and leaves the sentence to the caller: a
 * deployment in bootstrap mode has no accounts to sign in with, so the words
 * that say so are the interface's, not the wire's.
 */
export const bootstrapStatusResponseSchema = z.object({
    is_in_bootstrap_mode: z.boolean().default(false),
    message: z.string().default(''),
    /*
     * Whether the deployment has a tenant of its own, the system tenant being
     * its bookkeeping rather than a tenant somebody set up. A deployment with
     * none has not been set up, which the interface states alongside the
     * administrator question: the screen that brings an installation to life
     * stays the screen a person belongs on until there is something in it.
     */
    has_tenant: z.boolean().default(false),
    /*
     * The build the answering service runs. It travels with this read because
     * this is the read a browser makes before it has a session, and a screen
     * states the deployment's version whether or not it still needs an
     * administrator.
     */
    version: z.string().default(''),
});

/**
 * The first administrator, created with no session.
 *
 * The one write a deployment accepts before it has any account, and the write
 * that closes bootstrap mode: the function behind it clears the flag, so the
 * deployment stops answering the setup screen from the moment this succeeds.
 *
 * `success` defaults to false rather than true, so a reply that arrives without
 * the field reads as a failure the caller can see instead of a success nobody
 * has checked.
 */
export const createInitialAdminRequestSchema = z.object({
    principal: z.string().min(1),
    password: z.string().min(1),
    email: z.string().min(1),
});

export const createInitialAdminResponseSchema = z.object({
    success: z.boolean().default(false),
    error_message: z.string().default(''),
    account_id: z.string().default(''),
    tenant_id: z.string().default(''),
});

const uuidLike = z.string().regex(/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/);

/**
 * A flag that the server may omit.
 *
 * The C++ structs give most fields an initialiser and the MessagePack codec writes
 * every member, so a well-formed reply carries them all. A default keeps a
 * partial reply readable instead of turning it into a hard failure.
 */
const flag = z.boolean().default(false);
const text = z.string().default('');

/**
 * `login_request`. The credential field is `principal`, not `username`.
 */
export const loginRequestSchema = z.object({
    principal: z.string(),
    password: z.string(),
});
export type LoginRequest = z.infer<typeof loginRequestSchema>;

/** `party_summary` as it appears inside `login_response`. */
export const wirePartySchema = z.object({
    id: uuidSchema,
    name: z.string(),
    party_category: z.string(),
    business_center_code: z.string(),
});

function mapParty(row: z.infer<typeof wirePartySchema>): PartySummary {
    return {
        id: row.id,
        name: row.name,
        partyCategory: row.party_category,
        businessCenterCode: row.business_center_code,
    };
}

/**
 * `login_response`.
 *
 * `token` is the bearer JWT, and it doubles as the party-selection credential:
 * the server issues a single-use token when `selected_party_id` is empty. The
 * login flow therefore holds this token until the party picker resolves, or
 * until `select_party` replaces it.
 */
export const loginResponseSchema = z
    .object({
        success: flag,
        account_id: text,
        tenant_id: text,
        tenant_name: text,
        version: text,
        /** The database the login answer carried, beside the build it states. */
        database: databaseInfoSchema.default({
            fingerprint: '',
            environment: '',
            commit: '',
            created: '',
        }),
        username: text,
        email: text,
        password_reset_required: flag,
        tenant_bootstrap_mode: flag,
        tenant_bootstrapping: flag,
        /**
         * Whether the account waits for a decision and holds nothing.
         *
         * The answer states it because a client renders from the answer and
         * does not read the token, which carries the same fact for services.
         */
        awaiting_authorisation: flag.default(false),
        party_setup_required: flag,
        party_setup_warning: text,
        token: text,
        error_message: text,
        message: text,
        selected_party_id: text,
        available_parties: z.array(wirePartySchema).default([]),
        default_party_id: text,
        access_lifetime_s: z.int().default(1800),
        session_id: text,
    })
    .transform((row) => ({
        success: row.success,
        accountId: row.account_id,
        tenantId: row.tenant_id,
        tenantName: row.tenant_name,
        version: row.version,
        database: row.database,
        username: row.username,
        email: row.email,
        passwordResetRequired: row.password_reset_required,
        tenantBootstrapMode: row.tenant_bootstrap_mode,
        tenantBootstrapping: row.tenant_bootstrapping,
        awaitingAuthorisation: row.awaiting_authorisation,
        partySetupRequired: row.party_setup_required,
        partySetupWarning: row.party_setup_warning,
        token: row.token,
        errorMessage: row.error_message,
        message: row.message,
        selectedPartyId: row.selected_party_id,
        availableParties: row.available_parties.map(mapParty),
        defaultPartyId: row.default_party_id,
        accessLifetimeSeconds: row.access_lifetime_s,
        sessionId: row.session_id,
    }));

export type LoginResponse = z.infer<typeof loginResponseSchema>;

/**
 * `logout_request` carries no body. The server still expects a decodable
 * payload, so the codec writes an empty map.
 */
export const emptyRequestSchema = z.object({});

/** `logout_response`. */
export const logoutResponseSchema = z.object({
    success: flag,
    message: text,
});
export type LogoutResponse = z.infer<typeof logoutResponseSchema>;

/** `refresh_request` carries no body; identity comes from the bearer token. */
export const refreshResponseSchema = z.object({
    success: flag,
    token: text,
    message: text,
    access_lifetime_s: z.int().default(1800),
});
export type RefreshResponse = z.infer<typeof refreshResponseSchema>;

/** `select_party_request` and `switch_party_request` share a body and reply. */
export const partyRequestSchema = z.object({
    party_id: uuidLike,
});
export type PartyRequest = z.infer<typeof partyRequestSchema>;

export const partyResponseSchema = z
    .object({
        success: flag,
        message: text,
        token: text,
        username: text,
        tenant_name: text,
        party_name: text,
        party_setup_required: flag,
        party_setup_warning: text,
        access_lifetime_s: z.int().default(1800),
    })
    .transform((row) => ({
        success: row.success,
        message: row.message,
        token: row.token,
        username: row.username,
        tenantName: row.tenant_name,
        partyName: row.party_name,
        partySetupRequired: row.party_setup_required,
        partySetupWarning: row.party_setup_warning,
        accessLifetimeSeconds: row.access_lifetime_s,
    }));
export type PartyResponse = z.infer<typeof partyResponseSchema>;

/**
 * `http.v1.info.get` carries no body. The reply tells the client where the
 * companion HTTP server listens, which the web client discovers right after
 * login.
 */
export const httpInfoResponseSchema = z.object({
    base_url: text,
    success: flag,
    message: text,
});
export type HttpInfoResponse = z.infer<typeof httpInfoResponseSchema>;

/** `lock_account_request` and `unlock_account_request` share a body and reply. */
export const accountIdsRequestSchema = z.object({
    account_ids: z.array(uuidLike).default([]),
});
export type AccountIdsRequest = z.infer<typeof accountIdsRequestSchema>;

/** `account_operation_result`, one per requested id. */
export const accountOperationResultSchema = z.object({
    success: flag,
    message: text,
});
export type AccountOperationResult = z.infer<typeof accountOperationResultSchema>;

export const lockResultSchema = z.object({
    results: z.array(accountOperationResultSchema).default([]),
});
export type LockResult = z.infer<typeof lockResultSchema>;

/**
 * `change_password_request_typed`.
 *
 * The untyped `change_password_request` in the header has no subject, so this
 * is the one the client sends.
 */
export const changePasswordRequestSchema = z.object({
    current_password: z.string(),
    new_password: z.string(),
});
export type ChangePasswordRequest = z.infer<typeof changePasswordRequestSchema>;

export const changePasswordResultSchema = z.object({
    success: flag,
    message: text,
});
export type ChangePasswordResult = z.infer<typeof changePasswordResultSchema>;

/** How a list request orders its page. An empty field means the key. */
export const orderSchema = z.object({
    field: z.string().default(''),
    descending: z.boolean().default(false),
});

/** `get_accounts_request_typed`, sent on `iam.v1.accounts.list`. */
export const listAccountsRequestSchema = z.object({
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(1000).default(100),
    order: orderSchema.default({ field: '', descending: false }),
    filter: z
        .object({ id_one_of: z.array(z.string()).nullable(), search: z.string().nullable() })
        .nullable()
        .default(null),
    as_of: z.string().nullable().default(null),
}) satisfies z.ZodType<GeneratedListAccountsRequest>;

/** `list_login_info_request`, sent on `iam.v1.login_info.list`. */
export const listLoginInfoRequestSchema = z.object({
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(1000).default(100),
    order: orderSchema.default({ field: '', descending: false }),
    filter: z.null().default(null),
}) satisfies z.ZodType<GeneratedListLoginInfoRequest>;
export type ListAccountsRequest = z.infer<typeof listAccountsRequestSchema>;

/**
 * One account as the server writes it, snake_case as the protocol states it.
 *
 * Exported so a module outside this one can build a reply that carries an
 * account without restating the seventeen fields, or the nil-to-null rule.
 */
export const wireAccountSchema = z.object({
    version: z.int().nonnegative().default(0),
    id: uuidSchema,
    tenant_id: uuidSchema,
    username: text,
    full_name: text,
    email: text,
    account_type: z.string().default('user'),
    account_status: text,
    job_title: text,
    reports_to_account_id: uuidSchema.nullable().default(null),
    default_party_id: uuidSchema.nullable().default(null),
    image_id: uuidSchema.nullable().default(null),
    modified_by: text,
    change_reason_code: text,
    change_commentary: text,
    performed_by: text,
    recorded_at: wireTimestampSchema,
});

/**
 * Translates one wire account into the domain type.
 *
 * The nil UUID is the server's "no value" sentinel on the reference fields, so
 * it becomes `null` here. The account carries no credential field at all: the
 * secrets live in `iam.account_credential`, which no protocol serves.
 */
export function mapAccount(row: z.infer<typeof wireAccountSchema>): Account {
    return {
        version: row.version,
        id: row.id,
        tenantId: row.tenant_id,
        username: row.username,
        fullName: row.full_name,
        email: row.email,
        accountType: parseAccountType(row.account_type),
        accountStatus: row.account_status,
        jobTitle: row.job_title,
        reportsToAccountId: orNil(row.reports_to_account_id),
        defaultPartyId: orNil(row.default_party_id),
        imageId: orNil(row.image_id),
        modifiedBy: row.modified_by,
        changeReasonCode: row.change_reason_code,
        changeCommentary: row.change_commentary,
        performedBy: row.performed_by,
        recordedAt: row.recorded_at,
    };
}

const NIL_UUID = '00000000-0000-0000-0000-000000000000';

function orNil(value: Uuid | null): Uuid | null {
    return value === null || value === NIL_UUID ? null : value;
}

function parseAccountType(value: string): Account['accountType'] {
    const parsed = accountSchema.shape.accountType.safeParse(value);
    return parsed.success ? parsed.data : 'user';
}

/**
 * `get_accounts_response`.
 *
 * The count is the wire's `total`, renamed to `totalCount` for the HTTP
 * contract, so this schema is the HTTP shape directly. `total_available_count`
 * belongs to other components' list replies; IAM states `total`.
 */
export const accountPageSchema = z
    .object({
        accounts: z.array(wireAccountSchema).default([]),
        total: z.int().nonnegative().default(0),
    })
    .transform((row) => ({
        accounts: row.accounts.map(mapAccount),
        totalCount: row.total,
    }));

/** The translated page the BFF returns and the browser consumes. */
export type WireAccountPage = z.infer<typeof accountPageSchema>;

/** `get_account_response`: the account, or nothing when the username is unknown. */
export const accountReplySchema = z
    .object({ account: wireAccountSchema.nullable().default(null) })
    .transform((row) => (row.account === null ? null : mapAccount(row.account)));

/** One login record, as the server writes it. */
const wireLoginInfoSchema = z.object({
    tenant_id: uuidSchema,
    account_id: uuidSchema,
    last_ip: text,
    last_attempt_ip: text,
    failed_logins: z.int().nonnegative().default(0),
    locked: z.boolean().default(false),
    last_login: nullableWireTimestampSchema,
    online: z.boolean().default(false),
    password_reset_required: z.boolean().default(false),
});

/**
 * Translates one wire login record into the domain type.
 *
 * Field by field rather than by renaming keys, so a column added to the server's
 * struct is not forwarded until somebody decides a screen may show it.
 */
function mapLoginInfo(row: z.infer<typeof wireLoginInfoSchema>): LoginInfo {
    return {
        tenantId: row.tenant_id,
        accountId: row.account_id,
        lastIp: row.last_ip,
        lastAttemptIp: row.last_attempt_ip,
        failedLogins: row.failed_logins,
        locked: row.locked,
        lastLogin: row.last_login,
        online: row.online,
        passwordResetRequired: row.password_reset_required,
    };
}

/** `get_login_info_response`: the record, or nothing when the account has none. */
export const loginInfoReplySchema = z
    .object({ login_info: wireLoginInfoSchema.nullable().default(null) })
    .transform((row) => (row.login_info === null ? null : mapLoginInfo(row.login_info)));

/** `list_login_info_response`. IAM states the count as `total`. */
export const loginInfoPageSchema = z
    .object({
        login_info: z.array(wireLoginInfoSchema).default([]),
        total: z.int().nonnegative().default(0),
    })
    .transform((row) => ({
        loginInfo: row.login_info.map(mapLoginInfo),
        totalCount: row.total,
    }));

/** The translated page the BFF returns and the browser consumes. */
export type WireLoginInfoPage = z.infer<typeof loginInfoPageSchema>;

/** One session, as the server writes it. */
const wireSessionSchema = z.object({
    tenant_id: uuidSchema,
    id: uuidSchema,
    account_id: uuidSchema,
    start_time: wireTimestampSchema,
    /*
     * An open session has no closing instant: the server writes a nullable
     * timestamp, so the field is the wire shape or null, never ''.
     */
    end_time: nullableWireTimestampSchema,
    client_ip: text,
    client_identifier: text,
    client_version_major: z.int().nonnegative().default(0),
    client_version_minor: z.int().nonnegative().default(0),
    bytes_sent: z.int().nonnegative().default(0),
    bytes_received: z.int().nonnegative().default(0),
    country_code: text,
    protocol: text,
    agent_grant_id: uuidSchema.nullable().default(null),
});

/** Translates one wire session into the domain type, field by field. */
function mapSession(row: z.infer<typeof wireSessionSchema>): Session {
    return {
        tenantId: row.tenant_id,
        id: row.id,
        accountId: row.account_id,
        startTime: row.start_time,
        endTime: row.end_time,
        clientIp: row.client_ip,
        clientIdentifier: row.client_identifier,
        clientVersionMajor: row.client_version_major,
        clientVersionMinor: row.client_version_minor,
        bytesSent: row.bytes_sent,
        bytesReceived: row.bytes_received,
        countryCode: row.country_code,
        protocol: row.protocol,
        agentGrantId: row.agent_grant_id,
    };
}

/** `list_sessions_response`. IAM states the count as `total`. */
export const sessionPageSchema = z
    .object({
        sessions: z.array(wireSessionSchema).default([]),
        total: z.int().nonnegative().default(0),
    })
    .transform((row) => ({
        sessions: row.sessions.map(mapSession),
        totalCount: row.total,
    }));

/** The translated page the BFF returns and the browser consumes. */
export type WireSessionPage = z.infer<typeof sessionPageSchema>;

/**
 * `list_auth_events_response`.
 *
 * The account and the session are carried as text: a failure records the
 * username it was tried for and no account, so a schema that demanded an
 * identifier would refuse the very rows the log exists to hold.
 */
const wireAuthEventSchema = z.object({
    id: z.string().default(''),
    event_time: wireTimestampSchema,
    account_id: text,
    event_type: text,
    username: text,
    session_id: text,
    party_id: text,
    error_detail: text,
});

/** Translates one wire authentication event, field by field. */
function mapAuthEvent(row: z.infer<typeof wireAuthEventSchema>): AuthEvent {
    return {
        id: row.id,
        eventTime: row.event_time,
        accountId: row.account_id,
        eventType: row.event_type,
        username: row.username,
        sessionId: row.session_id,
        partyId: row.party_id,
        errorDetail: row.error_detail,
    };
}

export const authEventListSchema = z
    .object({ events: z.array(wireAuthEventSchema).default([]) })
    .transform((row) => ({ events: row.events.map(mapAuthEvent) }));

/** The authentication events the BFF returns and the browser consumes. */
export type WireAuthEventList = z.infer<typeof authEventListSchema>;

/**
 * `get_session_statistics_response`.
 *
 * The handler aggregates the sessions table, so the doubles arrive as text on
 * some drivers and as numbers on others; the schema accepts both rather than
 * letting a representation decide whether a day is shown.
 */
const wireSessionStatisticsSchema = z.object({
    day: text,
    account_id: text,
    session_count: z.coerce.number().pipe(z.int().nonnegative()).default(0),
    avg_duration_seconds: z.coerce.number().default(0),
    total_bytes_sent: z.coerce.number().pipe(z.int().nonnegative()).default(0),
    total_bytes_received: z.coerce.number().pipe(z.int().nonnegative()).default(0),
    avg_bytes_sent: z.coerce.number().default(0),
    avg_bytes_received: z.coerce.number().default(0),
    unique_countries: z.coerce.number().pipe(z.int().nonnegative()).default(0),
});

/** Translates one wire statistics row, field by field. */
function mapSessionStatistics(
    row: z.infer<typeof wireSessionStatisticsSchema>,
): SessionStatisticsRow {
    return {
        day: row.day,
        accountId: row.account_id,
        sessionCount: row.session_count,
        avgDurationSeconds: row.avg_duration_seconds,
        totalBytesSent: row.total_bytes_sent,
        totalBytesReceived: row.total_bytes_received,
        avgBytesSent: row.avg_bytes_sent,
        avgBytesReceived: row.avg_bytes_received,
        uniqueCountries: row.unique_countries,
    };
}

export const sessionStatisticsListSchema = z
    .object({ rows: z.array(wireSessionStatisticsSchema).default([]) })
    .transform((row) => ({ rows: row.rows.map(mapSessionStatistics) }));

/** The session statistics the BFF returns and the browser consumes. */
export type WireSessionStatisticsList = z.infer<typeof sessionStatisticsListSchema>;

/**
 * `end_session_response`.
 *
 * The handler states a refusal the caller can act on, such as a session that
 * has already ended, in the body rather than as a failed call.
 */
export const endSessionReplySchema = z.object({
    success: flag,
    message: text,
});

export type EndSessionReply = z.infer<typeof endSessionReplySchema>;

/**
 * `lookup_country_response`.
 *
 * Not found is an answer rather than a failure: the tenant's ranges do not
 * cover the address, which is what a private address always gets. The
 * country code is empty in that case, so a caller reads `found` rather than
 * the code.
 */
export const lookupCountryReplySchema = z.object({
    country_code: text,
    found: flag,
    success: flag,
    message: text,
});

export type LookupCountryReply = z.infer<typeof lookupCountryReplySchema>;

/**
 * `get_active_sessions_response`.
 *
 * The reply carries `success` and a message beside the rows, and the handler
 * behind it answers the sessions whose end time is empty. An empty list is
 * therefore the tenant's answer rather than a failure: no session is open.
 */
export const activeSessionsReplySchema = z
    .object({ sessions: z.array(wireSessionSchema).default([]) })
    .transform((row) => ({ sessions: row.sessions.map(mapSession) }));

/** The active sessions the BFF returns and the browser consumes. */
export type WireActiveSessions = z.infer<typeof activeSessionsReplySchema>;

/** `list_sessions_request`, sent on `iam.v1.sessions.list`. */
export const listSessionsRequestSchema = z.object({
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(1000).default(100),
    order: orderSchema.default({ field: '', descending: false }),
    filter: z.null().default(null),
}) satisfies z.ZodType<GeneratedListSessionsRequest>;

/**
 * `get_account_request`, and `get_login_info_request` beside it.
 *
 * Both reads name one row by a key object rather than by a bare field, which is
 * the shape the server decodes: a `get` over the derived CRUD protocol takes
 * `{key: {...}}` so that a `get_many` can take `{keys: [...]}` without a second
 * request shape.
 */
export const accountUsernameRequestSchema = z.object({
    key: z.object({ username: z.string().min(1) }),
});

export const loginInfoKeyRequestSchema = z.object({
    key: z.object({ account_id: uuidSchema }),
});

/** Narrowing helper: a UUID the endpoint will accept. */
export const partyIdSchema = z.string().regex(/^[0-9a-f-]{36}$/);

/** Re-exported so callers can validate a party in isolation. */
export { partySummarySchema };

/**
 * The change reasons a write may carry.
 *
 * Read from the DQ service rather than declared here as a list, because the set
 * is data that differs per deployment. The three `applies_to_*` flags are what
 * decide which reasons are offered for which operation, and
 * `requires_commentary` decides whether an explanation is mandatory.
 *
 * `applies_to_new` is the wire name; the model calls the same idea create.
 */
export const changeReasonSchema = z.object({
    version: z.int().nonnegative().default(0),
    code: z.string(),
    description: z.string().default(''),
    category_code: z.string().default(''),
    applies_to_new: z.boolean().default(false),
    applies_to_amend: z.boolean().default(false),
    applies_to_delete: z.boolean().default(false),
    requires_commentary: z.boolean().default(false),
    display_order: z.int().default(0),
});

export type ChangeReason = z.infer<typeof changeReasonSchema>;

export const changeReasonPageSchema = z.object({
    reasons: z.array(changeReasonSchema).default([]),
    total_available_count: z.int().nonnegative().default(0),
    success: z.boolean().default(false),
    message: z.string().default(''),
});

/** The seven outcomes a request can end in. */
export const outcomeSchema = z.enum([
    'ok',
    'invalid',
    'denied',
    'missing',
    'conflict',
    'unavailable',
    'failed',
]);

/**
 * The result every generated entity response carries.
 *
 * Only the outcome and its words: a caller that acts on a failure reads the
 * code, and the field failures a validation carries are for a form that is
 * not what reads these.
 */
export const resultEnvelopeSchema = z.object({
    outcome: outcomeSchema,
    code: z.string().default(''),
    message: z.string().default(''),
});

/** One field a request got wrong, named so the caller can act on it. */
export const fieldFailureSchema = z.object({
    field: z.string().default(''),
    code: z.string().default(''),
    message: z.string().default(''),
});

/**
 * The result as a form reads it, field failures whole.
 *
 * A form branches on the field and the code, as the profile screen does with
 * `field_not_self_writable`, so the failures the envelope above drops are
 * kept here.
 */
export const decidedResultSchema = z.object({
    outcome: outcomeSchema,
    code: z.string().default(''),
    message: z.string().default(''),
    fields: z.array(fieldFailureSchema).default([]),
});

export type DecidedResult = z.infer<typeof decidedResultSchema>;

/**
 * `update_self_account_response`: what the write decided, and the account as
 * written.
 *
 * The account is stated only when the outcome is ok. The result keeps its
 * field failures because the profile panel branches on them. It sits here
 * rather than beside `accountReplySchema` because it reads the result block
 * above, and a schema that named one declared below it would fail at load.
 */
export const accountWriteReplySchema = z
    .object({
        result: decidedResultSchema,
        account: wireAccountSchema.nullable().default(null),
    })
    .transform((row) => ({
        result: row.result,
        account: row.account === null ? null : mapAccount(row.account),
    }));

export type AccountWriteReply = z.infer<typeof accountWriteReplySchema>;

/**
 * One step kind a starting point orders.
 *
 * The arguments the kind consumes stay on the server. The kind fixes their
 * shape in code, so a screen that carried them would be reading a handler's
 * contract; what the starting-point card shows is the kind and its position.
 */
export const seedProfileStepSchema = z.object({
    step_kind: z.string(),
    display_order: z.int().default(0),
});

/**
 * A list of strings the server holds as a serialised JSON array.
 *
 * The column is `jsonb`, so the database guarantees valid JSON and not an
 * array: a writer can store an object there. Reading one as a list is
 * therefore a parse with a refusal, not a cast, so a row that is not a list
 * fails the read it reached rather than quietly showing no bullets.
 */
const jsonStringListSchema = z.string().transform((raw, ctx) => {
    /*
     * A nullable `jsonb` column reaches the wire as an empty string, not as
     * null: the generated domain member is a plain `std::string`, so the
     * mapper writes nothing for a SQL null. No choices is that empty string.
     */
    if (raw === '') {
        return [];
    }
    let parsed: unknown;
    try {
        parsed = JSON.parse(raw);
    } catch (cause) {
        ctx.addIssue({ code: 'custom', message: 'Not JSON', cause });
        return z.NEVER;
    }
    if (!Array.isArray(parsed) || parsed.some((item) => typeof item !== 'string')) {
        ctx.addIssue({ code: 'custom', message: 'Not a JSON array of strings' });
        return z.NEVER;
    }
    return parsed as string[];
});

/**
 * One input a starting point's form declares.
 *
 * The type is a word rather than a value because one table carries every
 * type, and the default stays text for the same reason: the form reads the
 * type to pick its widget and parses the default with it. A `choice` carries
 * the values it accepts; anything else carries none.
 */
export const seedProfileParameterSchema = z.object({
    name: z.string(),
    label: z.string().default(''),
    data_type: z.string().default('string'),
    choices_json: jsonStringListSchema.nullable().default(null),
    default_value: z.string().default(''),
    is_required: z.boolean().default(false),
    description: z.string().default(''),
    display_order: z.int().default(0),
});

/**
 * A starting point a new tenant is provisioned from.
 *
 * The tenant details are the ones the profile prefills, and an empty one
 * states that the form starts blank there. The bullets are the card's, in
 * the order it shows them. The surrogate id is carried because the steps and
 * the parameters are read by it, and the audit tail and the tenant the row
 * belongs to are not: nothing that reads a starting point may act on them.
 */
export const seedProfileSchema = z.object({
    id: uuidSchema,
    code: z.string(),
    name: z.string(),
    summary: z.string().default(''),
    audience: z.string().default(''),
    bullets_json: jsonStringListSchema.default([]),
    tenant_name: z.string().default(''),
    tenant_code: z.string().default(''),
    tenant_hostname: z.string().default(''),
    admin_username: z.string().default(''),
    admin_email: z.string().default(''),
    inherits_admin_password: z.boolean().default(false),
    force_password_change: z.boolean().default(false),
    display_order: z.int().default(0),
});

/** One page of starting points, and the result the read carries. */
export const listSeedProfilesRequestSchema = z.object({
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(200).default(50),
    order: z
        .object({
            field: z.string().default(''),
            descending: z.boolean().default(false),
        })
        .default({ field: '', descending: false }),
    filter: z.null().default(null),
    as_of: z.string().nullable().default(null),
}) satisfies z.ZodType<GeneratedListSeedProfilesRequest>;

/**
 * One profile's steps, or its parameters.
 *
 * Every field is stated rather than left out, including the filter, because
 * the server decodes the request into a struct that names them all. The
 * scope and the order are stated and the server's own read decides both: a
 * profile's children are a flat list ordered by the display order the rows
 * carry.
 */
export const listSeedProfileChildrenRequestSchema = z.object({
    seed_profile_id: uuidSchema,
    scope: z.enum(['direct', 'subtree']).default('direct'),
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(1000).default(200),
    order: z
        .object({
            field: z.string().default(''),
            descending: z.boolean().default(false),
        })
        .default({ field: '', descending: false }),
    filter: z.null().default(null),
});

export const seedProfilePageSchema = z.object({
    result: resultEnvelopeSchema,
    seed_profiles: z.array(seedProfileSchema).default([]),
    total: z.int().nonnegative().default(0),
});

export const seedProfileStepPageSchema = z.object({
    result: resultEnvelopeSchema,
    seed_profile_steps: z.array(seedProfileStepSchema).default([]),
    total: z.int().nonnegative().default(0),
});

export const seedProfileParameterPageSchema = z.object({
    result: resultEnvelopeSchema,
    seed_profile_parameters: z.array(seedProfileParameterSchema).default([]),
    total: z.int().nonnegative().default(0),
});

/**
 * A starting point as the interface reads it.
 *
 * The three reads behind it are composed into one shape, because the screen
 * that chooses a starting point shows the profile, the steps it orders and
 * the form it declares at once, and a browser that joined three replies would
 * be holding the profile's structure itself. The names are camelCase from
 * here on: this is the shape the browser parses, not the wire.
 */
export const seedProfileChoiceSchema = z.object({
    code: z.string(),
    name: z.string(),
    summary: z.string().default(''),
    audience: z.string().default(''),
    bullets: z.array(z.string()).default([]),
    tenant: z.object({
        name: z.string().default(''),
        code: z.string().default(''),
        hostname: z.string().default(''),
        adminUsername: z.string().default(''),
        adminEmail: z.string().default(''),
    }),
    inheritsAdminPassword: z.boolean().default(false),
    forcePasswordChange: z.boolean().default(false),
    order: z.int().default(0),
    steps: z
        .array(
            z.object({
                kind: z.string(),
                order: z.int().default(0),
            }),
        )
        .default([]),
    parameters: z
        .array(
            z.object({
                name: z.string(),
                label: z.string().default(''),
                dataType: z.string().default('string'),
                choices: z.array(z.string()).default([]),
                defaultValue: z.string().default(''),
                required: z.boolean().default(false),
                hint: z.string().default(''),
                order: z.int().default(0),
            }),
        )
        .default([]),
});

export type SeedProfileChoice = z.infer<typeof seedProfileChoiceSchema>;

/**
 * Joins a profile and its two child reads into the shape the interface reads.
 *
 * The children are the server's order, which is the display order they
 * carry. The profile itself is not: its page is ordered by the key, so the
 * caller sorts the joined list by the order the profile declares.
 */
export function toSeedProfileChoice(
    profile: z.infer<typeof seedProfileSchema>,
    steps: readonly z.infer<typeof seedProfileStepSchema>[],
    parameters: readonly z.infer<typeof seedProfileParameterSchema>[],
): SeedProfileChoice {
    return {
        code: profile.code,
        name: profile.name,
        summary: profile.summary,
        audience: profile.audience,
        bullets: profile.bullets_json,
        tenant: {
            name: profile.tenant_name,
            code: profile.tenant_code,
            hostname: profile.tenant_hostname,
            adminUsername: profile.admin_username,
            adminEmail: profile.admin_email,
        },
        inheritsAdminPassword: profile.inherits_admin_password,
        forcePasswordChange: profile.force_password_change,
        order: profile.display_order,
        steps: steps.map((step) => ({ kind: step.step_kind, order: step.display_order })),
        parameters: parameters.map((parameter) => ({
            name: parameter.name,
            label: parameter.label,
            dataType: parameter.data_type,
            choices: parameter.choices_json ?? [],
            defaultValue: parameter.default_value,
            required: parameter.is_required,
            hint: parameter.description,
            order: parameter.display_order,
        })),
    };
}

/** The body of the browser's starting-point read. */
export const seedProfilesResponseSchema = z.object({
    profiles: z.array(seedProfileChoiceSchema).default([]),
});

export type SeedProfilesResponse = z.infer<typeof seedProfilesResponseSchema>;

/**
 * One legal entity a deployment can start a tenant from, as a screen reads it.
 *
 * The read behind it matches the root legal entities the deployment holds
 * against what a person typed, and this is the part of that answer a screen
 * needs: the LEI that names the entity, the name a person recognises it by, the
 * country it is registered in, and how many parties its hierarchy would create,
 * which is the work choosing it starts.
 */
export const leiEntityChoiceSchema = z.object({
    lei: z.string().default(''),
    legalName: z.string().default(''),
    country: z.string().default(''),
    partyCount: z.number().default(0),
});

export type LeiEntityChoice = z.infer<typeof leiEntityChoiceSchema>;

/** The body of the browser's legal-entity read. */
export const leiEntitiesResponseSchema = z.object({
    entities: z.array(leiEntityChoiceSchema).default([]),
});

export type LeiEntitiesResponse = z.infer<typeof leiEntitiesResponseSchema>;

/** The server's own answer, before it is read in the interface's terms. */
export const leiEntitySummaryResponseSchema = z.object({
    success: z.boolean().default(false),
    error_message: z.string().default(''),
    entities: z
        .array(
            z.object({
                lei: z.string().default(''),
                entity_legal_name: z.string().default(''),
                entity_category: z.string().default(''),
                country: z.string().default(''),
            }),
        )
        .default([]),
});

export type LeiEntitySummaryResponse = z.infer<typeof leiEntitySummaryResponseSchema>;

/** The server's answer to a legal-entity search, before it is read. */
export const searchLeiEntitiesResponseSchema = z.object({
    success: z.boolean().default(false),
    error_message: z.string().default(''),
    entities: z
        .array(
            z.object({
                lei: z.string().default(''),
                entity_legal_name: z.string().default(''),
                entity_category: z.string().default(''),
                country: z.string().default(''),
                party_count: z.number().default(0),
            }),
        )
        .default([]),
});

export type SearchLeiEntitiesResponse = z.infer<typeof searchLeiEntitiesResponseSchema>;

/**
 * A party of the caller's tenant, as a screen or a route reads it.
 *
 * The identifier the parent column carries is the one that decides where the
 * party sits: a party hangs under another, and exactly one party of a tenant
 * sits at the top. The audit tail and the image are not here, because nothing
 * that reads a party to place it may act on them.
 */
const optionalUuidSchema = z
    .string()
    .nullish()
    .transform((value) => (value === null || value === undefined || value === '' ? null : value));

export const partyWireRowSchema = z.object({
    id: uuidSchema,
    short_code: z.string().default(''),
    full_name: z.string().default(''),
    party_category: z.string().default(''),
    party_type: z.string().default(''),
    parent_party_id: optionalUuidSchema,
    business_center_code: z.string().default(''),
    status: z.string().default(''),
});

export type PartyRow = z.infer<typeof partyWireRowSchema>;

/** The server's answer to a party page read, before it is read in one's terms. */
export const listPartiesReplySchema = z.object({
    result: resultEnvelopeSchema,
    parties: z.array(partyWireRowSchema).default([]),
    total: z.int().nonnegative().default(0),
});

/**
 * One party a party journey needs placed, and the request that places it.
 *
 * A party write states what the row is and what the writer believes about it.
 * A party being added believes nothing exists yet, which is the precondition
 * that makes a second attempt at the same short code a refusal rather than a
 * second row.
 */
export function toPutPartyChange(input: {
    readonly id: string;
    readonly shortCode: string;
    readonly fullName: string;
    readonly parentPartyId: string | null;
}): PartyChange {
    return {
        write: {
            id: input.id,
            short_code: input.shortCode,
            full_name: input.fullName,
            /*
             * Left blank so the server generates it: the codename is the
             * party's queue prefix and is immutable once assigned, which is a
             * rule about the deployment and not about this screen.
             */
            codename: '',
            transliterated_name: null,
            /* A party a person adds is an operational one, never the system's. */
            party_category: 'Operational',
            party_type: 'Corporate',
            parent_party_id: input.parentPartyId,
            /* The global sentinel business centre, which every tenant seeds. */
            business_center_code: 'WRLD',
            /*
             * Inactive until the run reaches its activate step. A party born
             * active would make that step a step that does nothing.
             */
            status: 'Inactive',
            image_id: null,
            /*
             * A party a person adds is never the place registrations land:
             * the tenant administrator nominates that one deliberately, on
             * the tenant's own party.
             */
            is_registration_default: false,
            /*
             * A party a person adds permits every type the catalogue states,
             * and narrows the set later, at the desk or the book, once the
             * firm has approved one.
             */
            restricts_product_types: false,
        },
        precondition: { kind: 'must_not_exist', version: null },
    };
}

/** What a party write answered, as the interface reads it. */
export const putPartyResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    partyId: z.string().default(''),
});

export type PutPartyResult = z.infer<typeof putPartyResultSchema>;

/** The server's own answer to a party write, before it is read as a result. */
export const putPartyReplySchema = z.object({
    result: resultEnvelopeSchema,
    party: partyWireRowSchema.nullish(),
});

/** The interface's result, read from the server's answer. */
export function toPutPartyResult(
    reply: z.infer<typeof putPartyReplySchema>,
    partyId: string,
): PutPartyResult {
    return {
        success: reply.result.outcome === 'ok',
        message: reply.result.message,
        partyId: reply.result.outcome === 'ok' ? partyId : '',
    };
}

/**
 * A request to add one party of the caller's own tenant.
 *
 * The legal name is what the party is called and the short code is what people
 * type to reach it. The LEI is carried only when the party was built from a
 * legal entity the deployment holds: a party that is not one of them has no
 * LEI, and an empty value is what says so rather than a flag beside it.
 *
 * The starting point is not here. A party's data is the deployment's own, the
 * profiles that state it are the system tenant's rows, and a tenant
 * administrator reads only its own; the service that holds both is the one that
 * decides which stage a party is published by.
 */
export const provisionPartyRequestSchema = z.object({
    fullName: z.string().min(1),
    shortCode: z.string().min(1),
    lei: z.string().default(''),
});

export type ProvisionPartyRequest = z.infer<typeof provisionPartyRequestSchema>;

/**
 * What adding a party answered, as the interface reads it.
 *
 * The party exists and the run that publishes its data exists by the time this
 * answers, so both identifiers travel: the party is what the screen names and
 * the run is what it follows.
 */
export const provisionPartyResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    partyId: z.string().default(''),
});

export type ProvisionPartyResult = z.infer<typeof provisionPartyResultSchema>;

/** The server's own answer to the party stage, before it is read as a result. */
export const provisionPartyReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instance_id: z.string().default(''),
    party_id: z.string().default(''),
});

/**
 * The wire command one party-stage request becomes.
 *
 * The LEI travels with it when the party was built from an entity the
 * deployment holds, and the run records it against the party: a party
 * identifier carries the party its writing session acts in, so the person who
 * adds a party cannot write it from the session they are in.
 */
export function toProvisionPartyCommand(input: {
    readonly party: string;
    readonly profileCode: string;
    readonly lei: string;
}): ProvisionPartyCommand {
    return { party: input.party, profile_code: input.profileCode, lei: input.lei };
}

/** The interface's result, read from the server's answer. */
export function toProvisionPartyResult(
    reply: z.infer<typeof provisionPartyReplySchema>,
): ProvisionPartyResult {
    return {
        success: reply.success,
        message: reply.message,
        instanceId: reply.instance_id,
        partyId: reply.party_id,
    };
}

/**
 * A request to provision one tenant from a starting point.
 *
 * The profile's parameters travel as a list of `name=value` entries, because
 * the shell fills them from one command line; the browser holds them as a map
 * keyed by parameter name, which is what its form produces.
 * `toProvisionTenantCommand` is the one place the two meet.
 *
 * The tenant's type is not here. It is the profile's, and a request that named
 * it would be a second starting point beside the one the person chose.
 */
export const provisionTenantRequestSchema = z.object({
    profileCode: z.string().min(1),
    tenantCode: z.string().min(1),
    tenantName: z.string().min(1),
    tenantHostname: z.string().min(1),
    tenantDescription: z.string().default(''),
    adminUsername: z.string().min(1),
    adminEmail: z.string().min(1),
    adminPassword: z.string().min(1),
    parameters: z.record(z.string(), z.string()).default({}),
});

export type ProvisionTenantRequest = z.infer<typeof provisionTenantRequestSchema>;

/**
 * What the provision verb answered, as the interface reads it.
 *
 * The instance id is what the journey follows: the steps the profile orders run
 * after the answer, and the progress read names them by this id.
 *
 * `success` defaults to false, so a reply that arrives without the field reads
 * as a failure the caller can see rather than a success nobody has checked.
 */
export const provisionTenantResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    tenantId: z.string().default(''),
    accountId: z.string().default(''),
});

export type ProvisionTenantResult = z.infer<typeof provisionTenantResultSchema>;

/** The server's own answer to the provision verb, before it is read as a result. */
export const provisionTenantReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instance_id: z.string().default(''),
    tenant_id: z.string().default(''),
    account_id: z.string().default(''),
});

/** The wire command one request becomes. */
export function toProvisionTenantCommand(request: ProvisionTenantRequest): ProvisionTenantCommand {
    return {
        profile_code: request.profileCode,
        tenant_code: request.tenantCode,
        tenant_name: request.tenantName,
        tenant_hostname: request.tenantHostname,
        tenant_description: request.tenantDescription,
        admin_username: request.adminUsername,
        admin_email: request.adminEmail,
        admin_password: request.adminPassword,
        parameters: Object.entries(request.parameters).map(([name, value]) => `${name}=${value}`),
    };
}

/** The interface's result, read from the server's answer. */
export function toProvisionTenantResult(
    reply: z.infer<typeof provisionTenantReplySchema>,
): ProvisionTenantResult {
    return {
        success: reply.success,
        message: reply.message,
        instanceId: reply.instance_id,
        tenantId: reply.tenant_id,
        accountId: reply.account_id,
    };
}

/**
 * One line of the rail a person watching a run reads.
 *
 * The engine's own summary of a step, mirrored: the operation's name, the
 * state it is in, the error it carries when it failed, and one log entry per
 * item it could not do cleanly. `status` is the state's name rather than an
 * id, because the state machine's names are what the server answers and a
 * client that mapped them would be a second place for the machine to live.
 */
export const workflowStepSummarySchema = z.object({
    id: z.string().default(''),
    name: z.string().default(''),
    /*
     * The step's name and description in a person's words, as the run's own
     * definition declared them. Both default to empty, because an instance
     * started before a step had words carries none and the name stands in.
     */
    label: z.string().default(''),
    description: z.string().default(''),
    status: z.string().default(''),
    step_index: z.number().int().default(0),
    created_at: wireTimestampSchema,
    started_at: nullableWireTimestampSchema,
    completed_at: nullableWireTimestampSchema,
    error: z.string().default(''),
    /*
     * The answer the step's own service gave, as the engine stored it. It is a
     * string and not an object here: the shape belongs to the step's kind, and
     * a screen that understands a kind reads it.
     */
    result_json: z.string().default(''),
    log: z
        .array(
            z.object({
                level: z.string().default('info'),
                message: z.string().default(''),
                context: z.string().default(''),
            }),
        )
        .default([]),
    /**
     * The progress a running step last reported, and its counts when it
     * counts. Empty when the step is not running or reported none.
     */
    progress: z.string().default(''),
    progress_done: z.number().int().nullable().default(null),
    progress_total: z.number().int().nullable().default(null),
}) satisfies z.ZodType<WireWorkflowStepSummary>;

export type WorkflowStepSummary = z.infer<typeof workflowStepSummarySchema>;

/**
 * A run as the progress read answers it.
 *
 * `status` names the run's state, `step_count` says how many it declared, and
 * `steps` holds one summary per step the run has materialised. There is no
 * current step, because a graph run may have several in flight at once.
 * `success` defaults to false, so an answer that arrives without it reads as a
 * failure the caller can see.
 */
export const workflowProgressSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    status: z.string().default(''),
    error: z.string().default(''),
    step_count: z.number().int().default(0),
    steps: z.array(workflowStepSummarySchema).default([]),
}) satisfies z.ZodType<GetWorkflowStepsResponse>;

export type WorkflowProgress = z.infer<typeof workflowProgressSchema>;

/** The wire request the progress read takes, as the generated type states it. */
export function toGetWorkflowStepsRequest(instanceId: string): GetWorkflowStepsRequest {
    return { workflow_instance_id: instanceId };
}

/**
 * A retry, as the interface asks for one.
 *
 * The step is named only when a person chooses to resume somewhere other than
 * where the run stopped; an empty name means the step that failed.
 */
export const retryWorkflowInstanceRequestSchema = z.object({
    workflowInstanceId: z.string().min(1),
    stepName: z.string().default(''),
});

export type RetryWorkflowInstanceRequest = z.infer<typeof retryWorkflowInstanceRequestSchema>;

/** What the retry answered, as the interface reads it. */
export const retryWorkflowInstanceResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    stepIndex: z.number().int().default(-1),
    stepName: z.string().default(''),
});

export type RetryWorkflowInstanceResult = z.infer<typeof retryWorkflowInstanceResultSchema>;

/** The server's own answer to the retry, before it is read as a result. */
export const retryWorkflowInstanceReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    workflow_instance_id: z.string().default(''),
    step_index: z.number().int().default(-1),
    step_name: z.string().default(''),
}) satisfies z.ZodType<RetryWorkflowInstanceResponse>;

/** The wire command one retry request becomes. */
export function toRetryWorkflowInstanceCommand(
    request: RetryWorkflowInstanceRequest,
): WireRetryWorkflowInstanceRequest {
    return {
        workflow_instance_id: request.workflowInstanceId,
        step_name: request.stepName,
    };
}

/** The interface's result, read from the server's answer. */
export function toRetryWorkflowInstanceResult(
    reply: z.infer<typeof retryWorkflowInstanceReplySchema>,
): RetryWorkflowInstanceResult {
    return {
        success: reply.success,
        message: reply.message,
        instanceId: reply.workflow_instance_id,
        stepIndex: reply.step_index,
        stepName: reply.step_name,
    };
}

/**
 * The rules a password must satisfy, as the server states them.
 *
 * A screen shows these rules before anybody has signed in, so the read needs
 * no session. The rules live in the server's validator and nowhere else: a
 * client that states them states the server's record rather than a copy of it.
 */
export const passwordPolicySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    minLength: z.number().int().default(0),
    requireUppercase: z.boolean().default(false),
    requireLowercase: z.boolean().default(false),
    requireDigit: z.boolean().default(false),
    requireSpecial: z.boolean().default(false),
    specialChars: z.string().default(''),
});

export type PasswordPolicy = z.infer<typeof passwordPolicySchema>;

/** The server's own answer, before it is read in the interface's terms. */
export const passwordPolicyReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    min_length: z.number().int().default(0),
    require_uppercase: z.boolean().default(false),
    require_lowercase: z.boolean().default(false),
    require_digit: z.boolean().default(false),
    require_special: z.boolean().default(false),
    special_chars: z.string().default(''),
});

/** The interface's record, read from the server's answer. */
export function toPasswordPolicy(reply: z.infer<typeof passwordPolicyReplySchema>): PasswordPolicy {
    return {
        success: reply.success,
        message: reply.message,
        minLength: reply.min_length,
        requireUppercase: reply.require_uppercase,
        requireLowercase: reply.require_lowercase,
        requireDigit: reply.require_digit,
        requireSpecial: reply.require_special,
        specialChars: reply.special_chars,
    };
}

/**
 * What the deployment offers somebody who is not in it yet.
 *
 * The door asks this before it offers a form, because a deployment that refuses
 * registrations should say so rather than accept a form and refuse it. The
 * tenant is resolved from the address the request arrived at, so it is a field
 * of the request rather than something the person types.
 */
export const registrationPolicyRequestSchema = z.object({
    hostname: z.string().default(''),
});

export const registrationPolicyReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    error_code: z.string().default(''),
    signups_enabled: z.boolean().default(false),
    authorization_required: z.boolean().default(false),
    tenant_id: z.string().default(''),
    tenant_name: z.string().default(''),
    party_id: z.string().default(''),
    party_name: z.string().default(''),
    role_id: z.string().default(''),
    role_name: z.string().default(''),
    usable_now: z.boolean().default(false),
});

export type RegistrationPolicy = {
    readonly success: boolean;
    readonly message: string;
    readonly errorCode: string;
    readonly signupsEnabled: boolean;
    readonly authorizationRequired: boolean;
    readonly tenantId: string;
    readonly tenantName: string;
    readonly partyId: string;
    readonly partyName: string;
    readonly roleId: string;
    readonly roleName: string;
    readonly usableNow: boolean;
};

export function toRegistrationPolicy(
    reply: z.infer<typeof registrationPolicyReplySchema>,
): RegistrationPolicy {
    return {
        success: reply.success,
        message: reply.message,
        errorCode: reply.error_code,
        signupsEnabled: reply.signups_enabled,
        authorizationRequired: reply.authorization_required,
        tenantId: reply.tenant_id,
        tenantName: reply.tenant_name,
        partyId: reply.party_id,
        partyName: reply.party_name,
        roleId: reply.role_id,
        roleName: reply.role_name,
        usableNow: reply.usable_now,
    };
}

/** A registration to make, with the address the person arrived at. */
export const signupCommandSchema = z.object({
    principal: z.string().default(''),
    password: z.string().default(''),
    email: z.string().default(''),
    hostname: z.string().default(''),
});

export const signupReplySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    error_code: z.string().default(''),
    account_id: z.string().default(''),
    account_status: z.string().default(''),
    party_id: z.string().default(''),
    role_id: z.string().default(''),
});

export type SignupOutcome = {
    readonly success: boolean;
    readonly message: string;
    readonly errorCode: string;
    readonly accountId: string;
    /** The state the account was created in: `active` or `pending`. */
    readonly accountStatus: string;
    readonly partyId: string;
    readonly roleId: string;
};

export function toSignupOutcome(reply: z.infer<typeof signupReplySchema>): SignupOutcome {
    return {
        success: reply.success,
        message: reply.message,
        errorCode: reply.error_code,
        accountId: reply.account_id,
        accountStatus: reply.account_status,
        partyId: reply.party_id,
        roleId: reply.role_id,
    };
}

/**
 * The services roster: every expected instance, and the last it reported.
 *
 * The roster read answers one slot per expected instance, ordered by service
 * name and then slot, so a service that never reported keeps its rows and its
 * state word rather than leaving the list. The request carries no fields, and
 * the schema is strict, so a caller that sends one is refused rather than
 * having it silently stripped.
 */
export const serviceRosterRequestSchema = z
    .object({})
    .strict() satisfies z.ZodType<GetServiceRosterRequest>;

/** One expected instance as the roster read answers it. */
export const serviceRosterSlotSchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    service_account: z.string().nullable().default(null),
    /* No default: two omitted slots would collide on a list key. */
    slot: z.int().nonnegative(),
    /*
     * Running, lost or missing, in the read's own words. It stays a string
     * here: which words are the installation's is the screen's question, and
     * a word the read gains reaches the screen rather than failing the parse.
     * It has no default either, because an omitted state renders as an empty
     * tag that states nothing.
     */
    state: z.string(),
    instance_id: z.string().nullable().default(null),
    host_id: z.string().nullable().default(null),
    version: z.string().nullable().default(null),
    sampled_at: nullableWireTimestampSchema,
}) satisfies z.ZodType<ServiceRosterSlot>;

/** `get_service_roster_response`, before the rows are dated. */
export const serviceRosterReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    slots: z.array(serviceRosterSlotSchema).default([]),
}) satisfies z.ZodType<GetServiceRosterResponse>;

/**
 * One roster row as the browser reads it: the expected instance, and how long
 * ago it last reported.
 *
 * The age is marked by the BFF, which holds the same clock the samples were
 * stored against; a browser that subtracted from its own clock would state an
 * age the deployment never measured.
 */
export const serviceRosterRowSchema = serviceRosterSlotSchema.extend({
    age_seconds: z.int().nonnegative().nullable().default(null),
});

export type ServiceRosterRow = z.infer<typeof serviceRosterRowSchema>;

/** The body of the browser's services read. */
export const serviceRosterViewSchema = z.object({
    rows: z.array(serviceRosterRowSchema).default([]),
});

export type ServiceRosterView = z.infer<typeof serviceRosterViewSchema>;

/**
 * One catalogue entry, with the rows the registry states for it.
 *
 * The read names one service and answers with the entry and its child rows:
 * its dependencies, the prefixes its database role may reach, its database
 * access and the secret references it reads. A name the catalogue does not
 * carry answers with no service, which the screen states rather than treating
 * as a failed read.
 */
export const serviceGrantSchema = z.object({
    grant_kind: z.string(),
    prefix: z.string(),
    comment: text,
}) satisfies z.ZodType<ServiceGrant>;

export const serviceDbAccessSchema = z.object({
    psql_var: z.string(),
    env_key: z.string(),
    iam_role: z.string(),
    account_var: z.string().nullable().default(null),
}) satisfies z.ZodType<ServiceDbAccess>;

export const serviceSecretRefSchema = z.object({
    ref_kind: z.string(),
    name: z.string(),
}) satisfies z.ZodType<ServiceSecretRef>;

export const serviceDetailsSchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    summary: text,
    email: text,
    replicas: z.int().positive(),
    enabled: z.boolean(),
    runtime: text,
    entry_point: text,
    service_account: z.string().nullable().default(null),
    vault_consumer: z.string().nullable().default(null),
    password_secret: z.string().nullable().default(null),
    dependencies: z.array(z.string()).default([]),
    grants: z.array(serviceGrantSchema).default([]),
    db_access: serviceDbAccessSchema.nullable().default(null),
    secret_refs: z.array(serviceSecretRefSchema).default([]),
}) satisfies z.ZodType<ServiceDetails>;

/** `get_service_details_request`, strict, so a field it does not take is refused. */
export const serviceDetailsRequestSchema = z
    .object({ service_name: z.string().min(1) })
    .strict() satisfies z.ZodType<GetServiceDetailsRequest>;

/** `get_service_details_response`, before the screen reads it. */
export const serviceDetailsReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    service: serviceDetailsSchema.nullable().default(null),
}) satisfies z.ZodType<GetServiceDetailsResponse>;

/** The body of the browser's catalogue-entry read. */
export const serviceDetailsViewSchema = z.object({
    service: serviceDetailsSchema.nullable().default(null),
});

export type ServiceDetailsView = z.infer<typeof serviceDetailsViewSchema>;

/**
 * The catalogue list: every entry the registry describes, enabled or not.
 *
 * The list answers one row per service, ordered by the name a person reads, so
 * the screen opens on something to choose from. A disabled entry keeps its row:
 * the catalogue describes a process the installation chose not to run.
 */
export const serviceSummarySchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    enabled: z.boolean(),
    replicas: z.int().positive(),
}) satisfies z.ZodType<ServiceSummary>;

export const serviceCatalogueRequestSchema = z
    .object({})
    .strict() satisfies z.ZodType<GetServiceCatalogueRequest>;

export const serviceCatalogueReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    services: z.array(serviceSummarySchema).default([]),
}) satisfies z.ZodType<GetServiceCatalogueResponse>;

/** The body of the browser's catalogue list read. */
export const serviceCatalogueViewSchema = z.object({
    services: z.array(serviceSummarySchema).default([]),
});

export type ServiceCatalogueView = z.infer<typeof serviceCatalogueViewSchema>;

/**
 * The compute grid: the stored summary, one row per node, and the wrappers.
 *
 * The grid read takes no fields, because the caller's session decides what the
 * summary covers, and it carries the newest stored sample rather than a live
 * count. The node rows name their host by `host_id`; the host registry joined
 * onto them supplies the hostname a person reads, and a node the registry does
 * not know keeps its row with no name.
 */
export const gridStatsRequestSchema = z
    .object({})
    .strict() satisfies z.ZodType<GetGridStatsRequest>;

/** One node's measurements, as the grid read answers them. */
export const nodeSummarySchema = z.object({
    host_id: z.string(),
    machine: text,
    tasks_completed: z.int().nonnegative().default(0),
    tasks_failed: z.int().nonnegative().default(0),
    tasks_since_last: z.int().nonnegative().default(0),
    avg_task_duration_ms: z.int().nonnegative().default(0),
    max_task_duration_ms: z.int().nonnegative().default(0),
    input_bytes_fetched: z.int().nonnegative().default(0),
    output_bytes_uploaded: z.int().nonnegative().default(0),
    seconds_since_hb: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NodeStatsSummary>;

/** `get_grid_stats_response`: the counters and the newest sample of every node. */
export const gridStatsReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    total_hosts: z.int().nonnegative().default(0),
    online_hosts: z.int().nonnegative().default(0),
    idle_hosts: z.int().nonnegative().default(0),
    results_inactive: z.int().nonnegative().default(0),
    results_unsent: z.int().nonnegative().default(0),
    results_in_progress: z.int().nonnegative().default(0),
    results_done: z.int().nonnegative().default(0),
    total_workunits: z.int().nonnegative().default(0),
    total_batches: z.int().nonnegative().default(0),
    active_batches: z.int().nonnegative().default(0),
    outcomes_success: z.int().nonnegative().default(0),
    outcomes_client_error: z.int().nonnegative().default(0),
    outcomes_no_reply: z.int().nonnegative().default(0),
    sampled_at: wireTimestampSchema,
    node_summaries: z.array(nodeSummarySchema).default([]),
}) satisfies z.ZodType<GetGridStatsResponse>;

export type GridStatsReply = z.infer<typeof gridStatsReplySchema>;

/**
 * One column of a series: a count per bucket, or per node and bucket.
 *
 * A reply that leaves a column out is an empty column, never a column of made-up
 * zeros, because the `samples` column says which cells hold a sample at all.
 */
const countColumn = z.array(z.int().nonnegative()).default([]);

/** The ranges the grid series screen offers, and the bucket each one reads at. */
export const SERIES_RANGES = ['1h', '24h', '7d'] as const;
export type SeriesRange = (typeof SERIES_RANGES)[number];

/**
 * `get_grid_series_request`: the grid samples between two instants, in buckets.
 *
 * The range widens to whole buckets counted from the epoch, so the reply says
 * where its first bucket starts.
 */
export const gridSeriesRequestSchema = z.object({
    start_time: wireTimestampSchema,
    end_time: wireTimestampSchema,
    bucket_seconds: z.int().positive(),
}) satisfies z.ZodType<GetGridSeriesRequest>;

/** The columns of a grid series: one count per bucket, named as the grid sample names them. */
const gridSeriesColumns = {
    samples: countColumn,
    total_hosts: countColumn,
    online_hosts: countColumn,
    idle_hosts: countColumn,
    results_inactive: countColumn,
    results_unsent: countColumn,
    results_in_progress: countColumn,
    results_done: countColumn,
    total_workunits: countColumn,
    total_batches: countColumn,
    active_batches: countColumn,
    outcomes_success: countColumn,
    outcomes_client_error: countColumn,
    outcomes_no_reply: countColumn,
};

/**
 * `get_grid_series_response`: the grid samples as columns on a regular time axis.
 *
 * Bucket i starts at `start_time` plus i times `bucket_seconds`. A bucket whose
 * `samples` entry is 0 holds no sample, and its zeros are not a measurement.
 */
export const gridSeriesReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().nonnegative().default(0),
    bucket_count: z.int().nonnegative().default(0),
    ...gridSeriesColumns,
}) satisfies z.ZodType<GetGridSeriesResponse>;

export type GridSeriesReply = z.infer<typeof gridSeriesReplySchema>;

/** `get_grid_usage_request`: who uses the grid. It carries no fields; the session decides the scope. */
export const gridUsageRequestSchema = z.object({}) satisfies z.ZodType<GetGridUsageRequest>;

/** The columns of a usage: one count per group, in the order of its keys. */
const gridUsageColumns = {
    batches: countColumn,
    workunits: countColumn,
    results: countColumn,
    results_unsent: countColumn,
    results_in_progress: countColumn,
    results_done: countColumn,
    outcomes_success: countColumn,
    outcomes_failed: countColumn,
    oldest_unsent_seconds: countColumn,
};

/**
 * `get_grid_usage_response`: the grid's work counted by group, as columns.
 *
 * The group is a tenant or a party, as `group_kind` says. A system-tenant
 * session reads every tenant; any other session reads its own tenant and the
 * parties it acts for. An empty key stands for work with no party.
 */
export const gridUsageReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    group_kind: text,
    keys: z.array(z.string()).default([]),
    ...gridUsageColumns,
}) satisfies z.ZodType<GetGridUsageResponse>;

export type GridUsageReply = z.infer<typeof gridUsageReplySchema>;

/** One group of the usage: a tenant or a party, with its counts and its share of the grid. */
export const gridUsageGroupSchema = z.object({
    key: text,
    /** What a person reads: the tenant's or party's name, or none when it could not be named. */
    name: text.nullable().default(null),
    batches: z.int().nonnegative(),
    workunits: z.int().nonnegative(),
    results: z.int().nonnegative(),
    results_unsent: z.int().nonnegative(),
    results_in_progress: z.int().nonnegative(),
    results_done: z.int().nonnegative(),
    outcomes_success: z.int().nonnegative(),
    outcomes_failed: z.int().nonnegative(),
    /**
     * Seconds the oldest waiting result of the group has waited, 0 when none waits.
     * It defaults to 0 so that a compute service that predates the field still serves the view.
     */
    oldest_unsent_seconds: z.int().nonnegative().default(0),
    /** This group's results as a fraction of every result in the view, 0 when there are none. */
    share: z.number().min(0).max(1),
    /** True when the group could not be read, so its counts are not zero but unknown. */
    unavailable: z.boolean().default(false),
});

export type GridUsageGroup = z.infer<typeof gridUsageGroupSchema>;

/**
 * The usage as the BFF serves it: one group for each tenant or party, with the
 * names joined on and each group's share of the results.
 */
export const gridUsageViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    group_kind: z.enum(['tenant', 'party']),
    groups: z.array(gridUsageGroupSchema).default([]),
});

export type GridUsageView = z.infer<typeof gridUsageViewSchema>;

/** `get_node_series_request`: the node samples between two instants, in buckets. */
export const nodeSeriesRequestSchema = z.object({
    start_time: wireTimestampSchema,
    end_time: wireTimestampSchema,
    bucket_seconds: z.int().positive(),
}) satisfies z.ZodType<GetNodeSeriesRequest>;

/** One node that reported in the range. */
export const nodeSeriesNodeSchema = z.object({
    host_id: z.string(),
    machine: text,
}) satisfies z.ZodType<NodeSeriesNode>;

/**
 * The columns of a node series. Each holds nodes times buckets entries,
 * row-major: the cell of node i in bucket j is at i times `bucket_count` plus j.
 */
const nodeSeriesColumns = {
    samples: countColumn,
    tasks_completed: countColumn,
    tasks_failed: countColumn,
    tasks_since_last: countColumn,
    avg_task_duration_ms: countColumn,
    max_task_duration_ms: countColumn,
    input_bytes_fetched: countColumn,
    output_bytes_uploaded: countColumn,
};

/**
 * `get_node_series_response`: the node samples as columns on the grid series'
 * time axis, with the nodes listed once, ordered by machine and then host id.
 */
export const nodeSeriesReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().nonnegative().default(0),
    bucket_count: z.int().nonnegative().default(0),
    nodes: z.array(nodeSeriesNodeSchema).default([]),
    ...nodeSeriesColumns,
}) satisfies z.ZodType<GetNodeSeriesResponse>;

export type NodeSeriesReply = z.infer<typeof nodeSeriesReplySchema>;

/** A node of the series as the browser reads it: the wire node and the host registry's name for it. */
export const gridSeriesNodeSchema = nodeSeriesNodeSchema.extend({
    host: text.nullable().default(null),
});

/**
 * The grid series as the browser reads it: both series on one time axis.
 *
 * The BFF joins the host registry onto the nodes, so a node carries the name a
 * person reads, or none when no host names it. `read_at` is the deployment's
 * clock at the read, because a browser stamping its own would date the reading
 * by a clock the deployment never used.
 */
export const gridSeriesViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    range: z.enum(SERIES_RANGES),
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().nonnegative().default(0),
    bucket_count: z.int().nonnegative().default(0),
    grid: z.object(gridSeriesColumns),
    nodes: z.object({
        list: z.array(gridSeriesNodeSchema).default([]),
        ...nodeSeriesColumns,
    }),
});

export type GridSeriesView = z.infer<typeof gridSeriesViewSchema>;

/** One host as the registry answers it. */
const hostSchema = z.object({
    version: z.int().nonnegative().default(0),
    tenant_id: z.string(),
    id: z.string(),
    external_id: text,
    location: text,
    cpu_count: z.int().nonnegative().default(0),
    ram_mb: z.int().nonnegative().default(0),
    gpu_type: text,
    gpu_double: z.boolean().default(false),
    display_name: text,
    credit_total: z.number().default(0),
    modified_by: text,
    performed_by: text,
    change_reason_code: text,
    change_commentary: text,
    recorded_at: wireTimestampSchema,
}) satisfies z.ZodType<Host>;

/** `list_hosts_request`, sent on `compute.v1.hosts.list`. */
export const listHostsRequestSchema = z.object({
    offset: z.int().nonnegative().default(0),
    limit: z.int().positive().max(1000).default(1000),
    order: orderSchema.default({ field: '', descending: false }),
    filter: z
        .object({ id_one_of: z.array(z.string()).nullable() })
        .nullable()
        .default(null),
    as_of: z.string().nullable().default(null),
}) satisfies z.ZodType<ListHostsRequest>;

/** `list_hosts_response`: one page of the host registry. */
export const listHostsReplySchema = z.object({
    result: decidedResultSchema,
    hosts: z.array(hostSchema).default([]),
    total: z.int().nonnegative().default(0),
}) satisfies z.ZodType<ListHostsResponse>;

/**
 * One node row as the browser reads it: the measurements, the hostname, and the
 * runner that reports for the node.
 *
 * The runner fields are folded onto the node rather than listed beside it,
 * because one runner runs on each machine, so a second table would restate the
 * node rows in another order. A node whose slot no instance fills keeps its row
 * with the missing state and no instance or version.
 */
export const gridNodeRowSchema = nodeSummarySchema.extend({
    host: text.nullable().default(null),
    cpu_count: z.int().nonnegative().default(0),
    ram_mb: z.int().nonnegative().default(0),
    instance_id: z.string().nullable().default(null),
    state: z.string().default('missing'),
    version: z.string().nullable().default(null),
});

export type GridNodeRow = z.infer<typeof gridNodeRowSchema>;

/** The body of the browser's grid read. */
export const gridViewSchema = z.object({
    sampled_at: nullableWireTimestampSchema,
    total_hosts: z.int().nonnegative().default(0),
    online_hosts: z.int().nonnegative().default(0),
    idle_hosts: z.int().nonnegative().default(0),
    total_workunits: z.int().nonnegative().default(0),
    total_batches: z.int().nonnegative().default(0),
    active_batches: z.int().nonnegative().default(0),
    outcomes_success: z.int().nonnegative().default(0),
    outcomes_client_error: z.int().nonnegative().default(0),
    outcomes_no_reply: z.int().nonnegative().default(0),
    nodes: z.array(gridNodeRowSchema).default([]),
});

export type GridView = z.infer<typeof gridViewSchema>;

/**
 * The NATS server and stream samples: two reads over the stored samples.
 *
 * Both queries carry a time range and a limit rather than a row key, and the
 * range is start-inclusive and end-exclusive, so adjacent ranges tile without
 * overlapping and without a gap. The server query carries nothing else; the
 * stream query names the one stream it reads, because no read lists the
 * streams that have samples.
 */
export const natsServerSamplesQuerySchema = z.object({
    start_time: wireTimestampSchema,
    end_time: wireTimestampSchema,
    limit: z.int().positive().max(1000).default(1000),
}) satisfies z.ZodType<GetNatsServerSamplesRequest['query']>;

/** `get_nats_server_samples_request`, sent on `telemetry.v1.nats_server_samples.list`. */
export const natsServerSamplesRequestSchema = z.object({
    query: natsServerSamplesQuerySchema,
}) satisfies z.ZodType<GetNatsServerSamplesRequest>;

/** One server sample. The counters run since the NATS server started. */
export const natsServerSampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    in_msgs: z.int().nonnegative().default(0),
    out_msgs: z.int().nonnegative().default(0),
    in_bytes: z.int().nonnegative().default(0),
    out_bytes: z.int().nonnegative().default(0),
    connections: z.int().nonnegative().default(0),
    mem_bytes: z.int().nonnegative().default(0),
    slow_consumers: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NatsServerSample>;

/** `get_nats_server_samples_response`, newest first as the read orders them. */
export const natsServerSamplesReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    samples: z.array(natsServerSampleSchema).default([]),
}) satisfies z.ZodType<GetNatsServerSamplesResponse>;

export const natsStreamSamplesQuerySchema = z.object({
    stream_name: z.string().min(1),
    start_time: wireTimestampSchema,
    end_time: wireTimestampSchema,
    limit: z.int().positive().max(1000).default(1000),
}) satisfies z.ZodType<GetNatsStreamSamplesRequest['query']>;

/** `get_nats_stream_samples_request`, sent on `telemetry.v1.nats_stream_samples.list`. */
export const natsStreamSamplesRequestSchema = z.object({
    query: natsStreamSamplesQuerySchema,
}) satisfies z.ZodType<GetNatsStreamSamplesRequest>;

/** One stream sample: what a stream stored, and its active consumers. */
export const natsStreamSampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    stream_name: z.string(),
    messages: z.int().nonnegative().default(0),
    bytes: z.int().nonnegative().default(0),
    consumer_count: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NatsStreamSample>;

/** `get_nats_stream_samples_response`, newest first as the read orders them. */
export const natsStreamSamplesReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    samples: z.array(natsStreamSampleSchema).default([]),
}) satisfies z.ZodType<GetNatsStreamSamplesResponse>;

/**
 * The message bus as the browser reads it.
 *
 * The server samples arrive newest first, exactly as the read orders them, so
 * the vitals take the first and the movement across the range takes the last.
 * The stream rows carry the newest sample of each stream the route read, one
 * row per stream, because the read that lists the streams does not exist yet.
 */
export const busViewSchema = z.object({
    sampled_at: nullableWireTimestampSchema,
    samples: z.array(natsServerSampleSchema).default([]),
    streams: z.array(natsStreamSampleSchema).default([]),
});

export type BusView = z.infer<typeof busViewSchema>;

/**
 * The telemetry logs: the filter the read applies, the entries it returns and
 * the count of everything the filter matches.
 *
 * Every filter field is optional and they combine with AND, which is the
 * query's own rule. The range is stated in full rather than as a preset,
 * because the server's read takes two instants and marks its start inclusive
 * and its end exclusive, so adjacent ranges tile. The count travels beside one
 * page of entries, because the limit and the offset mean the page alone cannot
 * say how much it left behind.
 */
export const telemetryLogQuerySchema = z.object({
    start_time: wireTimestampSchema,
    end_time: wireTimestampSchema,
    source: z.string().nullable().default(null),
    source_names: z.array(z.string()).default([]),
    session_id: z.string().nullable().default(null),
    account_id: z.string().nullable().default(null),
    level: z.string().nullable().default(null),
    min_level: z.string().nullable().default(null),
    component: z.string().nullable().default(null),
    tag: z.string().nullable().default(null),
    message_contains: z.string().nullable().default(null),
    limit: z.int().positive().max(1000).default(100),
    offset: z.int().nonnegative().default(0),
}) satisfies z.ZodType<TelemetryQuery>;

/** `get_telemetry_logs_request`, sent on `telemetry.v1.logs.list`. */
export const logsListRequestSchema = z.object({
    query: telemetryLogQuerySchema,
}) satisfies z.ZodType<GetTelemetryLogsRequest>;

/** One stored entry, exactly as the read answers it. */
export const telemetryLogEntrySchema = z.object({
    id: z.string(),
    timestamp: wireTimestampSchema,
    source: z.string(),
    source_name: text,
    session_id: z.string().nullable().default(null),
    account_id: z.string().nullable().default(null),
    level: text,
    component: text,
    message: text,
    tag: text,
    recorded_at: wireTimestampSchema,
}) satisfies z.ZodType<TelemetryLogEntry>;

/**
 * `get_telemetry_logs_response`: one page and the count of everything the
 * filter matches.
 *
 * `success` defaults to false, so a reply that arrives without it reads as a
 * failure rather than as an installation that holds no line.
 */
export const logsListReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    entries: z.array(telemetryLogEntrySchema).default([]),
    total_count: z.int().nonnegative().default(0),
}) satisfies z.ZodType<GetTelemetryLogsResponse>;

export type LogsListReply = z.infer<typeof logsListReplySchema>;

/**
 * The logs as the browser reads them.
 *
 * The entries travel as the read answers them, newest first, beside the limit
 * and the offset that produced the page and the total the filter matches. The
 * read time is the deployment's, stamped by the BFF, because a browser that
 * stamped its own would date the reading by a clock the deployment never used.
 */
export const logsViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    entries: z.array(telemetryLogEntrySchema).default([]),
    total: z.int().nonnegative().default(0),
    limit: z.int().positive().default(100),
    offset: z.int().nonnegative().default(0),
});

export type LogsView = z.infer<typeof logsViewSchema>;

/**
 * The log histogram: the entries a filter selects, counted per time bucket and
 * level.
 *
 * The query is the one the list takes, and its limit and offset are ignored:
 * the reply states every bucket of the range, so a chart reads the whole filter
 * rather than the page in front of it. The axis travels once, as the start of
 * the first bucket and the width of every bucket, so the columns are read
 * position by position. A bucket with no entry is a zero, not a gap: the store
 * has a figure for every bucket of the range.
 */
export const logsHistogramRequestSchema = z.object({
    query: telemetryLogQuerySchema,
    bucket_seconds: z.int().positive().max(86400),
}) satisfies z.ZodType<GetTelemetryLogsHistogramRequest>;

/** `get_telemetry_logs_histogram_response`, before the BFF dates the read. */
export const logsHistogramReplySchema = z.object({
    success: z.boolean().default(false),
    message: text,
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().positive().default(60),
    bucket_count: z.int().nonnegative().default(0),
    error_count: z.array(z.int().nonnegative()).default([]),
    warn_count: z.array(z.int().nonnegative()).default([]),
    info_count: z.array(z.int().nonnegative()).default([]),
    debug_count: z.array(z.int().nonnegative()).default([]),
    other_count: z.array(z.int().nonnegative()).default([]),
}) satisfies z.ZodType<GetTelemetryLogsHistogramResponse>;

export type LogsHistogramReply = z.infer<typeof logsHistogramReplySchema>;

/**
 * The histogram as the browser reads it.
 *
 * The read time is the deployment's, stamped by the BFF, for the same reason
 * the log list carries it: a browser's own clock would date the reading by a
 * time the deployment never measured.
 */
export const logsHistogramViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().positive(),
    bucket_count: z.int().nonnegative(),
    error_count: z.array(z.int().nonnegative()).default([]),
    warn_count: z.array(z.int().nonnegative()).default([]),
    info_count: z.array(z.int().nonnegative()).default([]),
    debug_count: z.array(z.int().nonnegative()).default([]),
    other_count: z.array(z.int().nonnegative()).default([]),
});

export type LogsHistogramView = z.infer<typeof logsHistogramViewSchema>;
