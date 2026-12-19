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

import { z } from 'zod';
import { siteStateSchema, type SiteState } from '@ores/contracts';
import {
    type Account,
    type AccountAccess,
    accountAccessSchema,
    type AccountContactInformation,
    accountSchema,
    type AccountSignIns,
    accountSignInsSchema,
    type AccountWriteView,
    accountWriteViewSchema,
    type AppVersionPageView,
    appVersionPageViewSchema,
    type AuthEvent,
    authEventSchema,
    type BadgePresentation,
    badgePresentationSchema,
    type BatchPage,
    batchPageSchema,
    type BatchView,
    batchViewSchema,
    type BookLineInput,
    type BookPreview,
    bookPreviewViewSchema,
    type BookRaise,
    bookRaiseViewSchema,
    type BootstrapStatus,
    bootstrapStatusSchema,
    type PortfolioLineInput,
    type BusView,
    busViewSchema,
    type CapacityView,
    capacityViewSchema,
    type ClaimedContactWrite,
    type ClassificationList,
    classificationListSchema,
    type ClassificationRow,
    classificationRowSchema,
    type ConfigurationDetail,
    configurationDetailSchema,
    contactViewSchema,
    type ContactWrite,
    type ContactWriteView,
    contactWriteViewSchema,
    type CreateAdministratorRequest,
    type CutKindChoices,
    cutKindChoicesSchema,
    type CutKindRecord,
    cutKindRecordSchema,
    type CutKindRow,
    cutKindRowSchema,
    type CutKindsPage,
    cutKindsPageSchema,
    type CutKindWrite,
    type CutRecord,
    cutRecordSchema,
    type CutRuns,
    cutRunsSchema,
    type CutsPage,
    cutsPageSchema,
    type CutTake,
    type CutTakeRequest,
    cutTakeRequestSchema,
    cutTakeSchema,
    type DeploymentOverview,
    deploymentOverviewSchema,
    type GridSeriesView,
    gridSeriesViewSchema,
    type GridUsageView,
    gridUsageViewSchema,
    type GridView,
    gridViewSchema,
    type HistoryVersion,
    historyVersionSchema,
    type ImageUploadPolicy,
    imageUploadPolicyViewSchema,
    type ImageUploadView,
    imageUploadViewSchema,
    inboxNotificationPageSchema,
    type InboxNotificationView,
    type InboxPage,
    inboxRequestPageSchema,
    type InboxRequestQueue,
    inboxRequestQueueSchema,
    type InboxRequestStory,
    inboxRequestStorySchema,
    type InboxRequestView,
    inboxRequestViewSchema,
    type InitialAdministrator,
    initialAdministratorSchema,
    type LargestRelationsView,
    largestRelationsViewSchema,
    leiEntitiesResponseSchema,
    type LeiEntityChoice,
    type LoginInfo,
    loginInfoSchema,
    type LoginResult,
    loginResultSchema,
    type LogsHistogramView,
    logsHistogramViewSchema,
    type LogsView,
    logsViewSchema,
    type MarketReadinessView,
    marketReadinessViewSchema,
    type MyParties,
    myPartiesSchema,
    nullableWireTimestampSchema,
    type PartyPage,
    partyPageSchema,
    type PasswordPolicy,
    passwordPolicySchema,
    type PermissionEntry,
    permissionEntrySchema,
    type PermissionPage,
    permissionPageSchema,
    type ProfileWrite,
    type ProvisionPartyRequest,
    type ProvisionPartyResult,
    provisionPartyResultSchema,
    type ProvisionTenantRequest,
    type ProvisionTenantResult,
    provisionTenantResultSchema,
    type RegistrationPolicyView,
    registrationPolicyViewSchema,
    type ReportBookReadinessView,
    reportBookReadinessViewSchema,
    type ReportConfigurationBinding,
    reportConfigurationBindingsSchema,
    type ReportDetail,
    reportDetailSchema,
    type ReportHealthTally,
    reportHealthTallySchema,
    type ReportingLineWrite,
    type ReportingTree,
    reportingTreeSchema,
    type ReportNameChoice,
    reportNameChoicesSchema,
    type ComparisonLevel,
    type ReportRunDetailView,
    type RunComparisonView,
    runComparisonViewSchema,
    type ComparisonSignoffView,
    comparisonSignoffListSchema,
    type ComparisonSignoffRaised,
    comparisonSignoffRaisedSchema,
    reportRunDetailViewSchema,
    type ReportRunErrorView,
    reportRunErrorViewSchema,
    type ReportRunFileInfoView,
    reportRunFileInfoViewSchema,
    type ReportRunFilesView,
    reportRunFilesViewSchema,
    type ReportDevice,
    reportDeviceSchema,
    type ReportRunRowView,
    reportRunRowViewSchema,
    type ReportScheduleOutcome,
    reportScheduleOutcomeSchema,
    type ReportsPage,
    reportsPageSchema,
    type RequestChange,
    requestChangesViewSchema,
    type RequestChecks,
    requestChecksViewSchema,
    type ResultPage,
    resultPageSchema,
    type ResultView,
    resultViewSchema,
    type RetryWorkflowInstanceResult,
    retryWorkflowInstanceResultSchema,
    type RoleHolders,
    roleHoldersSchema,
    type RolePage,
    rolePageSchema,
    type RoleSummary,
    roleSummarySchema,
    type SeedProfileChoice,
    seedProfilesResponseSchema,
    type SensitivityTemplate,
    type SensitivityTemplateChoices,
    sensitivityTemplateChoicesSchema,
    sensitivityTemplateSchema,
    type SeriesRange,
    type ServiceRosterRow,
    serviceRosterViewSchema,
    type ServiceDetails,
    serviceDetailsViewSchema,
    type ServiceSummary,
    serviceCatalogueViewSchema,
    type Session,
    sessionSchema,
    type SessionStatisticsRow,
    sessionStatisticsSchema,
    type SessionView,
    sessionViewSchema,
    type SignupRequest,
    type SignupResult,
    signupResultSchema,
    type StoreBoundResult,
    storeBoundResultSchema,
    type StoreBoundsView,
    storeBoundsViewSchema,
    type StoreBoundWrite,
    type StoreRange,
    type StoreSamplesView,
    storeSamplesViewSchema,
    type TenantDetailResponse,
    tenantDetailResponseSchema,
    type TenantPage,
    tenantPageSchema,
    type TenantSetupRun,
    tenantSetupRunSchema,
    type TenantStatus,
    tenantStatusesResponseSchema,
    type TenantType,
    tenantTypesResponseSchema,
    type Timeline,
    timelineSchema,
    wireMillis,
    type WireTimestamp,
    wireTimestampSchema,
    type WorkflowProgress,
    workflowProgressSchema,
    type WorkunitPage,
    workunitPageSchema,
    type WorkunitView,
    workunitViewSchema,
} from '@ores/wire-protocol/browser';
import { ApiFailure, request, requestFile, type ServedFile } from './transport.js';

/**
 * One page of a read that pages on the server: which rows, and how they are
 * ordered. A record store hands its own page request straight through, so the
 * two shapes are one.
 */
export interface ServerPage {
    readonly offset: number;
    readonly limit: number;
    readonly search: string;
    readonly sort: string;
    readonly descending: boolean;
}

/**
 * The session and account calls.
 *
 * These run after a connection has been chosen and a credential accepted. The
 * browser holds an opaque cookie rather than a token, so it cannot decide
 * locally whether it is signed in and asks instead.
 */

const JSON_HEADERS = { 'Content-Type': 'application/json' } as const;

/** The shape of one row of a list of published sets, as the list answer carries it. */
const publishedShapeSchema = z.object({
    publish_id: z.string().default(''),
    values: z.array(z.number()).default([]),
});

/**
 * Each row with the shape the answer carries for it. The shapes travel beside
 * the rows, so a row with no shape keeps an empty one and draws no plot.
 */
function withShapes<Row extends { readonly publish_id: string }>(
    rows: readonly Row[],
    shapes: readonly z.infer<typeof publishedShapeSchema>[],
): (Row & { readonly shape: readonly number[] })[] {
    const held = new Map(shapes.map((one) => [one.publish_id, one.values]));
    return rows.map((row) => ({ ...row, shape: held.get(row.publish_id) ?? [] }));
}

/**
 * One pillar of a published set.
 *
 * The pillar is the coordinate the datum stands at and the value is the text the
 * publish wrote. `value_kind` says what the value denotes, so a screen that
 * draws a rate and the discount factor it implies knows which of the two it was
 * given.
 */
const publishedCurvePointSchema = z.object({
    pillar: z.string().default(''),
    value: z.string().default(''),
    value_kind: z.string().default(''),
    oresmd_uri: z.string().default(''),
    observation_datetime: wireTimestampSchema,
});

/** The recipe behind a curve: how it was made, and the blueprint that built it. */
const curveDerivationSchema = z.object({
    kind: z.string().default('OBSERVED'),
    config_name: z.string().default(''),
    config_id: z.string().default(''),
});

/**
 * One published set, or the candidate that waits to become one.
 *
 * The state is the record's own: `published`, `superseded`, `withdrawn` or
 * `candidate`. A set read for the list carries its point count and no points; a
 * set read for one curve carries the pillars it holds.
 */
const publishedCurveSetSchema = z.object({
    publish_id: z.string().default(''),
    request_id: z.string().default(''),
    curve: z.string().default(''),
    series_id: z.string().default(''),
    series_uri: z.string().default(''),
    party: z.string().default(''),
    party_id: z.string().default(''),
    as_of: wireTimestampSchema,
    published_by: z.string().default(''),
    published_at: nullableWireTimestampSchema,
    state_code: z.string().default(''),
    derivation: curveDerivationSchema.default({
        kind: 'OBSERVED',
        config_name: '',
        config_id: '',
    }),
    point_count: z.int().nonnegative().default(0),
    withdrawn_by: z.string().default(''),
    withdrawn_at: nullableWireTimestampSchema,
    withdrawn_reason_code: z.string().default(''),
    withdrawal_request_id: z.string().default(''),
    superseded_at: nullableWireTimestampSchema,
    superseded_by_request_id: z.string().default(''),
    superseded_as_of: nullableWireTimestampSchema,
    points: z.array(publishedCurvePointSchema).default([]),
    /**
     * The value of each pillar in the order of the tenors, for the small plot of
     * a line of the list. The wire carries it beside the rows and the client
     * joins it here.
     */
    shape: z.array(z.number()).default([]),
});

const fxForwardCurveSourceSchema = z.object({
    currency: z.string(),
    curve_name: z.string(),
    output_series_id: z.string(),
    publish_id: z.string(),
    as_of: z.string(),
    published_by: z.string(),
    state_code: z.string().default(''),
});

const fxForwardSpotSourceSchema = z.object({
    leg_code: z.string(),
    pair_code: z.string(),
    series_id: z.string(),
    observed_at: z.string(),
    value: z.number(),
});

const fxForwardLadderRowSchema = z.object({
    tenor: z.string(),
    near_date: z.string(),
    value_date: z.string(),
    base_discount: z.number(),
    quote_discount: z.number(),
    forward_rate: z.number(),
    forward_points: z.number(),
    swap_points: z.number(),
});

/**
 * The session party's published forward set of a pair, and where each number came from.
 *
 * The set's spot is spot; a cross's two USD legs are its spots. The set reads as fresh as its
 * oldest spot.
 */
const fxForwardLadderSchema = z
    .object({
        publish_id: z.string(),
        request_id: z.string(),
        pair_code: z.string(),
        as_of: z.string(),
        spot_rate: z.number(),
        spot_date: z.string(),
        spot_days: z.number(),
        pip_factor: z.number(),
        decimal_places: z.number(),
        published_by: z.string(),
        published_at: nullableWireTimestampSchema,
        convention_version: z.number(),
        calendar_codes: z.string(),
        method_code: z.string(),
        requested_by: z.string().default(''),
        approval_state_code: z.string().default(''),
        auto_approval_code: z.string().default(''),
        decided_by: z.string().default(''),
        decision_comment: z.string().default(''),
        base_curve: fxForwardCurveSourceSchema,
        quote_curve: fxForwardCurveSourceSchema,
        spots: z.array(fxForwardSpotSourceSchema),
        rows: z.array(fxForwardLadderRowSchema),
    })
    .transform((set) => ({
        ...set,
        spot: set.spot_rate,
        spot_observed_at:
            [...set.spots].sort((a, b) => wireMillis(a.observed_at) - wireMillis(b.observed_at))[0]
                ?.observed_at ?? set.as_of,
    }));

export type FxForwardCurveSource = z.infer<typeof fxForwardCurveSourceSchema>;
export type FxForwardSpotSource = z.infer<typeof fxForwardSpotSourceSchema>;
export type FxForwardLadderRow = z.infer<typeof fxForwardLadderRowSchema>;
export type FxForwardLadder = z.infer<typeof fxForwardLadderSchema>;

/**
 * One member of a curve family: what it reads, where the build plan places it,
 * and what its last build and publish left. A member the plan cannot place has
 * no level and names what keeps it out.
 */
const curveFamilyMemberSchema = z.object({
    config_id: z.string().default(''),
    name: z.string().default(''),
    curve_family_role: z.string().default(''),
    funding_basis_code: z.string().default(''),
    index_tenor: z.string().default(''),
    discount_config_id: z.string().default(''),
    output_series_id: z.string().default(''),
    level: z.int().nonnegative().nullable().default(null),
    blocked_by: z.string().default(''),
    candidate_as_of: nullableWireTimestampSchema,
    candidate_failure: z.string().default(''),
    published_as_of: nullableWireTimestampSchema,
    published_at: nullableWireTimestampSchema,
});

/** One family of a currency: its basis, its anchor and how many members it holds. */
const curveFamilySchema = z.object({
    funding_basis_code: z.string().default(''),
    anchor_config_id: z.string().default(''),
    anchor_name: z.string().default(''),
    member_count: z.int().nonnegative().default(0),
});

/** A currency's families, their members in plan order, and the edges the plan orders by. */
const currencyCurveFamiliesSchema = z.object({
    currency_code: z.string().default(''),
    currencies: z.array(z.string()).default([]),
    families: z.array(curveFamilySchema).default([]),
    members: z.array(curveFamilyMemberSchema).default([]),
    edges: z.array(z.object({ config_id: z.string(), input_config_id: z.string() })).default([]),
});

export type CurveFamilyMember = z.infer<typeof curveFamilyMemberSchema>;
export type CurveFamily = z.infer<typeof curveFamilySchema>;
export type CurrencyCurveFamilies = z.infer<typeof currencyCurveFamiliesSchema>;

const curveFamilyBuildOutcomeSchema = z.object({
    config_id: z.string(),
    name: z.string(),
    state: z.enum(['solved', 'deferred', 'failed']),
    reason: z.string(),
});

const curveFamilyBuildSchema = z.object({
    outcomes: z.array(curveFamilyBuildOutcomeSchema).default([]),
});

/** How each member of a family build ended, in the plan's order. */
export type CurveFamilyBuild = z.infer<typeof curveFamilyBuildSchema>;

const curveFamilyMemberCheckSchema = z.object({
    outcome: curveFamilyBuildOutcomeSchema,
});

/** Whether a projection would build as a member of a family. */
export type CurveFamilyMemberCheck = z.infer<typeof curveFamilyMemberCheckSchema>;

const curveFamilyMemberAddSchema = z.object({
    config_id: z.string(),
    workflow_instance_id: z.string(),
});

/** The run that adds a member, and the identifier the member will have. */
export type CurveFamilyMemberAdd = z.infer<typeof curveFamilyMemberAddSchema>;

export type PublishedCurvePoint = z.infer<typeof publishedCurvePointSchema>;
export type PublishedCurveSet = z.infer<typeof publishedCurveSetSchema>;

const producedHealthSchema = z.enum(['green', 'amber', 'red', 'none']);
const producedGradeSchema = z.enum(['green', 'amber', 'red']);
const producedKindSchema = z.enum([
    'curve',
    'fx_forward',
    'fx_vol_surface',
    'ir_vol_surface',
    'fx_spot',
]);

/** The series of an object: its address, and the provider that tells apart the series of one address. */
const producedSeriesSchema = z
    .object({ uri: z.string().default(''), provider: z.string().default('') })
    .default({ uri: '', provider: '' });
const producedAssetClassSchema = z.enum(['fx', 'rates']);

/** The data a message of a build is about: a curve or a spot. */
const producedMessageAboutSchema = z
    .object({
        kind: z.string().default(''),
        key: z.string().default(''),
        name: z.string().default(''),
        party_id: z.string().default(''),
    })
    .transform((o) => ({ kind: o.kind, key: o.key, name: o.name, partyId: o.party_id }));

/** One message of the last attempt to build an object that moved no set. */
const producedMessageSchema = z.object({
    severity: z.enum(['error', 'warning']),
    at: z.string().default(''),
    step: z.string().default(''),
    code: z.string().default(''),
    text: z.string().default(''),
    about: producedMessageAboutSchema.optional(),
});

/** One thing a build measures of itself: a value against a limit, with a grade. */
const producedMeasureSchema = z.object({
    code: z.string(),
    value: z.number().default(0),
    limit: z.number().default(0),
    sense: z.string().default(''),
    unit: z.string().default(''),
    grade: producedGradeSchema,
    where: z.array(z.string()).default([]),
    messages: z.array(producedMessageSchema).default([]),
});

/** The name of another produced object, with what a screen needs to open it. */
const producedRefSchema = z
    .object({
        kind: producedKindSchema,
        subject_id: z.string().default(''),
        party_id: z.string().default(''),
        name: z.string().default(''),
        in_use: z.boolean().default(false),
        series: producedSeriesSchema,
    })
    .transform((r) => ({
        kind: r.kind,
        subjectId: r.subject_id,
        partyId: r.party_id,
        name: r.name,
        inUse: r.in_use,
        series: r.series,
    }));

/** One curve, ladder, surface or spot in use, with its health and what it inherits. */
const producedObjectSchema = z
    .object({
        kind: producedKindSchema,
        asset_class: producedAssetClassSchema,
        name: z.string().default(''),
        subject_id: z.string().default(''),
        publish_id: z.string().default(''),
        party_id: z.string().default(''),
        party: z.string().default(''),
        series: producedSeriesSchema,
        as_of: z.string().default(''),
        built_at: z.string().default(''),
        health: producedHealthSchema,
        own_health: producedHealthSchema,
        measures: z.array(producedMeasureSchema).default([]),
        inputs: z.array(producedRefSchema).default([]),
        inherited: z
            .array(
                z.object({
                    source: producedRefSchema,
                    measure: z.string().default(''),
                    grade: producedGradeSchema,
                    chain: z.array(producedRefSchema).default([]),
                }),
            )
            .default([]),
    })
    .transform((o) => ({
        kind: o.kind,
        assetClass: o.asset_class,
        name: o.name,
        subjectId: o.subject_id,
        publishId: o.publish_id,
        partyId: o.party_id,
        party: o.party,
        series: o.series,
        asOf: o.as_of,
        // An object with no set in use was never built, so it states no instant of a build.
        builtAt: o.publish_id === '' ? '' : o.built_at,
        health: o.health,
        ownHealth: o.own_health,
        measures: o.measures,
        inputs: o.inputs,
        inherited: o.inherited,
        // The messages of the last build travel on the measure they grade.
        messages: o.measures.flatMap((measure) => measure.messages),
    }));

/**
 * One input a party is not set up with, and the objects that were never built
 * for the lack of it.
 */
const producedLackSchema = z
    .object({
        kind: z.string().default(''),
        key: z.string().default(''),
        object_kind: z.string().default(''),
        asset_class: z.string().default(''),
        party_id: z.string().default(''),
        party: z.string().default(''),
        objects: z.array(z.string()).default([]),
    })
    .transform((o) => ({
        kind: o.kind,
        key: o.key,
        objectKind: o.object_kind,
        assetClass: o.asset_class,
        partyId: o.party_id,
        party: o.party,
        objects: o.objects,
    }));

/** The kinds of latent object the generator runs. */
export const LATENT_KINDS = [
    'fx_spot',
    'ir_curve',
    'fx_vol_surface',
    'swaption_vol_surface',
    'cap_floor_vol_surface',
    'derived_fx_vol',
    'derived_ir_vol',
] as const;
export type LatentKind = (typeof LATENT_KINDS)[number];

const latentGradeSchema = z.enum(['green', 'amber', 'red']);
export type LatentGrade = z.infer<typeof latentGradeSchema>;

const latentLawSliceSchema = z.object({ theta: z.number(), rho: z.number(), psi: z.number() });

const latentLawSchema = z
    .object({
        underlying: z.string().default(''),
        factors: z
            .array(
                z.object({
                    variance: z.number(),
                    long_run_variance: z.number(),
                    reversion: z.number(),
                    volatility_of_variance: z.number(),
                    correlation: z.number(),
                }),
            )
            .default([]),
        factor_correlation: z.number().default(0),
        skewness: z.number().default(0),
        excess_kurtosis: z.number().default(0),
        expiries: z
            .array(
                z.object({
                    expiry_id: z.string(),
                    years: z.number(),
                    atm_volatility: z.number(),
                    skew: z.number(),
                    curvature: z.number(),
                    expansion_skew: z.number(),
                    expansion_curvature: z.number(),
                    skewness: z.number(),
                    excess_kurtosis: z.number(),
                    matched: latentLawSliceSchema,
                    held: latentLawSliceSchema,
                    held_by: z.array(z.string()).default([]),
                    quoted: latentLawSliceSchema,
                }),
            )
            .default([]),
        settings: z
            .array(
                z.object({
                    name: z.string(),
                    value: z.number(),
                    set_in: z.string(),
                    bound: z.string().default(''),
                    acted: z.boolean().default(false),
                }),
            )
            .default([]),
    })
    .transform((law) => ({
        underlying: law.underlying,
        factors: law.factors.map((f) => ({
            variance: f.variance,
            longRunVariance: f.long_run_variance,
            reversion: f.reversion,
            volatilityOfVariance: f.volatility_of_variance,
            correlation: f.correlation,
        })),
        factorCorrelation: law.factor_correlation,
        skewness: law.skewness,
        excessKurtosis: law.excess_kurtosis,
        expiries: law.expiries.map((e) => ({
            expiryId: e.expiry_id,
            years: e.years,
            atmVolatility: e.atm_volatility,
            skew: e.skew,
            curvature: e.curvature,
            expansionSkew: e.expansion_skew,
            expansionCurvature: e.expansion_curvature,
            skewness: e.skewness,
            excessKurtosis: e.excess_kurtosis,
            matched: e.matched,
            held: e.held,
            heldBy: e.held_by,
            quoted: e.quoted,
        })),
        settings: law.settings.map((s) => ({
            name: s.name,
            value: s.value,
            setIn: s.set_in,
            bound: s.bound,
            acted: s.acted,
        })),
    }));
export type LatentLaw = z.infer<typeof latentLawSchema>;

const latentObjectSchema = z
    .object({
        name: z.string(),
        // A kind this build does not know is listed under its own code.
        kind: z.string(),
        // An object with no sample states the state of its node, which a stop can starve.
        state: z.enum(['running', 'stopped', 'starved', 'failing']),
        // none: the generator holds no sample of the object, so it has no grade.
        health: producedHealthSchema,
        reason: z.string().default(''),
        observed_at: z.string(),
        watched_since: z.string().default(''),
        values: z.array(z.object({ label: z.string(), value: z.number() })).default([]),
        views: z
            .array(
                z.object({
                    name: z.string(),
                    expected: z.number(),
                    delivered: z.number(),
                    stale: z.number(),
                    distance: z.number(),
                    allowed: z.number(),
                    noise: z.number().default(0),
                    wing_widening: z.number().default(0),
                    expiry_widening: z.number().default(0),
                    quote_step: z.number().default(0),
                    missing_probability: z.number().default(0),
                    stale_probability: z.number().default(0),
                    outlier_probability: z.number().default(0),
                    outlier_size: z.number().default(0),
                    bias: z.number().default(0),
                }),
            )
            .default([]),
        checks: z
            .array(
                z.object({
                    code: z.string(),
                    grade: latentGradeSchema,
                    reason: z.string(),
                    where: z.array(z.string()).default([]),
                }),
            )
            .default([]),
        changes: z
            .array(
                z.object({
                    at: z.string(),
                    code: z.string(),
                    grade: latentGradeSchema,
                    reason: z.string(),
                    from: latentGradeSchema.default('green'),
                }),
            )
            .default([]),
        law: latentLawSchema.nullish(),
    })
    .transform((o) => ({
        name: o.name,
        kind: o.kind,
        state: o.state,
        health: o.health,
        reason: o.reason,
        observedAt: o.observed_at,
        watchedSince: o.watched_since,
        values: o.values,
        // Each view states what it did and the noise profile it was set to apply.
        views: o.views.map((view) => ({
            name: view.name,
            expected: view.expected,
            delivered: view.delivered,
            stale: view.stale,
            distance: view.distance,
            allowed: view.allowed,
            profile: {
                noise: view.noise,
                wingWidening: view.wing_widening,
                expiryWidening: view.expiry_widening,
                quoteStep: view.quote_step,
                missingProbability: view.missing_probability,
                staleProbability: view.stale_probability,
                outlierProbability: view.outlier_probability,
                outlierSize: view.outlier_size,
                bias: view.bias,
            },
        })),
        checks: o.checks,
        changes: o.changes,
        law: o.law ?? undefined,
    }));
export type LatentObject = z.infer<typeof latentObjectSchema>;

/** The latent objects of the generator, as it graded them at one instant. */
const latentMarketSchema = z.object({
    asOf: z.string().default(''),
    objects: z.array(latentObjectSchema).default([]),
});
export type LatentMarket = z.infer<typeof latentMarketSchema>;

const latentValueSchema = z.object({ label: z.string(), value: z.number() });

/** One latent object over its last hour, and the last grading where it turned from green. */
const derivedIrCellSchema = z.object({
    expiry: z.string(),
    term: z.string(),
    window: z.number().default(0),
    level: z.number().default(0),
    expiry_factor: z.number().default(0),
    atm: z.number().default(0),
    risk_premium: z.number().default(0),
    implied_atm: z.number().default(0),
    alpha: z.number().default(0),
    rho: z.number().default(0),
    nu: z.number().default(0),
    quotes: z.array(z.object({ strike: z.string(), volatility: z.number() })).default([]),
});

/** How a currency's derived swaption surface was projected, cell by cell. */
const derivedIrProjectionSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    ccy: z.string().default(''),
    as_of: z.string().default(''),
    method_version: z.number().default(0),
    model: z.string().default(''),
    mean_reversion: z.number().default(0),
    expiries: z.array(z.string()).default([]),
    terms: z.array(z.string()).default([]),
    cells: z.array(derivedIrCellSchema).default([]),
    refusals: z.array(z.string()).default([]),
    co_terminals: z
        .array(
            z.object({
                expiry: z.string(),
                term: z.string(),
                first_term: z.string(),
                second_expiry: z.string(),
                second_term: z.string(),
                residual: z.number(),
            }),
        )
        .default([]),
});

export type DerivedIrProjection = z.infer<typeof derivedIrProjectionSchema>;
export type DerivedIrCell = z.infer<typeof derivedIrCellSchema>;

const latentTraceSchema = z.object({
    asOf: z.string().default(''),
    paths: z
        .array(
            z.object({
                label: z.string(),
                points: z.array(z.object({ at: z.string(), value: z.number() })).default([]),
            }),
        )
        .default([]),
    turn: z
        .object({
            last_good_at: z.string(),
            first_bad_at: z.string(),
            last_good: z.array(latentValueSchema).default([]),
            first_bad: z.array(latentValueSchema).default([]),
            failed: z
                .array(
                    z.object({
                        code: z.string(),
                        grade: latentGradeSchema,
                        reason: z.string(),
                        where: z.array(z.string()).default([]),
                    }),
                )
                .default([]),
        })
        .transform((turn) => ({
            lastGoodAt: turn.last_good_at,
            firstBadAt: turn.first_bad_at,
            lastGood: turn.last_good,
            firstBad: turn.first_bad,
            failed: turn.failed,
        }))
        .nullable()
        .default(null),
});
export type LatentTrace = z.infer<typeof latentTraceSchema>;

/** A page of produced objects, with the counts of the whole set the filters select. */
const producedObjectsSchema = z
    .object({
        objects: z.array(producedObjectSchema).default([]),
        total: z.number().default(0),
        health_counts: z
            .array(
                z.object({
                    asset_class: producedAssetClassSchema,
                    kind: producedKindSchema,
                    health: producedHealthSchema,
                    count: z.number().default(0),
                }),
            )
            .default([]),
        measure_counts: z
            .array(
                z.object({
                    code: z.string(),
                    asset_class: producedAssetClassSchema,
                    stated: z.number().default(0),
                    not_green: z.number().default(0),
                }),
            )
            .default([]),
        lacks: z.array(producedLackSchema).default([]),
    })
    .transform((a) => ({
        objects: a.objects,
        total: a.total,
        healthCounts: a.health_counts.map((c) => ({
            assetClass: c.asset_class,
            kind: c.kind,
            health: c.health,
            count: c.count,
        })),
        measureCounts: a.measure_counts.map((c) => ({
            code: c.code,
            assetClass: c.asset_class,
            stated: c.stated,
            notGreen: c.not_green,
        })),
        lacks: a.lacks,
    }));

export type ProducedHealth = z.infer<typeof producedHealthSchema>;
export type ProducedKind = z.infer<typeof producedKindSchema>;
export type ProducedAssetClass = z.infer<typeof producedAssetClassSchema>;
export type ProducedMeasure = z.infer<typeof producedMeasureSchema>;
export type ProducedMessage = z.infer<typeof producedMessageSchema>;
export type ProducedMessageAbout = z.infer<typeof producedMessageAboutSchema>;
export type ProducedRef = z.infer<typeof producedRefSchema>;
export type ProducedLack = z.infer<typeof producedLackSchema>;
export type ProducedObject = z.infer<typeof producedObjectSchema>;
export type ProducedObjects = z.infer<typeof producedObjectsSchema>;

/** One published volatility surface as the list draws it. */
const publishedSurfaceSchema = z.object({
    publish_id: z.string().default(''),
    request_id: z.string().default(''),
    publication_id: z.string().default(''),
    party_id: z.string().default(''),
    party: z.string().default(''),
    blueprint_id: z.string().default(''),
    blueprint_name: z.string().default(''),
    base_currency_code: z.string().default(''),
    quote_currency_code: z.string().default(''),
    smile_model: z.string().default(''),
    output_series_id: z.string().default(''),
    series_uri: z.string().default(''),
    calibration_id: z.string().default(''),
    calibration_version: z.int().nonnegative().default(0),
    converged: z.boolean().default(false),
    max_abs_error: z.number().default(0),
    pillars_beyond_tolerance: z.int().nonnegative().default(0),
    violation_count: z.int().nonnegative().default(0),
    /**
     * The at the money volatility of each expiry, for the small plot of the
     * line. The wire carries it beside the rows and the client joins it here.
     */
    shape: z.array(z.number()).default([]),
    as_of: wireTimestampSchema,
    published_by: z.string().default(''),
    published_at: wireTimestampSchema,
    state_code: z.string().default(''),
    superseded_at: nullableWireTimestampSchema,
    superseded_by_request_id: z.string().default(''),
    superseded_as_of: nullableWireTimestampSchema,
});

export type PublishedSurface = z.infer<typeof publishedSurfaceSchema>;

/** One cell of a published surface: its expiry, its strike and its volatility. */
const publishedSurfacePointSchema = z.object({
    expiry: z.string().default(''),
    strike: z.string().default(''),
    volatility: z.number().default(0),
});

export type PublishedSurfacePoint = z.infer<typeof publishedSurfacePointSchema>;

/** The state of the publish record a surface was read from. */
const publishedSurfaceStateSchema = z.object({
    publish_id: z.string().default(''),
    state_code: z.string().default(''),
    ended_at: nullableWireTimestampSchema,
    ended_by: z.string().default(''),
});

/** The expiries, the strikes and the points of one published surface. */
const publishedSurfaceGridOfSchema = z.object({
    expiries: z.array(z.string()).default([]),
    strikes: z.array(z.string()).default([]),
    points: z.array(publishedSurfacePointSchema).default([]),
});

/** One surface read exactly as it was published, with the grid it was fitted on. */
const publishedSurfaceGridSchema = z.object({
    blueprint_name: z.string().default(''),
    model: z.string().default(''),
    strike_convention: z.string().default(''),
    delta_type: z.string().default(''),
    stale: z.boolean().default(false),
    publish_request_id: z.string().default(''),
    as_of: wireTimestampSchema,
    series_id: z.string().default(''),
    published_at: nullableWireTimestampSchema,
    published_by: z.string().default(''),
    superseded_at: nullableWireTimestampSchema,
    state: publishedSurfaceStateSchema.optional().default({
        publish_id: '',
        state_code: '',
        ended_at: null,
        ended_by: '',
    }),
    grid: publishedSurfaceGridOfSchema.optional().default({
        expiries: [],
        strikes: [],
        points: [],
    }),
});

export type PublishedSurfaceGrid = z.infer<typeof publishedSurfaceGridSchema>;

/** One row of a party's published interest rate surfaces. */
const publishedIrSurfaceSchema = z.object({
    publish_id: z.string().default(''),
    request_id: z.string().default(''),
    publication_id: z.string().default(''),
    party_id: z.string().default(''),
    party: z.string().default(''),
    blueprint_id: z.string().default(''),
    blueprint_name: z.string().default(''),
    currency_code: z.string().default(''),
    volatility_type: z.string().default(''),
    smile_model: z.string().default(''),
    output_series_id: z.string().default(''),
    series_uri: z.string().default(''),
    calibration_id: z.string().default(''),
    calibration_version: z.int().nonnegative().default(0),
    max_cell_error: z.number().default(0),
    cells_beyond_tolerance: z.int().nonnegative().default(0),
    violation_count: z.int().nonnegative().default(0),
    /**
     * The at the money volatility of each expiry, for the small plot of the
     * line. The wire carries it beside the rows and the client joins it here.
     */
    shape: z.array(z.number()).default([]),
    missing_cell_count: z.int().nonnegative().default(0),
    as_of: wireTimestampSchema,
    published_by: z.string().default(''),
    published_at: wireTimestampSchema,
    state_code: z.string().default(''),
    superseded_at: nullableWireTimestampSchema,
    superseded_by_request_id: z.string().default(''),
});

export type PublishedIrSurface = z.infer<typeof publishedIrSurfaceSchema>;

/**
 * One cell of a published interest rate surface.
 *
 * A cell is a fitted point, not a quote: the calibration fits a level at the money
 * and a slope through the five levels a cell quotes, and states the fit at each.
 */
const publishedIrSurfacePointSchema = z.object({
    expiry: z.string().default(''),
    term: z.string().default(''),
    strike_level: z.string().default(''),
    volatility: z.number().default(0),
});

export type PublishedIrSurfacePoint = z.infer<typeof publishedIrSurfacePointSchema>;

/** The three ladders and the points of one published interest rate surface. */
const publishedIrSurfaceGridSchema = z.object({
    blueprint_name: z.string().default(''),
    model: z.string().default(''),
    publish_request_id: z.string().default(''),
    as_of: wireTimestampSchema,
    series_id: z.string().default(''),
    published_at: nullableWireTimestampSchema,
    published_by: z.string().default(''),
    superseded_at: nullableWireTimestampSchema,
    expiries: z.array(z.string()).default([]),
    terms: z.array(z.string()).default([]),
    strike_levels: z.array(z.string()).default([]),
    points: z.array(publishedIrSurfacePointSchema).default([]),
});

export type PublishedIrSurfaceGrid = z.infer<typeof publishedIrSurfaceGridSchema>;

/** One act of publishing: the row a firing wrote, which names the sets it moved. */
const publicationActSchema = z.object({
    id: z.string(),
    partyId: z.string(),
    publishedBy: z.string(),
    publishedAt: z.string(),
    asOf: z.string(),
    originCode: z.string(),
});

export type PublicationAct = z.infer<typeof publicationActSchema>;

/**
 * One reason a decider may park a request with, as the lookup holds it.
 */
const holdReasonSchema = z.object({
    code: z.string(),
    name: z.string(),
    description: z.string(),
});

const holdReasonsSchema = z.object({
    holdReasons: z.array(holdReasonSchema),
    /** Which kinds of request allow a hold, by kind code. */
    allowsHoldByKind: z.record(z.string(), z.boolean()).default({}),
});

export type HoldReason = z.infer<typeof holdReasonSchema>;

const oreDocumentSchema = z.object({
    success: z.boolean(),
    message: z.string(),
    count: z.int(),
    files: z.array(z.object({ name: z.string(), content: z.string() })),
});
export type OreDocumentResult = z.infer<typeof oreDocumentSchema>;

const orePreviewSchema = z.object({
    success: z.boolean(),
    message: z.string(),
    root_element: z.string(),
    in_file: z.int(),
    held: z.int(),
    changed: z.int(),
    added: z.int(),
    removed: z.int(),
    rows: z.array(
        z.object({ iso_code: z.string(), name: z.string(), change: z.string(), what: z.string() }),
    ),
    issues: z.array(z.object({ kind: z.string(), subject: z.string(), detail: z.string() })),
});
export type OrePreview = z.infer<typeof orePreviewSchema>;

const oreImportResultSchema = z.object({
    success: z.boolean(),
    message: z.string(),
    added: z.int(),
    changed: z.int(),
    deleted: z.int(),
    kept: z.int(),
    errors: z.array(z.object({ iso_code: z.string(), message: z.string() })),
});
export type OreImportResult = z.infer<typeof oreImportResultSchema>;

export interface Credentials {
    readonly username: string;
    readonly password: string;
}

/**
 * The range presets the operations screens offer, which the BFF turns into a
 * window on the deployment's clock.
 */
export type BusRange = '15m' | '1h' | '6h';
export type { SeriesRange };

/**
 * The range presets the logs screen offers, which the BFF turns into a window
 * on the deployment's clock.
 */
export type LogsRange = '15m' | '1h' | '6h' | '24h';

/**
 * The period presets the audit screen offers, which the BFF turns into a
 * window on the deployment's clock. `all` names no window at all.
 */
export type AuditPeriod = 'hour' | 'day' | 'week' | 'all';

/**
 * The filters the logs screen sends, already applied.
 *
 * An empty level or source means the filter is not applied rather than a value
 * to match, because the read's fields are optional and combine with AND. The
 * component, tag and message are the text the person searched for. The services
 * are the source names the person picked, and an empty list is every service.
 *
 * The start and end are the window a click on the chart drilled into. They are
 * absent while the read covers the range preset.
 */
export interface LogsQuery {
    readonly range: LogsRange;
    readonly level: string;
    readonly source: string;
    readonly services: readonly string[];
    readonly component: string;
    readonly tag: string;
    readonly message: string;
    readonly start?: string;
    readonly end?: string;
    readonly offset: number;
    readonly limit: number;
}

/** The filter the histogram reads, which states no page. */
export interface LogsHistogramQuery {
    readonly range: LogsRange;
    readonly level: string;
    readonly source: string;
    readonly services: readonly string[];
    readonly component: string;
    readonly tag: string;
    readonly message: string;
}

/** One node of the synthetic feed graph, with the state the service derives for it. */
export const feedGraphNodeSchema = z.object({
    name: z.string(),
    kind: z.string(),
    provider_code: z.string().default(''),
    feed_config_id: z.string().default(''),
    state: z.string(),
    reason: z.string().default(''),
    cause: z.string().default(''),
});
export type FeedGraphNode = z.infer<typeof feedGraphNodeSchema>;

/** The synthetic feed graph, or the part of it around one node. */
export const feedGraphSchema = z.object({
    nodes: z.array(feedGraphNodeSchema).default([]),
    edges: z.array(z.object({ node: z.string(), input: z.string(), role: z.string() })).default([]),
    /** The node the read is centred on; empty for the whole graph or when none was found. */
    node: z.string().default(''),
});
export type FeedGraph = z.infer<typeof feedGraphSchema>;

/** Which page of a person's permissions is asked for. An empty area is the first they hold. */
export interface PermissionPageQuery {
    readonly area: string;
    readonly search: string;
    readonly offset: number;
    readonly limit: number;
}

/** Which page of the roles is asked for. */
export interface RolesPageQuery {
    readonly roleId?: string;
    readonly search: string;
    readonly area: string;
    readonly includeService: boolean;
    readonly offset: number;
    readonly limit: number;
}

/** Which page of a role's permissions the editor asks for. */
export interface RolePermissionPageQuery extends PermissionPageQuery {
    readonly includeUnheld: boolean;
}

function permissionParams(query: PermissionPageQuery): string {
    return new URLSearchParams({
        area: query.area,
        search: query.search,
        offset: String(query.offset),
        limit: String(query.limit),
    }).toString();
}

/** A page's offset and limit as a query string. */
function pageQuery(page: { readonly offset: number; readonly limit: number }): string {
    return new URLSearchParams({
        offset: String(page.offset),
        limit: String(page.limit),
    }).toString();
}

/** A reference data resource as the BFF describes it. */
const recordResourceViewSchema = z.object({
    key: z.string(),
    entityType: z.string(),
    keyFields: z.array(z.string()),
    versioned: z.boolean(),
    writable: z.boolean(),
    search: z.boolean(),
    sortable: z.array(z.string()),
    /** Where the services announce changes to this resource: the component and the events collection. */
    events: z.object({ component: z.string(), entity: z.string() }),
    writePermission: z.string(),
    deletePermission: z.string(),
});

export type RecordResourceView = z.infer<typeof recordResourceViewSchema>;

/** A synthetic resource as the BFF describes it to this session. */
const syntheticResourceViewSchema = z.object({
    key: z.string(),
    entityType: z.string(),
    keyField: z.string(),
    writable: z.boolean(),
    readOnlyBecause: z.string().nullable(),
    search: z.boolean(),
    sortable: z.array(z.string()),
    readPermission: z.string(),
    writePermission: z.string(),
    deletePermission: z.string(),
});

export type SyntheticResourceView = z.infer<typeof syntheticResourceViewSchema>;

/** A reference data row, in the server's own field names, with its version. */
const recordRowSchema = z.looseObject({ version: z.int().nonnegative() });

export type RecordRow = z.infer<typeof recordRowSchema>;

const codeImages = z.record(z.string(), z.string());

const imageMapSchema = z.object({
    currencies: codeImages,
    countries: codeImages,
    calendars: codeImages,
    businessCentres: codeImages,
    noFlag: z.string().nullable(),
});

export type ImageMap = z.infer<typeof imageMapSchema>;

const imageSummarySchema = z.object({
    imageId: z.string(),
    code: z.string(),
    description: z.string(),
});

export type ImageSummary = z.infer<typeof imageSummarySchema>;

const calendarDaySchema = z.object({
    date: z.string(),
    businessDay: z.boolean(),
    source: z.string(),
});

export type CalendarDay = z.infer<typeof calendarDaySchema>;

/** The amend reasons that can apply to a person's record, in the order they are offered. */
const PEOPLE_REASON_CODES = [
    'system.update',
    'common.rectification',
    'common.non_material_update',
    'common.regulatory',
    'common.other',
] as const;

const feedFolderSchema = z.object({
    id: z.string(),
    parent_id: z.string(),
    name: z.string(),
    kind: z.string(),
    provider_code: z.string(),
    fx_feeds: z.number(),
    ir_feeds: z.number(),
    has_children: z.boolean(),
});

/** A folder of the feed hierarchy, with how many feeds of each kind it holds. */
export type FeedFolder = z.infer<typeof feedFolderSchema>;

/** The states the market chain has. A state the screen does not know is a reply it does not read. */
const marketStateSchema = z.enum(['calm', 'active']);

/** One reading of the shared heat, as the service took it. */
const heatSampleSchema = z.object({
    at: z.string(),
    heat: z.number(),
    /** The ticks a second every law asked for then: the market's λ(t). */
    intensity: z.number().default(0),
});

/** The market-wide arrival factor in force: what a screen shows and a switch forces. */
const marketRegimeSchema = z.object({
    state: marketStateSchema,
    multiplier: z.number(),
    pinned: z.boolean(),
    /** The endogenous half: the heat now, the two numbers that move it, and its readings. */
    heat: z.number(),
    jump: z.number(),
    decay: z.number(),
    samples: z.array(heatSampleSchema),
    /** How fast market time runs now: the multiplier plus the heat's share. */
    pace: z.number().default(1),
    /** The market's operational time since the run started. */
    tau: z.number().default(0),
    /** The summed mean rate of the running feeds, which the heat is shared over. */
    populationRate: z.number().default(0),
    /** Jump over decay; the heat settles while it is below one. */
    loopGain: z.number().default(0),
    runSeed: z.number().default(0),
    /** The simulated seconds one unit of market time spans: how fast the simulated world runs. */
    speed: z.number().default(0),
    /** How often a calm market turns active, a second. */
    wakeRate: z.number().default(0),
    /** How often an active market turns calm, a second. */
    calmRate: z.number().default(0),
    /** How far activity tilts a price's shape toward its tails; zero is off. */
    tailLoading: z.number().default(0),
    /** The pace of an active market; the calm pace follows from it so the mean is one. */
    activeMultiplier: z.number().default(0),
});

export type MarketRegime = z.infer<typeof marketRegimeSchema>;

/** The numbers a system session sets on the market. */
export interface MarketSettings {
    readonly wakeRate: number;
    readonly calmRate: number;
    readonly jump: number;
    readonly decay: number;
    readonly speed: number;
    readonly tailLoading: number;
}

/**
 * One decision of the scheduler's loop: a tick, a regime turn, a pin, a change of feeds or
 * a change of the market's settings.
 */
const traceEventSchema = z.object({
    kind: z.enum(['tick', 'transition', 'pin', 'unpin', 'add', 'remove', 'configure']),
    sourceName: z.string(),
    at: z.string(),
    tau: z.number(),
    operationalGap: z.number(),
    wallGap: z.number(),
    compensatedGap: z.number(),
    heat: z.number(),
    multiplier: z.number(),
    pace: z.number(),
    state: marketStateSchema,
});

/** One running feed and the state of its arrival law now. */
const traceFeedSchema = z.object({
    sourceName: z.string(),
    mode: z.string(),
    rate: z.number(),
    sensitivity: z.number(),
    effectiveRate: z.number(),
    phase: z.number(),
    excess: z.number(),
    /** For a Hawkes law: its branching ratio and its decay; zero for the other laws. */
    branchingRatio: z.number().default(0),
    decay: z.number().default(0),
});

/** The scheduler's recent decisions, its own numbers, and every running feed's law. */
const marketTraceSchema = z.object({
    runSeed: z.number(),
    ticksPerSecond: z.number(),
    heapSize: z.number(),
    latenessSeconds: z.number(),
    maxLatenessSeconds: z.number(),
    series: z.number(),
    events: z.array(traceEventSchema),
    feeds: z.array(traceFeedSchema).default([]),
});

export type MarketTrace = z.infer<typeof marketTraceSchema>;

/** The ticks of the last stretch of the run, slot by slot and asset class by asset class. */
const marketHistorySchema = z.object({
    slotSeconds: z.number(),
    groups: z.array(z.string()),
    bins: z.array(
        z.object({
            at: z.string(),
            counts: z.array(z.number()),
            pace: z.number(),
            activeShare: z.number(),
        }),
    ),
});

export type MarketHistory = z.infer<typeof marketHistorySchema>;
export type HistoryResolution = 'second' | 'tenth';
export type TraceEvent = z.infer<typeof traceEventSchema>;
export type TraceFeed = z.infer<typeof traceFeedSchema>;
export type MarketState = z.infer<typeof marketStateSchema>;

/** What the market switch may force: a state, or control handed back to the chain. */
export const REGIME_MODES = ['auto', 'calm', 'active'] as const;
export type RegimeMode = (typeof REGIME_MODES)[number];

/** One row of the raster: a feed, whether it runs, and when its ticks arrived. */
const feedRasterSchema = z.object({
    seconds: z.number(),
    feeds: z.array(
        z.object({
            /** The feed's id and kind, so a screen can open the feed's own page. */
            id: z.string().default(''),
            kind: z.string().default(''),
            /** The process the feed's prices come from, by its code. */
            engine: z.string().default(''),
            sourceName: z.string(),
            label: z.string(),
            assetClass: z.string(),
            running: z.boolean(),
            ticks: z.array(z.string()),
            /** The rate the feed's own configuration asks for, in ticks a second. */
            expectedPerSecond: z.number(),
        }),
    ),
});

export type FeedRaster = z.infer<typeof feedRasterSchema>;

const folderFeedSchema = z.object({
    id: z.string(),
    kind: z.string(),
    label: z.string(),
    source_name: z.string(),
    oresmd_uri: z.string(),
    folder_id: z.string(),
    enabled: z.boolean(),
    provider_code: z.string(),
    asset_class_code: z.string(),
    underlying: z.string(),
    engine: z.string(),
    ticks_per_hour: z.number(),
    auto_start: z.boolean(),
    running: z.boolean(),
});

/** A feed as the feed table lists it: what names it, what it prices and how often it ticks. */
export type FolderFeed = z.infer<typeof folderFeedSchema>;

/**
 * Where a feed's starting value came from: the fixing the run took, or the level
 * it kept. The service reads it when it builds the generator, so it names this
 * run's value and not the one a later run would take.
 */
export const feedStartSchema = z.object({
    from_fixing: z.boolean(),
    item: z.string(),
    provider_code: z.string(),
    vendor_id: z.string(),
    value: z.string(),
    inverted: z.boolean(),
    fixing_date: z.string().nullish(),
    received_at: z.string().nullish(),
    window_days: z.int(),
    used: z.int(),
    hourly_spread: z.number().nullish(),
    note: z.string(),
    age_days: z.int().nullish(),
    daily_spread: z.number().nullish(),
    annual_drift: z.number().nullish(),
    min_return: z.number().nullish(),
    max_return: z.number().nullish(),
    jumps: z.int().nullish(),
    dispersion: z
        .array(z.object({ provider_code: z.string(), item: z.string(), basis_points: z.number() }))
        .default([]),
    variance: z
        .object({
            model: z.string(),
            calibration_id: z.string().default(''),
            calibration_version: z.int().default(0),
            fitted: z.boolean(),
            alpha: z.number(),
            gamma: z.number(),
            beta: z.number(),
            persistence: z.number(),
            initial_ratio: z.number(),
            long_run_persistence: z.number().nullish(),
            long_run_reaction: z.number().nullish(),
            initial_level_ratio: z.number().nullish(),
            returns: z.int(),
            note: z.string(),
        })
        .nullish(),
});

export type FeedStart = z.infer<typeof feedStartSchema>;

/** One candidate a feed read when it resolved, and what became of it. */
const calibrationCandidateSchema = z.object({
    item: z.string(),
    provider_code: z.string(),
    inverted: z.boolean(),
    rank: z.int(),
    state: z.enum(['chosen', 'skipped', 'not_reached']),
    reason: z.string(),
});

export type CalibrationCandidate = z.infer<typeof calibrationCandidateSchema>;

/** What a calibration run made of a feed's daily variance: its input and its fit. */
const varianceCalibrationSchema = z.object({
    input_id: z.string().default(''),
    calibration_id: z.string().default(''),
    method: z.string().default(''),
    state: z.string().default(''),
    state_reason: z.string().default(''),
    item: z.string().default(''),
    provider_code: z.string().default(''),
    inverted: z.boolean().default(false),
    window_days: z.int().default(0),
    window_end: z.string().default(''),
    point_count: z.int().default(0),
    used_count: z.int().default(0),
    alpha: z.number().nullish(),
    gamma: z.number().nullish(),
    beta: z.number().nullish(),
    persistence: z.number().nullish(),
    long_run_persistence: z.number().nullish(),
    long_run_reaction: z.number().nullish(),
    starting_variance_ratio: z.number().nullish(),
    starts: z.int().default(0),
    starts_agreed: z.boolean().default(false),
});

export type VarianceCalibration = z.infer<typeof varianceCalibrationSchema>;

/** How one feed of a class resolves under the policy, and what it states against it. */
const calibratedFeedSchema = z.object({
    config_id: z.string(),
    source_name: z.string(),
    base_currency_code: z.string(),
    quote_currency_code: z.string(),
    explicit_items: z.boolean(),
    window_days_override: z.int().nullish(),
    refused: z.boolean(),
    start: feedStartSchema,
    candidates: z.array(calibrationCandidateSchema).default([]),
    running: z.boolean().default(false),
    /** What an applied calibration did; empty on a read that writes nothing. */
    outcome: z.enum(['', 'updated', 'unchanged', 'kept', 'refused', 'failed']).default(''),
    outcome_message: z.string().default(''),
    variance: varianceCalibrationSchema.nullish(),
    current_variance: varianceCalibrationSchema.nullish(),
});

export type CalibratedFeed = z.infer<typeof calibratedFeedSchema>;

/** One currency's IR curve: its source, its config, its latent curve and the gap that stops it. */
const irCurveCoverageRowSchema = z.object({
    currency_code: z.string(),
    config_id: z.string(),
    source_name: z.string(),
    provider_code: z.string(),
    bootstrap_config_id: z.string(),
    bootstrap_config_name: z.string(),
    latent_health: z.string().default(''),
    latent_observed_at: z.string().default(''),
    gap: z.string(),
    gap_reason: z.string(),
    curves: z
        .array(
            z.object({
                bootstrap_config_id: z.string(),
                name: z.string(),
                role: z.string(),
                index_tenor: z.string(),
                discount_curve_name: z.string(),
            }),
        )
        .default([]),
});

export type IrCurveCoverageRow = z.infer<typeof irCurveCoverageRowSchema>;

/** A class's calibration: the policy, or the defaults, and every feed's resolution. */
const calibrationSchema = z.object({
    assetClass: z.string(),
    policy: z.object({
        from_policy_row: z.boolean(),
        window_days: z.int(),
        variance_window_days: z.int().default(0),
        variance_approval_mode: z.string().default('manual'),
        variance_min_returns: z.int().default(0),
        variance_require_starts_agree: z.boolean().default(false),
        variance_min_persistence: z.number().default(0),
        variance_max_persistence: z.number().default(0),
        variance_min_reaction: z.number().default(0),
        allow_inverse: z.boolean(),
        fallback_code: z.string(),
        provider_order: z.array(z.string()),
        version: z.int().nullable(),
    }),
    policyWritable: z.boolean(),
    feeds: z.array(calibratedFeedSchema),
    coverage: z.object({
        total: z.int(),
        fromFixing: z.int(),
        keptFixed: z.int(),
        refused: z.int(),
        overridden: z.int(),
    }),
    /** The class's IR curves; the BFF states them only for interest_rates. */
    ir_curves: z.array(irCurveCoverageRowSchema).default([]),
});

export type Calibration = z.infer<typeof calibrationSchema>;

/** The policy a person states for a class. */
export interface CalibrationPolicyInput {
    readonly version: number | null;
    readonly windowDays: number;
    readonly allowInverse: boolean;
    readonly fallbackCode: 'keep_fixed' | 'refuse';
    readonly providerOrder: readonly string[];
}

/**
 * One feed as its page reads it: the record, with the provider of the collection
 * it sits under, whether its generator runs and where the run started. The feed's
 * own record names no provider, no run and no start.
 */
/** One simulated source the synthetic service serves, and what it runs and holds. */
export const simulatedSourceSchema = z.object({
    source_name: z.string(),
    provider_code: z.string(),
    stopped: z.boolean().default(false),
    served_feeds: z.int().default(0),
    held_surfaces: z.int().default(0),
    surfaces_only_held_here: z.int().default(0),
});

export type SimulatedSource = z.infer<typeof simulatedSourceSchema>;

export const feedRecordSchema = z.looseObject({
    version: z.int().nonnegative(),
    provider_code: z.string(),
    running: z.boolean(),
    start: feedStartSchema.nullish(),
});

export type FeedRecord = z.infer<typeof feedRecordSchema>;

/**
 * One value a provider publishes, in the vendor's own notation: an id scheme,
 * an external id and a field.
 */
const vendorIdSchema = z.object({
    id_scheme: z.string().default(''),
    external_id: z.string().default(''),
    field: z.string().default(''),
});

/**
 * The state of one adapter of the market data service. The state is announced,
 * ready, serving, stale or rejected, and the counts say how the universe and
 * the last demand compared.
 */
const adapterStatusSchema = z.object({
    adapter_id: z.string(),
    provider_code: z.string(),
    state: z.string(),
    last_heartbeat_at: z.string(),
    heartbeat_counter: z.number(),
    served_count: z.number(),
    unknown_count: z.number(),
    demanded_count: z.number(),
    routes_seen: z.number(),
    ticks_last_minute: z.number(),
    last_tick_age_ms: z.number(),
    /** The cadence the feed's service states, such as `end_of_day`. */
    service: z.string().default(''),
    /**
     * Why the feed is or is not delivering, in the vocabulary the notices use:
     * `terms_not_accepted`, `ids_refused`, `quiet_source` or `delivering`.
     */
    cause: z.string().default(''),
    accepted: z.array(vendorIdSchema).default([]),
    rejected: z.array(z.object({ id: vendorIdSchema, reason: z.string().default('') })).default([]),
    /** The session environment the source's feed runs in, such as simulated. */
    kind: z.string().default(''),
});

export type AdapterStatus = z.infer<typeof adapterStatusSchema>;

/**
 * A subscription: one party's entitlement to one provider's feeds, with the
 * three rights the vendor licences name.
 */
const subscriptionRowSchema = z.object({
    version: z.number(),
    id: z.string(),
    party_id: z.string(),
    provider_code: z.string(),
    display: z.boolean().default(false),
    non_display: z.boolean().default(false),
    derived: z.boolean().default(false),
    modified_by: z.string().default(''),
    performed_by: z.string().default(''),
    change_reason_code: z.string().default(''),
    change_commentary: z.string().default(''),
    recorded_at: z.string().default(''),
});

export type SubscriptionRow = z.infer<typeof subscriptionRowSchema>;

/**
 * A route: the one feed that serves a party for a publisher. The feed is named
 * by its id, and its name and service come from the catalogue.
 */
const routeRowSchema = z.object({
    version: z.number(),
    id: z.string(),
    party_id: z.string(),
    publisher_code: z.string(),
    feed_id: z.string(),
    modified_by: z.string().default(''),
    performed_by: z.string().default(''),
    change_reason_code: z.string().default(''),
    change_commentary: z.string().default(''),
    recorded_at: z.string().default(''),
});

export type RouteRow = z.infer<typeof routeRowSchema>;

/** One feed of the catalogue: one publisher's data, on one service, through one session. */
const feedRowSchema = z.object({
    id: z.string(),
    name: z.string(),
    publisher_code: z.string(),
    session_code: z.string().default(''),
    service: z.string().default(''),
    provider_key: z.string().default(''),
    is_default: z.boolean().default(false),
    description: z.string().default(''),
});

/** The providers and the feeds a subscription and a route choose from. */
const marketDataCatalogueSchema = z.object({
    providers: z.array(
        z.object({
            code: z.string(),
            name: z.string().default(''),
            kind: z.string().default(''),
            description: z.string().default(''),
            display_order: z.number().default(0),
        }),
    ),
    feeds: z.array(feedRowSchema),
});

export type MarketDataCatalogue = z.infer<typeof marketDataCatalogueSchema>;

const officialSeriesSchema = z.object({
    id: z.string(),
    oresmd_uri: z.string(),
    base: z.string(),
    quote: z.string(),
});

const officialProviderSchema = z.object({
    code: z.string(),
    version: z.number(),
    name: z.string(),
    description: z.string(),
    terms_url: z.string(),
    terms_credit: z.string(),
    allows_storage: z.boolean(),
    terms_accepted: z.boolean(),
    terms_accepted_by: z.string(),
    terms_accepted_at: z.string().nullable(),
    feeds: z.array(feedRowSchema),
    series: z.array(officialSeriesSchema),
});

const officialRatesSchema = z.object({ providers: z.array(officialProviderSchema) });

/** An official provider: a publisher of daily rates read through the official rates adapter. */
export type OfficialProvider = z.infer<typeof officialProviderSchema>;
export type OfficialSeries = z.infer<typeof officialSeriesSchema>;

const officialFixingsSchema = z.object({
    fixings: z.record(z.string(), z.array(z.object({ date: z.string(), value: z.string() }))),
});

/** The fixings of each series asked for, oldest first. */
export type OfficialFixings = z.infer<typeof officialFixingsSchema>['fixings'];

/** One provider of the catalogue, as a selector names it. */
export type MarketDataProvider = MarketDataCatalogue['providers'][number];

/** One feed of the catalogue, as a route names it. */
export type MarketDataFeed = MarketDataCatalogue['feeds'][number];

/** What narrows the feeds a screen lists; every part is optional. */
export interface FeedFilter {
    /** A folder, with the folders under it. */
    readonly folder?: string;
    readonly provider?: string;
    readonly assetClass?: string;
    /** A feed kind, as the feed list names it: fx_spot, ir_curve, fx_vol_surface or fx_vol_view. */
    readonly kind?: string;
    readonly state?: 'all' | 'started' | 'stopped';
    /** Only the feeds that are enabled, start on their own, and are not running. */
    readonly shouldRun?: boolean;
    readonly search?: string;
}

/** The feeds to start or stop: those picked one by one, or the filter's less those left out. */
export interface FeedSelection extends FeedFilter {
    readonly feedIds?: readonly string[];
    readonly excludedIds?: readonly string[];
}

function filterQuery(filter: FeedFilter): URLSearchParams {
    const query = new URLSearchParams();
    const entries: readonly (readonly [string, string | undefined])[] = [
        ['folder', filter.folder],
        ['provider', filter.provider],
        ['assetClass', filter.assetClass],
        ['kind', filter.kind],
        ['state', filter.state],
        ['search', filter.search],
    ];
    for (const [key, value] of entries) {
        if (value !== undefined && value !== '') {
            query.set(key, value);
        }
    }
    if (filter.shouldRun === true) {
        query.set('shouldRun', 'true');
    }
    return query;
}

function selectionBody(selection: FeedSelection): Record<string, unknown> {
    return {
        folder: selection.folder ?? '',
        provider: selection.provider ?? '',
        assetClass: selection.assetClass ?? '',
        kind: selection.kind ?? '',
        state: selection.state ?? '',
        shouldRun: selection.shouldRun ?? false,
        search: selection.search ?? '',
        feedIds: selection.feedIds ?? [],
        excludedIds: selection.excludedIds ?? [],
    };
}

/** The definition fields the edit form offers, and so the only ones a save may change. */
export interface ReportEdit {
    readonly description: string;
    readonly report_type: string;
    readonly concurrency_policy: string;
    readonly schedule_expression: string;
    readonly is_official: boolean;
    readonly regulatory_book_type?: string | null;
    readonly pre_processing: string;
    readonly prepared_input_key: string;
    readonly post_processing: string;
    readonly skipped_families: string;
}

/**
 * What an address for a report definition opens.
 *
 * An address names one definition by its id, or by the name an older link
 * saved. A name that several definitions carry does not open a record: it opens
 * the choice between them, which is a page rather than a failure.
 */
export type ReportOpen =
    | { readonly kind: 'record'; readonly detail: ReportDetail }
    | {
          readonly kind: 'choice';
          readonly name: string;
          readonly choices: readonly ReportNameChoice[];
      };

/** The levels a result can be read at. */
export type ResultLevel = 'trade' | 'book' | 'counterparty';

/** One figure in the currency it is stated in. */
export interface Money {
    readonly currency: string;
    readonly total: string;
}

/** One trade's result, as the engine wrote it. */
export interface RunResultRow {
    readonly trade_id: string;
    readonly trade_type: string;
    readonly npv: string;
    readonly npv_currency: string;
    readonly npv_base: string;
    readonly notional: string;
    readonly notional_currency: string;
    readonly counterparty: string;
    readonly counterparty_name: string;
    readonly book_id: string;
    readonly book_name: string;
}

/** One book's or counterparty's share of a run. */
export interface AggregateRow {
    readonly key: string;
    readonly name: string;
    readonly trades: number;
    readonly totals: readonly Money[];
    readonly notional: readonly Money[];
    readonly group: string;
    readonly is_group: boolean;
    readonly previous: readonly Money[];
    readonly change: readonly Money[];
    readonly change_pct: readonly Money[];
    readonly is_removed: boolean;
    readonly depth: number;
}

/** The run a comparison is against. */
export interface BaselineSummary {
    readonly id: string;
    readonly totals: readonly Money[];
    readonly change: readonly Money[];
    readonly change_pct: readonly Money[];
}

/** A run's results, as the server answered them. */
export interface RunResults {
    readonly level: ResultLevel;
    readonly rows: readonly unknown[];
    readonly totals: readonly Money[];
    readonly tradeCount: number;
    readonly reason: ResultReason;
    readonly recordsComplete: boolean;
    readonly baseline: BaselineSummary | null;
}

/** A run's results, as the server answered them. */
export interface RunResults {
    readonly level: ResultLevel;
    readonly rows: readonly unknown[];
    readonly totals: readonly Money[];
    readonly reason: ResultReason;
}

/** One book's share of a run. */
export interface ReportBookRow {
    readonly book_id: string;
    readonly book_name: string;
    readonly portfolio_id: string;
    readonly portfolio_name: string;
    readonly trades: number;
    readonly totals: readonly { readonly currency: string; readonly total: string }[];
}

/** Why a report shows no rows, as the server stated it. */
export type ResultReason = '' | 'no-run' | 'no-rows' | 'no-figures';

const RESULT_REASONS: readonly ResultReason[] = ['no-run', 'no-rows', 'no-figures'];

/** The reason the server named, or nothing when it named one this client does not know. */
function resultReasonOf(value: string | undefined): ResultReason {
    const found = RESULT_REASONS.find((candidate) => candidate === value);
    return found ?? '';
}

/** What became of one publisher in a list accept. */
const termsOutcomeSchema = z.object({
    code: z.string(),
    success: z.boolean(),
    message: z.string(),
});
export type TermsOutcome = z.infer<typeof termsOutcomeSchema>;
const termsListReplySchema = z.object({ outcomes: z.array(termsOutcomeSchema) });

/**
 * One source behind an instrument, and whether its value is current.
 *
 * The verdict is the server's. A screen draws it and does not recompute it, so
 * two screens cannot disagree about the same series.
 */
const instrumentSourceSchema = z.object({
    provider_code: z.string().default(''),
    provider_kind: z.string().default(''),
    series_id: z.string().default(''),
    as_of: z.string().default(''),
    age_seconds: z.number().default(0),
    stale: z.boolean().default(false),
});

/** One axis of an instrument, its values in the order the server draws them. */
const instrumentAxisSchema = z.object({
    field: z.string(),
    values: z.array(z.string()).default([]),
});

/**
 * One instrument: the series a person reads as one thing.
 *
 * A curve is one entry and not one per pillar; a pair is one entry with no
 * axes; a surface is one entry whose two axes are its expiries and its strikes.
 */
const marketInstrumentSchema = z.object({
    instrument_id: z.string(),
    kind: z.string().default(''),
    name: z.string().default(''),
    currency: z.string().default(''),
    base_currency: z.string().default(''),
    quote_currency: z.string().default(''),
    instrument_type: z.string().default(''),
    quote_type: z.string().default(''),
    forward_start: z.string().default(''),
    axes: z.array(instrumentAxisSchema).default([]),
    sources: z.array(instrumentSourceSchema).default([]),
    party_id: z.string().default(''),
    stale: z.boolean().default(false),
    as_of: z.string().default(''),
});

const instrumentCatalogueSchema = z.object({
    instruments: z.array(marketInstrumentSchema).default([]),
    total: z.number().default(0),
    truncated: z.boolean().default(false),
});

export type InstrumentSource = z.infer<typeof instrumentSourceSchema>;
export type InstrumentAxis = z.infer<typeof instrumentAxisSchema>;
export type MarketInstrument = z.infer<typeof marketInstrumentSchema>;
export type InstrumentCatalogue = z.infer<typeof instrumentCatalogueSchema>;

/** One provider's quote of one rung. A provider that does not quote a rung has no entry. */
const rungQuoteSchema = z.object({
    provider_code: z.string().default(''),
    value: z.number(),
    as_of: z.string().default(''),
    age_seconds: z.number().default(0),
    stale: z.boolean().default(false),
    series_id: z.string().default(''),
});

const ladderConsensusSchema = z.object({
    value: z.number(),
    method: z.string().default(''),
    providers_used: z.number().default(0),
});

/**
 * One rung: a tenor, the maturity the server dated it at, and the quotes.
 *
 * The year fraction is the server's, because the calendar, the day count and
 * the tenor convention are server facts.
 */
const rateLadderRungSchema = z.object({
    tenor: z.string().default(''),
    maturity_date: z.string().default(''),
    year_fraction: z.number().default(0),
    quotes: z.array(rungQuoteSchema).default([]),
    consensus: ladderConsensusSchema,
});

const rateLadderSchema = z.object({
    currency: z.string().default(''),
    instrument_type: z.string().default(''),
    forward_start: z.string().default(''),
    as_of: z.string().default(''),
    provider_count: z.number().default(0),
    tenor_convention: z.string().default(''),
    day_count_convention: z.string().default(''),
    rungs: z.array(rateLadderRungSchema).default([]),
});

export type RungQuote = z.infer<typeof rungQuoteSchema>;
export type LadderConsensus = z.infer<typeof ladderConsensusSchema>;
export type RateLadderRung = z.infer<typeof rateLadderRungSchema>;
export type RateLadder = z.infer<typeof rateLadderSchema>;

const montageSpotSchema = z.object({
    provider_code: z.string().default(''),
    value: z.number(),
    as_of: z.string().default(''),
    age_seconds: z.number().default(0),
    stale: z.boolean().default(false),
    series_id: z.string().default(''),
});

/**
 * One pair of the base: the providers' spots and the move since the instant the
 * server stated. A change the window cannot measure is absent, not zero.
 */
const fxMontagePairSchema = z.object({
    pair_name: z.string().default(''),
    base_currency: z.string().default(''),
    quote_currency: z.string().default(''),
    spot_by_provider: z.array(montageSpotSchema).default([]),
    consensus: z.number(),
    change_pct: z.number().nullable().default(null),
    day_high: z.number().nullable().default(null),
    day_low: z.number().nullable().default(null),
});

const fxMontageSchema = z.object({
    base_currency: z.string().default(''),
    as_of: z.string().default(''),
    change_since: z.string().default(''),
    pairs: z.array(fxMontagePairSchema).default([]),
});

export type MontageSpot = z.infer<typeof montageSpotSchema>;
export type FxMontagePair = z.infer<typeof fxMontagePairSchema>;
export type FxMontage = z.infer<typeof fxMontageSchema>;

const curveConventionsSchema = z.object({
    index_name: z.string().default(''),
    day_count: z.string().default(''),
    compounding: z.string().default(''),
    interpolation: z.string().default(''),
    calendar: z.string().default(''),
    spot_lag_days: z.number().default(0),
    pillar_count: z.number().default(0),
});

const curveMarketPillarSchema = z.object({
    tenor: z.string().default(''),
    maturity_date: z.string().default(''),
    year_fraction: z.number().default(0),
    rate: z.number(),
    provider_code: z.string().default(''),
    series_id: z.string().default(''),
    as_of: z.string().default(''),
});

/**
 * What the curve makes of one pillar.
 *
 * The zero rate is continuously compounded; the implied forward is the rate the
 * segment ending at this pillar implies; the shift is the zero rate less the
 * market rate at the pillar, not an applied parallel shift.
 */
const curveBootstrappedPointSchema = z.object({
    tenor: z.string().default(''),
    maturity_date: z.string().default(''),
    year_fraction: z.number().default(0),
    discount_factor: z.number(),
    zero_rate: z.number(),
    implied_forward: z.number(),
    shift_bps: z.number(),
    prior_zero_rate: z.number().nullable().default(null),
    change_bps: z.number().nullable().default(null),
});

const curveAnalyticsSchema = z.object({
    instrument_id: z.string().default(''),
    name: z.string().default(''),
    as_of: z.string().default(''),
    compare_at: z.string().nullable().default(null),
    stale: z.boolean().default(false),
    conventions: curveConventionsSchema,
    market_pillars: z.array(curveMarketPillarSchema).default([]),
    bootstrapped: z.array(curveBootstrappedPointSchema).default([]),
});

export type CurveConventions = z.infer<typeof curveConventionsSchema>;
export type CurveMarketPillar = z.infer<typeof curveMarketPillarSchema>;
export type CurveBootstrappedPoint = z.infer<typeof curveBootstrappedPointSchema>;
export type CurveAnalytics = z.infer<typeof curveAnalyticsSchema>;

/** A way into the deployment other than the password: its name and the code its route carries. */
const signInProviderSchema = z.object({
    code: z.string(),
    display_name: z.string(),
});

export type SignInProvider = z.infer<typeof signInProviderSchema>;

const signInProvidersSchema = z.object({ providers: z.array(signInProviderSchema) });

export const api = {
    /**
     * Whether the deployment still needs its first administrator.
     *
     * Asked before a session exists, because it decides what the interface can
     * offer: while the flag is set there are no accounts, so a sign-in form
     * would only be a door with nothing behind it.
     */
    async bootstrapStatus(): Promise<BootstrapStatus> {
        return bootstrapStatusSchema.parse(await request('/api/bootstrap', { method: 'GET' }));
    },

    /**
     * The environment this deployment serves, and what it says about itself.
     *
     * Read once for the whole page, because it does not change while a person
     * is looking at it: the environment is fixed when the process starts. The
     * footer states it beside the two builds, so a person can settle which
     * checkout they are pointed at, and whether it is production, without
     * asking anybody.
     */
    async site(): Promise<SiteState> {
        return siteStateSchema.parse(await request('/api/site', { method: 'GET' }));
    },

    /**
     * Creates the first administrator, which closes bootstrap mode.
     *
     * The one write sent with no session, because the deployment has no account
     * to sign in with. What comes back is the account rather than a session:
     * the person signs in with it next.
     */
    async createAdministrator(request_: CreateAdministratorRequest): Promise<InitialAdministrator> {
        const payload = await request('/api/bootstrap/administrator', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(request_),
        });
        return initialAdministratorSchema.parse(payload);
    },

    /**
     * Records that the first-run journey finished.
     *
     * The session names the tenant the write lands in, so the request carries
     * nothing. The setup screen calls it as its last act, so the gate sees a
     * finished installation on its next read even when the installation keeps no
     * tenant of its own.
     */
    async completeSystemOnboarding(): Promise<void> {
        await request('/api/bootstrap/complete', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({}),
        });
    },

    /**
     * The signed-in tenant's own setup run.
     *
     * The session names the tenant, so the request carries nothing. An empty
     * instance id is the answer when the tenant has no run to follow, which the
     * setup screen states rather than treating as a failure.
     */
    async tenantSetupRun(): Promise<TenantSetupRun> {
        return tenantSetupRunSchema.parse(await request('/api/tenant-setup', { method: 'GET' }));
    },

    /**
     * The identity providers this deployment offers beside the password.
     *
     * An empty list is the answer when the deployment enables none, and the
     * screen then draws nothing for it. A refusal is the screen's to survive:
     * the password form still stands when this cannot be read.
     */
    async signInProviders(): Promise<readonly SignInProvider[]> {
        return signInProvidersSchema.parse(await request('/api/auth/providers', { method: 'GET' }))
            .providers;
    },

    async login(credentials: Credentials): Promise<LoginResult> {
        const payload = await request('/api/session', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(credentials),
        });
        return loginResultSchema.parse(payload);
    },

    async selectParty(partyId: string): Promise<SessionView> {
        const payload = await request('/api/session/party', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ partyId }),
        });
        return sessionViewSchema.parse(payload);
    },

    /** Returns null when no session is open, which is not an error. */
    async session(): Promise<SessionView | null> {
        try {
            return sessionViewSchema.parse(await request('/api/session', { method: 'GET' }));
        } catch (error) {
            if (error instanceof ApiFailure && error.status === 401) {
                return null;
            }
            throw error;
        }
    },

    async logout(): Promise<void> {
        await request('/api/session', { method: 'DELETE' });
    },

    /**
     * The rules a password must satisfy.
     *
     * Asked for before a session exists, because the screens that show the
     * rules are the ones a person signs in on and the one that creates the
     * first administrator. The answer is the server's own policy, so a screen
     * that shows it shows the rules the server applies.
     */
    /**
     * The accounts the tenant's administrator may see.
     *
     * The administrator's screen opens on this list, and the count travels with
     * it so the screen can say how many the tenant holds without reading them.
     */
    async accounts(): Promise<{
        readonly accounts: readonly Account[];
        readonly totalCount: number;
    }> {
        return z
            .object({ accounts: z.array(accountSchema), totalCount: z.int().nonnegative() })
            .parse(await request('/api/accounts', { method: 'GET' }));
    },

    /** One page of the tenant's people, searched and ordered on the server. */
    async accountsPage(page: {
        readonly offset: number;
        readonly limit: number;
        readonly search: string;
        readonly sort: string;
        readonly descending: boolean;
    }): Promise<{ readonly rows: readonly Account[]; readonly total: number }> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            search: page.search,
            sort: page.sort,
            descending: String(page.descending),
        });
        const answer = z
            .object({ accounts: z.array(accountSchema), totalCount: z.int().nonnegative() })
            .parse(await request(`/api/accounts?${query.toString()}`, { method: 'GET' }));
        return { rows: answer.accounts, total: answer.totalCount };
    },

    /** The reasons a role may be given for: the access category, in display order. */
    async accessReasons(): Promise<
        readonly { readonly code: string; readonly description: string }[]
    > {
        const answer = z
            .object({
                reasons: z.array(
                    z.object({
                        code: z.string(),
                        description: z.string(),
                        categoryCode: z.string(),
                        appliesToNew: z.boolean(),
                        displayOrder: z.number(),
                    }),
                ),
            })
            .parse(await request('/api/change-reasons', { method: 'GET' }));
        return answer.reasons
            .filter((reason) => reason.categoryCode === 'access' && reason.appliesToNew)
            .sort((a, b) => a.displayOrder - b.displayOrder)
            .map(({ code, description }) => ({ code, description }));
    },

    /**
     * The reasons a correction or a removal of reference data may carry: the
     * common category, those that apply to the kind of write, in display
     * order. A new record needs no choice; it is written as a new record.
     */
    async referenceDataReasons(kind: 'amend' | 'delete'): Promise<
        readonly {
            readonly code: string;
            readonly description: string;
            readonly requiresCommentary: boolean;
        }[]
    > {
        const answer = z
            .object({
                reasons: z.array(
                    z.object({
                        code: z.string(),
                        description: z.string(),
                        categoryCode: z.string(),
                        appliesToAmend: z.boolean(),
                        appliesToDelete: z.boolean(),
                        requiresCommentary: z.boolean(),
                        displayOrder: z.number(),
                    }),
                ),
            })
            .parse(await request('/api/change-reasons', { method: 'GET' }));
        return answer.reasons
            .filter(
                (reason) =>
                    reason.categoryCode === 'common' &&
                    (kind === 'amend' ? reason.appliesToAmend : reason.appliesToDelete),
            )
            .sort((a, b) => a.displayOrder - b.displayOrder)
            .map(({ code, description, requiresCommentary }) => ({
                code,
                description,
                requiresCommentary,
            }));
    },

    /**
     * The reasons a person's record may be amended for: the common category, in display
     * order.
     *
     * A profile write changes a record rather than creating or deleting one,
     * so the reasons offered are the ones the catalogue marks for amendments.
     * The commentary flag travels too, because a reason that requires one
     * makes the screen ask for it before the server would refuse.
     */
    async amendReasons(): Promise<
        readonly {
            readonly code: string;
            readonly description: string;
            readonly requiresCommentary: boolean;
        }[]
    > {
        const answer = z
            .object({
                reasons: z.array(
                    z.object({
                        code: z.string(),
                        description: z.string(),
                        categoryCode: z.string(),
                        appliesToAmend: z.boolean(),
                        requiresCommentary: z.boolean(),
                        displayOrder: z.number(),
                    }),
                ),
            })
            .parse(await request('/api/change-reasons', { method: 'GET' }));
        /*
         * The catalogue's amend reasons cover market data and trades: a stale
         * feed, a mapping error, a vendor outage. A person's record is changed
         * for none of those, so only the reasons that can apply to one are
         * offered, in the order a person reaches for them.
         */
        return PEOPLE_REASON_CODES.flatMap((code) => {
            const reason = answer.reasons.find(
                (candidate) => candidate.code === code && candidate.appliesToAmend,
            );
            return reason === undefined
                ? []
                : [
                      {
                          code,
                          description: reason.description,
                          requiresCommentary: reason.requiresCommentary,
                      },
                  ];
        });
    },

    /** One account of the session's own tenant and a page of its sign-ins. */
    async accountSignIns(
        username: string,
        page: { readonly offset: number; readonly limit: number },
    ): Promise<AccountSignIns> {
        return accountSignInsSchema.parse(
            await request(
                `/api/accounts/${encodeURIComponent(username)}/sign-ins?${pageQuery(page)}`,
                { method: 'GET' },
            ),
        );
    },

    /** One account of a tenant read from system administration, and a page of its sign-ins. */
    async tenantAccountSignIns(
        code: string,
        username: string,
        page: { readonly offset: number; readonly limit: number },
    ): Promise<AccountSignIns> {
        return accountSignInsSchema.parse(
            await request(
                `/api/tenants/${encodeURIComponent(code)}/accounts/${encodeURIComponent(username)}/sign-ins?${pageQuery(page)}`,
                { method: 'GET' },
            ),
        );
    },

    /** The roles the signed-in person holds, with who gave each one and why. */
    async myAccess(): Promise<AccountAccess> {
        return accountAccessSchema.parse(await request('/api/me/access', { method: 'GET' }));
    },

    /** One page of what the signed-in person's roles let them do. */
    async myPermissions(query: PermissionPageQuery): Promise<PermissionPage> {
        return permissionPageSchema.parse(
            await request(`/api/me/permissions?${permissionParams(query)}`, { method: 'GET' }),
        );
    },

    /** One page of the tenant's roles, filtered and paged by the server. */
    async rolesPage(query: RolesPageQuery): Promise<RolePage> {
        return rolePageSchema.parse(
            await request(
                `/api/roles/page?${new URLSearchParams({
                    roleId: query.roleId ?? '',
                    search: query.search,
                    area: query.area,
                    includeService: String(query.includeService),
                    offset: String(query.offset),
                    limit: String(query.limit),
                }).toString()}`,
                { method: 'GET' },
            ),
        );
    },

    /** Tells the server which entities this session listens to. */
    async watchEntities(
        watches: readonly { readonly component: string; readonly entity: string }[],
    ): Promise<void> {
        await request('/api/events/watch', {
            method: 'POST',
            headers: { 'content-type': 'application/json' },
            body: JSON.stringify({ watches }),
        });
    },

    /** One page of the people who hold a role, by name. */
    async roleHolders(
        roleId: string,
        page: { readonly offset: number; readonly limit: number },
    ): Promise<RoleHolders> {
        return roleHoldersSchema.parse(
            await request(`/api/roles/${encodeURIComponent(roleId)}/holders?${pageQuery(page)}`, {
                method: 'GET',
            }),
        );
    },

    /** One page of the catalogue against what one role grants, for the editor. */
    async rolePermissions(roleId: string, query: RolePermissionPageQuery): Promise<PermissionPage> {
        return permissionPageSchema.parse(
            await request(
                `/api/roles/${encodeURIComponent(roleId)}/permissions?${permissionParams(query)}&includeUnheld=${String(query.includeUnheld)}`,
                { method: 'GET' },
            ),
        );
    },

    /** Adds and removes permissions from a role, for a reason. */
    async changeRolePermissions(
        roleId: string,
        change: { readonly add: readonly string[]; readonly remove: readonly string[] },
        note: string,
    ): Promise<void> {
        await request(`/api/roles/${encodeURIComponent(roleId)}/permissions/changes`, {
            method: 'POST',
            body: JSON.stringify({ ...change, note }),
        });
    },

    /** One page of what one account's roles let it do. */
    async accountPermissions(
        accountId: string,
        query: PermissionPageQuery,
    ): Promise<PermissionPage> {
        return permissionPageSchema.parse(
            await request(
                `/api/accounts/${encodeURIComponent(accountId)}/permissions?${permissionParams(query)}`,
                { method: 'GET' },
            ),
        );
    },

    /** The parties the signed-in person works in, each with its name. */
    async myParties(): Promise<MyParties> {
        return myPartiesSchema.parse(await request('/api/me/parties', { method: 'GET' }));
    },

    /**
     * Sets or clears who one account reports to. The write names one field, so
     * a field changed elsewhere is not overwritten, and it states the version
     * the screen read. The server needs iam::accounts:update.
     */
    async setReportingLine(accountId: string, write: ReportingLineWrite): Promise<Account> {
        return accountSchema.parse(
            await request(`/api/accounts/${encodeURIComponent(accountId)}/reporting-line`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(write),
            }),
        );
    },

    /**
     * The tenant's reporting shape, or one account's branch of it. The server
     * needs iam::accounts:read.
     */
    async reportingTree(rootAccountId = ''): Promise<ReportingTree> {
        const query = rootAccountId === '' ? '' : `?root=${encodeURIComponent(rootAccountId)}`;
        return reportingTreeSchema.parse(
            await request(`/api/reporting-tree${query}`, { method: 'GET' }),
        );
    },

    /**
     * Sets or clears the party quick sign-in uses. An empty id clears it, and
     * the server refuses a party the account does not work in.
     */
    async setMyDefaultParty(partyId: string): Promise<void> {
        await request('/api/me/default-party', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ partyId }),
        });
    },

    /** The roles one account holds. */
    async accountAccess(accountId: string): Promise<AccountAccess> {
        return accountAccessSchema.parse(
            await request(`/api/accounts/${encodeURIComponent(accountId)}/access`, {
                method: 'GET',
            }),
        );
    },

    /** Gives a role to an account, for a reason from the access category. */
    async giveRole(
        accountId: string,
        input: { readonly roleId: string; readonly reasonCode: string; readonly note: string },
    ): Promise<void> {
        await request(`/api/accounts/${encodeURIComponent(accountId)}/roles`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Takes a role away from an account. */
    async takeRoleAway(accountId: string, roleId: string): Promise<void> {
        await request(
            `/api/accounts/${encodeURIComponent(accountId)}/roles/${encodeURIComponent(roleId)}`,
            { method: 'DELETE' },
        );
    },

    /**
     * The signed-in person's own approval requests, newest first.
     *
     * The roles a request asks for are joined from the account list, which a
     * member may not read: the queue resolves them, and a member's own answer
     * comes back with `roles` empty.
     */
    /** Whether the tenant enforces approvals, for the notice every screen shows. */
    async approvalsMode(): Promise<{
        readonly autoApproved: boolean;
        readonly scope: string;
        readonly setBy: string;
        readonly setAt: string;
        readonly reason: string;
    }> {
        return z
            .object({
                autoApproved: z.boolean(),
                scope: z.string(),
                setBy: z.string(),
                setAt: z.string(),
                reason: z.string(),
            })
            .parse(await request('/api/approvals-mode', { method: 'GET' }));
    },

    async myRequests(page: {
        readonly offset: number;
        readonly limit: number;
    }): Promise<InboxPage<InboxRequestView>> {
        return inboxRequestPageSchema.parse(
            await request(`/api/me/requests?${pageQuery(page)}`, { method: 'GET' }),
        );
    },

    /** Asks for roles, and answers the request raised. */
    async askForRoles(input: {
        readonly roleIds: readonly string[];
        readonly reason: string;
    }): Promise<string> {
        return z.object({ requestId: z.string() }).parse(
            await request('/api/me/requests', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        ).requestId;
    },

    /**
     * Takes back one of the signed-in person's own requests.
     *
     * The version they read travels as the claim, so a queue that moved on is
     * refused by the server rather than silently discarded.
     */
    async withdrawRequest(
        requestId: string,
        input: { readonly version: number; readonly comment: string },
    ): Promise<void> {
        await request(`/api/me/requests/${encodeURIComponent(requestId)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /**
     * The requests waiting to be decided, oldest first, and the ones answered
     * within the installation's window, newest answer first.
     */
    async requestQueue(page: {
        readonly offset: number;
        readonly limit: number;
    }): Promise<InboxRequestQueue> {
        return inboxRequestQueueSchema.parse(
            await request(`/api/requests?${pageQuery(page)}`, { method: 'GET' }),
        );
    },

    /**
     * The one request an identifier names, when the signed-in person may open
     * it.
     *
     * A notice carries the request it is about, and is read after the request
     * stopped waiting, so this is a read of its own rather than a lookup in
     * the queue. Null means the request is not there, or that the server will
     * not say that it is.
     */
    async request(id: string): Promise<InboxRequestView | null> {
        const body = await request(`/api/requests/${encodeURIComponent(id)}`, {
            method: 'GET',
        });
        return body === null ? null : inboxRequestViewSchema.parse(body);
    },

    /**
     * The whole story of one request, newest first.
     *
     * Every row any component wrote for it, merged by the server: the request's
     * versions, the answers given on it, the roles it asked for and what became
     * of them, and the notices this person was given. A request they may not
     * open answers empty, which is what opening it answers too.
     */
    async requestStory(id: string): Promise<InboxRequestStory> {
        return inboxRequestStorySchema.parse(
            await request(`/api/requests/${encodeURIComponent(id)}/story`, { method: 'GET' }),
        );
    },

    /**
     * What a request proposes, for any kind: the operation, the thing it is
     * about, and each field beside the value it would replace.
     */
    async requestChanges(id: string): Promise<readonly RequestChange[]> {
        return requestChangesViewSchema.parse(
            await request(`/api/requests/${encodeURIComponent(id)}/changes`, { method: 'GET' }),
        ).changes;
    },

    /** What running the request's lines through the real write now says. */
    async requestChecks(id: string): Promise<RequestChecks> {
        return requestChecksViewSchema.parse(
            await request(`/api/requests/${encodeURIComponent(id)}/checks`, { method: 'GET' }),
        );
    },

    /**
     * Runs the proposed book writes through the real service and writes
     * nothing, so every refusal and the parts the policy needs come back before
     * anyone waits.
     */
    async previewBookChanges(lines: readonly BookLineInput[]): Promise<BookPreview> {
        return bookPreviewViewSchema.parse(
            await request('/api/book-changes/preview', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ lines }),
            }),
        );
    },

    /**
     * Raises one request that holds the proposed book writes. A refusal comes
     * back as an answer with its reason and no request.
     */
    async raiseBookChanges(input: {
        readonly reason: string;
        readonly lines: readonly BookLineInput[];
    }): Promise<BookRaise> {
        return bookRaiseViewSchema.parse(
            await request('/api/book-changes', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        );
    },

    /**
     * Runs the proposed portfolio writes through the real service and writes
     * nothing. A removal of a portfolio that holds a book or a portfolio is
     * refused here.
     */
    async previewPortfolioChanges(lines: readonly PortfolioLineInput[]): Promise<BookPreview> {
        return bookPreviewViewSchema.parse(
            await request('/api/portfolio-changes/preview', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ lines }),
            }),
        );
    },

    /**
     * Raises one request that holds the proposed portfolio writes. A refusal
     * comes back as an answer with its reason and no request.
     */
    async raisePortfolioChanges(input: {
        readonly reason: string;
        readonly lines: readonly PortfolioLineInput[];
    }): Promise<BookRaise> {
        return bookRaiseViewSchema.parse(
            await request('/api/portfolio-changes', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        );
    },

    /** Approves, refuses, holds or resumes a request, against the version read. */
    async decideRequest(
        requestId: string,
        input: {
            readonly version: number;
            readonly decisionCode: 'approve' | 'refuse' | 'hold' | 'resume';
            readonly comment: string;
            /** The part the decider answers for; omitted for a request that names none. */
            readonly partCode?: string;
            /**
             * Why the request is parked, when the decision is a hold: a code the
             * hold reason lookup holds. Omitted on every other decision.
             */
            readonly holdReasonCode?: string;
        },
    ): Promise<void> {
        await request(`/api/requests/${encodeURIComponent(requestId)}/decision`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /**
     * The reasons a decider may park a request with.
     *
     * A hold names a code from this list rather than free text, so the answer
     * panel offers it.
     */
    async holdReasons(): Promise<{
        readonly reasons: readonly HoldReason[];
        readonly allowsHoldByKind: Readonly<Record<string, boolean>>;
    }> {
        const body = holdReasonsSchema.parse(await request('/api/hold-reasons', { method: 'GET' }));
        return { reasons: body.holdReasons, allowsHoldByKind: body.allowsHoldByKind };
    },

    /** The signed-in person's notifications, newest first. */
    async myNotifications(query: {
        readonly unreadOnly: boolean;
        readonly offset: number;
        readonly limit: number;
    }): Promise<InboxPage<InboxNotificationView>> {
        const params = new URLSearchParams({
            unreadOnly: String(query.unreadOnly),
            offset: String(query.offset),
            limit: String(query.limit),
        });
        return inboxNotificationPageSchema.parse(
            await request(`/api/me/notifications?${params.toString()}`, { method: 'GET' }),
        );
    },

    /** How many notifications are unread, for the bell on every screen. */
    async unreadNotificationCount(): Promise<number> {
        return z
            .object({ unread: z.int().nonnegative() })
            .parse(await request('/api/me/notifications/unread-count', { method: 'GET' })).unread;
    },

    /** Marks notifications read. An empty list marks every unread one. */
    async markNotificationsRead(ids: readonly string[]): Promise<number> {
        return z.object({ marked: z.int().nonnegative() }).parse(
            await request('/api/me/notifications/read', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ ids }),
            }),
        ).marked;
    },

    /** Removes notifications from the person's list. An empty list clears the read ones. */
    async clearNotifications(ids: readonly string[]): Promise<number> {
        return z.object({ cleared: z.int().nonnegative() }).parse(
            await request('/api/me/notifications/clear', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ ids }),
            }),
        ).cleared;
    },

    /** The classification lists, by topic, with each list's columns and row count. */
    async classificationLists(): Promise<
        readonly (ClassificationList & { readonly count: number | null })[]
    > {
        return z
            .object({
                lists: z.array(
                    classificationListSchema.extend({ count: z.int().nonnegative().nullable() }),
                ),
            })
            .parse(await request('/api/classifications', { method: 'GET' })).lists;
    },

    /** The reference data resources, with their key fields and the permissions each needs. */
    async refdataRegistry(): Promise<readonly RecordResourceView[]> {
        return z
            .object({ resources: z.array(recordResourceViewSchema) })
            .parse(await request('/api/refdata', { method: 'GET' })).resources;
    },

    /** Every row of a reference data resource, or one parent's rows of a junction. */
    async records(resource: string, parent?: string): Promise<readonly RecordRow[]> {
        const path =
            parent === undefined
                ? `/api/refdata/${encodeURIComponent(resource)}`
                : `/api/refdata/${encodeURIComponent(resource)}/by/${encodeURIComponent(parent)}`;
        return z
            .object({ rows: z.array(recordRowSchema) })
            .parse(await request(path, { method: 'GET' })).rows;
    },

    /** One page of a resource and the server's total, searched, filtered and ordered on the server. */
    async recordPage(
        resource: string,
        page: {
            readonly offset: number;
            readonly limit: number;
            readonly search: string;
            readonly sort: string;
            readonly descending: boolean;
            /** The filters set, each named in the address as `f.<id>`. */
            readonly filters?: Readonly<Record<string, string>>;
        },
    ): Promise<{ readonly rows: readonly RecordRow[]; readonly total: number }> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            search: page.search,
            sort: page.sort,
            descending: String(page.descending),
        });
        for (const [id, value] of Object.entries(page.filters ?? {})) {
            query.set(`f.${id}`, value);
        }
        return z.object({ rows: z.array(recordRowSchema), total: z.int().nonnegative() }).parse(
            await request(`/api/refdata/${encodeURIComponent(resource)}?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** Which image each flagged code uses, for the whole tenant. */
    async imageMap(): Promise<ImageMap> {
        return imageMapSchema.parse(await request('/api/image-map', { method: 'GET' }));
    },

    /** One page of the tenant's images, for a chooser, searched on the server. */
    async imageSummaries(page: {
        readonly offset: number;
        readonly limit: number;
        readonly search: string;
    }): Promise<{ readonly images: readonly ImageSummary[]; readonly total: number }> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            search: page.search,
        });
        return z
            .object({ images: z.array(imageSummarySchema), total: z.int().nonnegative() })
            .parse(await request(`/api/images?${query.toString()}`, { method: 'GET' }));
    },

    /** One record, named by its key. */
    async record(resource: string, key: string): Promise<RecordRow> {
        return z
            .object({ row: recordRowSchema })
            .parse(
                await request(
                    `/api/refdata/${encodeURIComponent(resource)}/key/${encodeURIComponent(key)}`,
                    { method: 'GET' },
                ),
            ).row;
    },

    /** Writes one row: a new row with no version, else a correction of the version read. */
    async saveRecord(
        resource: string,
        input: {
            readonly write: Readonly<Record<string, unknown>>;
            readonly version: number | null;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/refdata/${encodeURIComponent(resource)}`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Removes one row, named by its key fields. */
    async removeRecord(
        resource: string,
        input: {
            readonly key: Readonly<Record<string, string>>;
            readonly version?: number | null;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/refdata/${encodeURIComponent(resource)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /**
     * One page of the reports the parties the person works in run.
     *
     * The BFF composes each definition with its latest run, the health of that
     * run, its problem counts and its next fire, so a row arrives ready to draw.
     * A read that failed leaves its own cells empty and is named in `unread`,
     * which is why a row can be partial and still be a row. The page goes to the
     * server, so the count is the server's total and not the length of a page.
     */
    async reports(page: {
        readonly offset: number;
        readonly limit: number;
        readonly sort: string;
        readonly descending: boolean;
        /** The party the list is narrowed to, or null for every party in scope. */
        readonly partyId: string | null;
        /** The text the name and the description are searched for, or empty for none. */
        readonly search: string;
        /** The kind of cut the list is narrowed to, or empty for every kind. */
        readonly cutKind: string;
    }): Promise<ReportsPage> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            sort: page.sort,
            descending: page.descending ? 'true' : 'false',
        });
        if (page.cutKind !== '') {
            query.set('cut_kind', page.cutKind);
        }
        if (page.partyId !== null) {
            query.set('party_id', page.partyId);
        }
        if (page.search !== '') {
            query.set('search', page.search);
        }
        return reportsPageSchema.parse(
            await request(`/api/reporting/reports?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * How many of the reports the list would show sit at each health word.
     *
     * The server counts, narrowed by the same party and search as the list, so
     * the words add up to the list's own total.
     */
    async reportHealth(narrow: {
        readonly partyId: string | null;
        readonly search: string;
    }): Promise<ReportHealthTally> {
        const query = new URLSearchParams();
        if (narrow.partyId !== null) {
            query.set('party_id', narrow.partyId);
        }
        if (narrow.search !== '') {
            query.set('search', narrow.search);
        }
        return reportHealthTallySchema.parse(
            await request(`/api/reporting/report-health?${query.toString()}`, { method: 'GET' }),
        );
    },

    /** The codes a report type, a concurrency policy and a regulatory book type may take. */
    async reportChoices(): Promise<{
        readonly reportTypes: readonly string[];
        readonly concurrencyPolicies: readonly string[];
        readonly regulatoryBookTypes: readonly string[];
    }> {
        return z
            .object({
                reportTypes: z.array(z.string()),
                concurrencyPolicies: z.array(z.string()),
                regulatoryBookTypes: z.array(z.string()),
            })
            .parse(await request('/api/reporting/choices', { method: 'GET' }));
    },

    /** The configurations one definition binds, each with its kind and name. */
    async reportConfigurations(id: string): Promise<readonly ReportConfigurationBinding[]> {
        return reportConfigurationBindingsSchema.parse(
            await request(`/api/reporting/reports/${encodeURIComponent(id)}/configurations`, {
                method: 'GET',
            }),
        ).bindings;
    },

    /** One configuration, the analytics it holds and the reports that bind it. */
    async configuration(id: string): Promise<ConfigurationDetail> {
        return configurationDetailSchema.parse(
            await request(`/api/reporting/configurations/${encodeURIComponent(id)}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * One definition's page, by whatever the address segment is.
     *
     * An id opens that definition. A name is what an older link saved, and the
     * server resolves it: one definition of the parties in scope answers with
     * the record, and several answer with the choices, because a name is only
     * unique within a party. The shared error contract cannot state the choices,
     * so the refusal's own body is read before any other failure is raised.
     */
    async report(segment: string): Promise<ReportOpen> {
        try {
            const detail = reportDetailSchema.parse(
                await request(`/api/reporting/reports/${encodeURIComponent(segment)}`, {
                    method: 'GET',
                }),
            );
            return { kind: 'record', detail };
        } catch (error) {
            if (error instanceof ApiFailure && error.status === 409) {
                const shared = reportNameChoicesSchema.safeParse(error.payload);
                if (shared.success) {
                    return { kind: 'choice', name: segment, choices: shared.data.choices };
                }
            }
            throw error;
        }
    },

    /**
     * Writes the fields the edit form offers, and nothing else.
     *
     * The BFF rebuilds the record from the read it makes at write time, so a
     * field the screen does not show keeps its stored value whatever is sent.
     * The version is the one the form was filled from: a record somebody else
     * changed in between is a conflict rather than a silent overwrite.
     */
    async saveReport(
        id: string,
        edit: {
            readonly version: number;
            readonly change: ReportEdit;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<ReportDetail> {
        return reportDetailSchema.parse(
            await request(`/api/reporting/reports/${encodeURIComponent(id)}`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    version: edit.version,
                    change: edit.change,
                    intent: { reason_code: edit.reasonCode, commentary: edit.commentary },
                }),
            }),
        );
    },

    /** The synthetic resources, with what each searches and sorts and the permissions each needs. */
    async syntheticRegistry(): Promise<readonly SyntheticResourceView[]> {
        return z
            .object({ resources: z.array(syntheticResourceViewSchema) })
            .parse(await request('/api/synthetic', { method: 'GET' })).resources;
    },

    /** Every row of a synthetic resource, or the rows of one parent, such as one feed's mixture. */
    async syntheticRecords(resource: string, parent?: string): Promise<readonly RecordRow[]> {
        const path =
            parent === undefined
                ? `/api/synthetic/${encodeURIComponent(resource)}`
                : `/api/synthetic/${encodeURIComponent(resource)}/by/${encodeURIComponent(parent)}`;
        return z
            .object({ rows: z.array(recordRowSchema) })
            .parse(await request(path, { method: 'GET' })).rows;
    },

    /** One page of a synthetic resource and the server's total, searched and ordered on the server. */
    async syntheticPage(
        resource: string,
        page: {
            readonly offset: number;
            readonly limit: number;
            readonly search: string;
            readonly sort: string;
            readonly descending: boolean;
            /** The filters set, each named in the address as `f.<id>`. */
            readonly filters?: Readonly<Record<string, string>>;
        },
    ): Promise<{ readonly rows: readonly RecordRow[]; readonly total: number }> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            search: page.search,
            sort: page.sort,
            descending: String(page.descending),
        });
        for (const [id, value] of Object.entries(page.filters ?? {})) {
            query.set(`f.${id}`, value);
        }
        return z.object({ rows: z.array(recordRowSchema), total: z.int().nonnegative() }).parse(
            await request(`/api/synthetic/${encodeURIComponent(resource)}?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** One synthetic row, named by its key. */
    async syntheticRecord(resource: string, key: string): Promise<RecordRow> {
        return z
            .object({ row: recordRowSchema })
            .parse(
                await request(
                    `/api/synthetic/${encodeURIComponent(resource)}/key/${encodeURIComponent(key)}`,
                    { method: 'GET' },
                ),
            ).row;
    },

    /**
     * Writes one or many synthetic rows in one call: each with the version it
     * was read at, or none for a new row. The server writes all of them or none.
     */
    async saveSynthetic(
        resource: string,
        changes: readonly {
            readonly write: Readonly<Record<string, unknown>>;
            readonly version: number | null;
        }[],
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/${encodeURIComponent(resource)}`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                changes,
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
            }),
        });
    },

    /**
     * Removes synthetic rows by key. One removal may name the version it read;
     * a removal of many rows is unconditional and names none.
     */
    async removeSynthetic(
        resource: string,
        removals: readonly { readonly key: string; readonly version: number | null }[],
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/${encodeURIComponent(resource)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                removals,
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
            }),
        });
    },

    /** Sample FX spot paths from the values on a screen; nothing is saved. */
    async simulateFx(input: {
        readonly gmm_means: readonly number[];
        readonly gmm_stdevs: readonly number[];
        readonly gmm_weights: readonly number[];
        readonly process_type: string;
        readonly initial_price: number;
        readonly num_ticks: number;
        readonly num_paths: number;
        readonly seed: number;
    }): Promise<readonly (readonly number[])[]> {
        return z.object({ paths: z.array(z.array(z.number())) }).parse(
            await request('/api/synthetic/simulate/fx', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        ).paths;
    },

    /** Sample short-rate paths from the engine and parameters on a screen; nothing is saved. */
    async simulateIr(input: {
        readonly process_type: string;
        readonly parameters: readonly {
            readonly parameter_name: string;
            readonly parameter_value: number;
        }[];
        readonly num_ticks: number;
        readonly num_paths: number;
        readonly seed: number;
    }): Promise<readonly (readonly number[])[]> {
        return z.object({ paths: z.array(z.array(z.number())) }).parse(
            await request('/api/synthetic/simulate/ir', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        ).paths;
    },

    /** The rate at each row of a curve template, priced from the values on a screen; nothing is saved. */
    async previewIrShape(input: {
        readonly process_type: string;
        readonly parameters: readonly {
            readonly parameter_name: string;
            readonly parameter_value: number;
        }[];
        readonly fixed_leg_payment_frequency_code: string;
        readonly entries: readonly {
            readonly sequence_index: number;
            readonly start_tenor_code: string;
            readonly end_tenor_code: string;
            readonly instrument_code: string;
        }[];
    }): Promise<
        readonly {
            readonly sequence_index: number;
            readonly start_tenor_code: string;
            readonly end_tenor_code: string;
            readonly rate: number;
        }[]
    > {
        return z
            .object({
                points: z.array(
                    z.object({
                        sequence_index: z.number(),
                        start_tenor_code: z.string(),
                        end_tenor_code: z.string(),
                        rate: z.number(),
                    }),
                ),
            })
            .parse(
                await request('/api/synthetic/preview/ir-shape', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify(input),
                }),
            ).points;
    },

    /** The mixture an engine change leaves, as the synthetic service converts it. */
    async convertFxMixture(input: {
        readonly gmm_means: readonly number[];
        readonly gmm_stdevs: readonly number[];
        readonly gmm_weights: readonly number[];
        readonly from_process_type: string;
        readonly to_process_type: string;
        readonly initial_price: number;
        readonly ticks_per_hour: number;
    }): Promise<{
        readonly gmm_means: readonly number[];
        readonly gmm_stdevs: readonly number[];
        readonly gmm_weights: readonly number[];
    }> {
        return z
            .object({
                gmm_means: z.array(z.number()),
                gmm_stdevs: z.array(z.number()),
                gmm_weights: z.array(z.number()),
            })
            .parse(
                await request('/api/synthetic/convert/fx', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify(input),
                }),
            );
    },

    /**
     * An FX mixture read as the simple view, or the simple view written as a
     * mixture, as the synthetic service converts it. Every figure is per hour.
     */
    async convertFxSimple(input: {
        readonly process_type: string;
        readonly to_simple: boolean;
        readonly initial_price: number;
        readonly ticks_per_hour: number;
        readonly gmm_means?: readonly number[];
        readonly gmm_stdevs?: readonly number[];
        readonly gmm_weights?: readonly number[];
        readonly trend_pct_per_hour?: number;
        readonly volatility_pct_per_hour?: number;
        readonly jump_share_pct?: number;
        readonly half_life_minutes?: number;
    }): Promise<{
        readonly has_simple_form: boolean;
        readonly message: string;
        readonly trend_pct_per_hour: number;
        readonly volatility_pct_per_hour: number;
        readonly jump_share_pct: number;
        readonly half_life_minutes: number;
        readonly gmm_means: readonly number[];
        readonly gmm_stdevs: readonly number[];
        readonly gmm_weights: readonly number[];
    }> {
        return z
            .object({
                has_simple_form: z.boolean(),
                message: z.string(),
                trend_pct_per_hour: z.number(),
                volatility_pct_per_hour: z.number(),
                jump_share_pct: z.number(),
                half_life_minutes: z.number(),
                gmm_means: z.array(z.number()),
                gmm_stdevs: z.array(z.number()),
                gmm_weights: z.array(z.number()),
            })
            .parse(
                await request('/api/synthetic/convert/fx-simple', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify(input),
                }),
            );
    },

    /**
     * An IR engine's parameters read as the simple view, or the simple view
     * written as the engine's parameters, as the synthetic service converts
     * them. Rates are decimals.
     */
    async convertIrParameters(input: {
        readonly process_type: string;
        readonly to_simple: boolean;
        readonly values: Readonly<Record<string, number>>;
    }): Promise<{
        readonly has_simple_form: boolean;
        readonly message: string;
        readonly caution: string;
        readonly values: Readonly<Record<string, number>>;
    }> {
        return z
            .object({
                has_simple_form: z.boolean(),
                message: z.string(),
                caution: z.string(),
                values: z.record(z.string(), z.number()),
            })
            .parse(
                await request('/api/synthetic/convert/ir', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify(input),
                }),
            );
    },

    /** Stops one feed. A feed that is not running stops nothing. */
    async stopFeed(id: string): Promise<void> {
        await request(`/api/synthetic/feeds/${encodeURIComponent(id)}/stop`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: '{}',
        });
    },

    /** Starts one feed. The server refuses a feed whose source or pair another running feed holds. */
    async startFeed(id: string): Promise<void> {
        await request(`/api/synthetic/feeds/${encodeURIComponent(id)}/start`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: '{}',
        });
    },

    /** The simulated sources the synthetic service serves, with what each runs and holds. */
    async simulatedSources(): Promise<readonly SimulatedSource[]> {
        return z
            .object({ sources: z.array(simulatedSourceSchema) })
            .parse(await request('/api/synthetic/simulated-sources', { method: 'GET' })).sources;
    },

    /**
     * The synthetic feed graph around one node: the node, every node it reads and every node that
     * reads it, each with its state, and the edges among them. Empty when the graph holds no node
     * of that name.
     */
    async feedGraph(node: string): Promise<FeedGraph> {
        return feedGraphSchema.parse(
            await request(`/api/synthetic/feed-graph?node=${encodeURIComponent(node)}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * The synthetic feed graph around the node that makes one stored series, named by its
     * address and its provider. The answer names that node, and is empty when no node of the
     * graph makes the series.
     */
    async feedGraphOfSeries(uri: string, provider: string): Promise<FeedGraph> {
        const query = `series=${encodeURIComponent(uri)}&provider=${encodeURIComponent(provider)}`;
        return feedGraphSchema.parse(
            await request(`/api/synthetic/feed-graph?${query}`, { method: 'GET' }),
        );
    },

    /**
     * Stops a feed node, a simulated source or a vendor view, until someone starts it, with the
     * person's reason.
     */
    async stopFeedNode(
        name: string,
        intent: { readonly reason_code: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/feed-nodes/${encodeURIComponent(name)}/stop`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(intent),
        });
    },

    /** Starts a stopped feed node again. */
    async startFeedNode(name: string): Promise<void> {
        await request(`/api/synthetic/feed-nodes/${encodeURIComponent(name)}/start`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: '{}',
        });
    },

    /**
     * The state of every adapter the market data service tracks: which provider
     * each serves, whether it serves, and how many ids it was demanded.
     */
    async adapterStatuses(): Promise<readonly AdapterStatus[]> {
        return z
            .object({ adapters: z.array(adapterStatusSchema) })
            .parse(await request('/api/marketdata/adapters', { method: 'GET' })).adapters;
    },

    /** The subscriptions the session may read, each with the party that holds it. */
    async marketDataSubscriptions(): Promise<readonly SubscriptionRow[]> {
        return z
            .object({ subscriptions: z.array(subscriptionRowSchema) })
            .parse(await request('/api/marketdata/subscriptions', { method: 'GET' })).subscriptions;
    },

    /** The routes the session may read: the one feed that serves each party and publisher. */
    async marketDataRoutes(): Promise<readonly RouteRow[]> {
        return z
            .object({ routes: z.array(routeRowSchema) })
            .parse(await request('/api/marketdata/routes', { method: 'GET' })).routes;
    },

    /** The official providers, with their terms, their feeds and their fixing series. */
    async officialRates(): Promise<readonly OfficialProvider[]> {
        return officialRatesSchema.parse(
            await request('/api/marketdata/official', { method: 'GET' }),
        ).providers;
    },

    /** The fixings of up to a dozen series, oldest first. */
    async officialFixings(series: readonly string[]): Promise<OfficialFixings> {
        const query = new URLSearchParams({ series: series.join(',') });
        return officialFixingsSchema.parse(
            await request(`/api/marketdata/official/fixings?${query.toString()}`, {
                method: 'GET',
            }),
        ).fixings;
    },

    /**
     * Every fixing the session's party stated, with the state each stands in.
     *
     * The asset class narrows the list to the fixings of one desk; empty lists
     * every class. The state is the server's, read where a valuation reads the
     * day, so the screen never says in force for a value a trade would not use.
     */
    async partyFixings(assetClass: string): Promise<readonly PartyFixing[]> {
        const suffix = assetClass === '' ? '' : `?asset_class=${encodeURIComponent(assetClass)}`;
        return partyFixingsSchema.parse(
            await request(`/api/party-fixings${suffix}`, { method: 'GET' }),
        ).fixings;
    },

    /**
     * States a fixing for the session's party, and answers the request raised.
     *
     * Nothing is in force until a second person approves the request, unless
     * the tenant does not enforce approvals, in which case the answer says the
     * request is already approved.
     */
    async statePartyFixing(statement: {
        readonly oresmdUri: string;
        readonly fixingDate: string;
        readonly value: string;
        readonly reasonCode: string;
        readonly explanation: string;
    }): Promise<PartyFixingRaised> {
        return partyFixingRaisedSchema.parse(
            await request('/api/party-fixings', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    party_id: '',
                    oresmd_uri: statement.oresmdUri,
                    fixing_date: statement.fixingDate,
                    value: statement.value,
                    reason_code: statement.reasonCode,
                    explanation: statement.explanation,
                }),
            }),
        );
    },

    /** Asks for an authorised fixing to leave force, and answers the request raised. */
    async withdrawPartyFixing(ask: {
        readonly fixingRequestId: string;
        readonly reasonCode: string;
        readonly explanation: string;
    }): Promise<PartyFixingRaised> {
        return partyFixingRaisedSchema.parse(
            await request('/api/party-fixings/withdraw', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    fixing_request_id: ask.fixingRequestId,
                    reason_code: ask.reasonCode,
                    explanation: ask.explanation,
                }),
            }),
        );
    },

    /**
     * The reasons of the fixing category: those a statement may carry, or those
     * a withdrawal may, in display order.
     */
    async fixingReasons(
        act: 'state' | 'withdraw',
    ): Promise<readonly { readonly code: string; readonly description: string }[]> {
        return api.changeReasons('fixing', act);
    },

    /**
     * The reasons of a category: those a new record may carry, or those a
     * withdrawal may, in display order.
     */
    async changeReasons(
        category: string,
        act: 'state' | 'withdraw',
    ): Promise<readonly { readonly code: string; readonly description: string }[]> {
        const answer = z
            .object({
                reasons: z.array(
                    z.object({
                        code: z.string(),
                        description: z.string(),
                        categoryCode: z.string(),
                        appliesToNew: z.boolean(),
                        appliesToDelete: z.boolean(),
                        displayOrder: z.number(),
                    }),
                ),
            })
            .parse(await request('/api/change-reasons', { method: 'GET' }));
        return answer.reasons
            .filter(
                (reason) =>
                    reason.categoryCode === category &&
                    (act === 'state' ? reason.appliesToNew : reason.appliesToDelete),
            )
            .sort((a, b) => a.displayOrder - b.displayOrder)
            .map(({ code, description }) => ({ code, description }));
    },

    /** Every FX and IR fixing series the platform states, with the filters a screen offers. */
    async fixingObservations(filters: {
        readonly assetClass?: string;
        readonly currency?: string;
        readonly source?: string;
    }): Promise<readonly FixingObservation[]> {
        const query = new URLSearchParams();
        if (filters.assetClass !== undefined && filters.assetClass !== '') {
            query.set('asset_class', filters.assetClass);
        }
        if (filters.currency !== undefined && filters.currency !== '') {
            query.set('currency', filters.currency);
        }
        if (filters.source !== undefined && filters.source !== '') {
            query.set('source', filters.source);
        }
        const suffix = query.toString() === '' ? '' : `?${query.toString()}`;
        return fixingObservationsSchema.parse(
            await request(`/api/marketdata/fixing-observations${suffix}`, { method: 'GET' }),
        ).series;
    },

    /**
     * One stored item, named by its oresmd URI. Several providers publish a series of one
     * address: a provider names which, and none answers the first the store lists.
     */
    async fixingSeries(uri: string, provider = ''): Promise<FixingSeries> {
        const query = new URLSearchParams({ uri });
        if (provider !== '') query.set('provider', provider);
        return fixingSeriesSchema.parse(
            await request(`/api/marketdata/fixing-series?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * States one day of a fixing item the platform did not state.
     *
     * The day, its value, the reason code and the explanation travel together. The
     * server writes the day under the party's own source, so every fixing read
     * answers it beside the published and computed ones; its refusal names the day
     * and why, which is what a screen shows.
     */
    async stateFixing(reply: {
        readonly item: string;
        readonly fixingDate: string;
        readonly value: string;
        readonly reasonCode: string;
        readonly commentary: string;
    }): Promise<StatedFixing> {
        return statedFixingSchema.parse(
            await request('/api/marketdata/fixings', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({
                    item: reply.item,
                    provider_code: '',
                    fixing_date: reply.fixingDate,
                    value: reply.value,
                    change_reason_code: reply.reasonCode,
                    change_commentary: reply.commentary,
                }),
            }),
        );
    },

    /** Releases a day the party stated, so the source's value shows again. */
    async clearStatedFixing(item: string, fixingDate: string): Promise<StatedFixing> {
        return statedFixingSchema.parse(
            await request('/api/marketdata/fixings/clear', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({
                    item,
                    provider_code: '',
                    fixing_date: fixingDate,
                }),
            }),
        );
    },

    /** How every feed of a class resolves under its policy; nothing starts. */
    /** A class's calibration, or only the feed that @p configId names when it is given. */
    async calibration(assetClass: string, configId?: string): Promise<Calibration> {
        const query = configId === undefined ? '' : `?configId=${encodeURIComponent(configId)}`;
        return calibrationSchema.parse(
            await request(`/api/synthetic/calibration/${encodeURIComponent(assetClass)}${query}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * Calibrates one feed of a class and stores what moved as a new version of its config.
     * A running feed takes the stored values at its next start.
     */
    async runCalibration(assetClass: string, configId: string): Promise<CalibratedFeed> {
        const reply = z.object({ feeds: z.array(calibratedFeedSchema) }).parse(
            await request(`/api/synthetic/calibration/${encodeURIComponent(assetClass)}/run`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ configId }),
            }),
        );
        const feed = reply.feeds[0];
        if (feed === undefined) {
            throw new Error(`The calibration of ${configId} answered no feed.`);
        }
        return feed;
    },

    /**
     * Approves or rejects a proposed variance calibration with the reviewer's reason. Approving
     * points the pair's GJR-GARCH feeds at it. Only the system tenant may.
     */
    async reviewVarianceCalibration(
        calibrationId: string,
        decision: 'approve' | 'reject',
        reason: string,
    ): Promise<{ state: string; repointedFeeds: readonly string[]; message: string }> {
        return z
            .object({
                state: z.string(),
                repointedFeeds: z.array(z.string()).default([]),
                message: z.string().default(''),
            })
            .parse(
                await request(
                    `/api/synthetic/calibration/variance/${encodeURIComponent(calibrationId)}/review`,
                    {
                        method: 'POST',
                        headers: JSON_HEADERS,
                        body: JSON.stringify({ decision, reason }),
                    },
                ),
            );
    },

    /** States a class's calibration policy. Only the system tenant may. */
    async saveCalibrationPolicy(
        assetClass: string,
        policy: CalibrationPolicyInput,
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/calibration/${encodeURIComponent(assetClass)}/policy`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
                version: policy.version,
                window_days: policy.windowDays,
                allow_inverse: policy.allowInverse,
                fallback_code: policy.fallbackCode,
                provider_order: policy.providerOrder,
            }),
        });
    },

    /** Returns a class to automatic calibration. */
    async resetCalibrationPolicy(
        assetClass: string,
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/calibration/${encodeURIComponent(assetClass)}/policy`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
            }),
        });
    },

    /** Pins one candidate on a feed, as the exception to its class policy. */
    async pinCalibrationItem(
        configId: string,
        pin: { readonly item: string; readonly providerCode: string; readonly windowDays: number },
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/calibration/feeds/${encodeURIComponent(configId)}/pin`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
                item: pin.item,
                provider_code: pin.providerCode,
                window_days: pin.windowDays,
            }),
        });
    },

    /** Clears a feed's own items, so it follows its class policy again. */
    async clearCalibrationPin(
        configId: string,
        intent: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(`/api/synthetic/calibration/feeds/${encodeURIComponent(configId)}/pin`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                intent: { reason_code: intent.reasonCode, commentary: intent.commentary },
            }),
        });
    },

    /** The public publishers, with their terms, their feeds and their fixing series. */
    async publicRates(): Promise<readonly PublicRatesProvider[]> {
        return publicRatesSchema.parse(
            await request('/api/marketdata/public-rates', { method: 'GET' }),
        ).providers;
    },

    /** How far back each public series goes, and how many values it holds. */
    async publicRatesCoverage(): Promise<Readonly<Record<string, SeriesCoverage>>> {
        return publicRatesCoverageSchema.parse(
            await request('/api/marketdata/public-rates/coverage', { method: 'GET' }),
        ).series;
    },

    /** The fixings of up to a dozen series, oldest first. */
    async publicRatesFixings(series: readonly string[]): Promise<PublicRatesFixings> {
        const query = new URLSearchParams({ series: series.join(',') });
        return publicRatesFixingsSchema.parse(
            await request(`/api/marketdata/public-rates/fixings?${query.toString()}`, {
                method: 'GET',
            }),
        ).fixings;
    },

    /**
     * The historical fixings of one publisher as a file, for a range and,
     * when named, one item.
     */
    async downloadPublicRatesFixings(input: {
        readonly publisher: string;
        readonly from: string;
        readonly to: string;
        readonly item?: string;
    }): Promise<ServedFile & { readonly rows: number }> {
        const query = new URLSearchParams({
            publisher: input.publisher,
            from: input.from,
            to: input.to,
        });
        if (input.item !== undefined && input.item !== '') {
            query.set('item', input.item);
        }
        const file = await requestFile(
            `/api/marketdata/public-rates/fixings.csv?${query.toString()}`,
            {
                method: 'GET',
            },
        );
        // The header is one line; every other line is a fixing.
        const rows = Math.max(0, file.content.trimEnd().split('\n').length - 1);
        return { ...file, rows };
    },

    /** Accepts a publisher's terms at the version the person read; the service records who and when. */
    async acceptProviderTerms(code: string, version: number): Promise<void> {
        await request(`/api/marketdata/public-rates/${encodeURIComponent(code)}/accept-terms`, {
            method: 'POST',
            body: JSON.stringify({ version }),
        });
    },

    /**
     * Accepts several publishers' terms, each at the version the person read. One refusal
     * does not stop the others, so each publisher's outcome comes back.
     */
    async acceptProvidersTerms(
        providers: readonly { readonly code: string; readonly version: number }[],
    ): Promise<readonly TermsOutcome[]> {
        const reply = await request('/api/marketdata/public-rates/accept-terms', {
            method: 'POST',
            body: JSON.stringify({ providers }),
        });
        return termsListReplySchema.parse(reply).outcomes;
    },

    /** Withdraws a publisher's acceptance, so it is no longer fetched. */
    async withdrawProviderTerms(code: string): Promise<void> {
        await request(`/api/marketdata/public-rates/${encodeURIComponent(code)}/withdraw-terms`, {
            method: 'POST',
        });
    },

    /** The delivery catalogue: publishers, suppliers, adapters, sessions and feeds. */
    async connectivity(): Promise<Connectivity> {
        return connectivitySchema.parse(
            await request('/api/marketdata/connectivity', { method: 'GET' }),
        );
    },

    /** The providers and the feeds, which are what a subscription and a route choose from. */
    async marketDataCatalogue(): Promise<MarketDataCatalogue> {
        return marketDataCatalogueSchema.parse(
            await request('/api/marketdata/catalogue', { method: 'GET' }),
        );
    },

    /** Adds the session party's subscription to one provider, with the rights it holds. */
    async addSubscription(input: {
        readonly provider_code: string;
        readonly display: boolean;
        readonly non_display: boolean;
        readonly derived: boolean;
    }): Promise<void> {
        await request('/api/marketdata/subscriptions', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Removes the session party's subscription to a provider, at the version it was read at. */
    async removeSubscription(
        providerCode: string,
        input: {
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/marketdata/subscriptions/${encodeURIComponent(providerCode)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                version: input.version,
                reason_code: input.reasonCode,
                commentary: input.commentary,
            }),
        });
    },

    /** Adds the session party's route to one feed, for one publisher. */
    async addRoute(input: {
        readonly publisher_code: string;
        readonly feed_id: string;
    }): Promise<void> {
        await request('/api/marketdata/routes', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Removes the session party's route for a publisher, at the version it was read at. */
    async removeRoute(
        publisherCode: string,
        input: {
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/marketdata/routes/${encodeURIComponent(publisherCode)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                version: input.version,
                reason_code: input.reasonCode,
                commentary: input.commentary,
            }),
        });
    },

    /**
     * The children of one folder, or the roots when none is named, each with the
     * feeds under it at any depth and how many of each kind. The service counts them.
     */
    async feedFolders(parent = ''): Promise<readonly FeedFolder[]> {
        return z
            .object({ folders: z.array(feedFolderSchema) })
            .parse(
                await request(
                    `/api/synthetic/feed-folders?${new URLSearchParams(
                        parent === '' ? {} : { parent },
                    ).toString()}`,
                    { method: 'GET' },
                ),
            ).folders;
    },

    /**
     * A page of the feeds a filter matches, with how many match in all. The service
     * pages and counts, so no screen reads the feeds to count them.
     */
    async folderFeeds(
        filter: FeedFilter,
        page: { readonly offset: number; readonly limit: number },
    ): Promise<{ readonly total: number; readonly feeds: readonly FolderFeed[] }> {
        const query = filterQuery(filter);
        query.set('offset', String(page.offset));
        query.set('limit', String(page.limit));
        return z.object({ total: z.number(), feeds: z.array(folderFeedSchema) }).parse(
            await request(`/api/synthetic/folder-feeds?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** Starts the picked feeds, or the feeds a filter matches, and says what it did. */
    async startSelection(selection: FeedSelection): Promise<{
        readonly message: string;
        readonly started: number;
        readonly alreadyRunning: number;
        readonly skipped: number;
    }> {
        return z
            .object({
                message: z.string(),
                started: z.number(),
                alreadyRunning: z.number(),
                skipped: z.number(),
            })
            .parse(
                await request('/api/synthetic/feed-selection/start', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify(selectionBody(selection)),
                }),
            );
    },

    /** Stops the picked feeds, or the feeds a filter matches, and says what it did. */
    async stopSelection(
        selection: FeedSelection,
    ): Promise<{ readonly message: string; readonly stopped: number }> {
        return z.object({ message: z.string(), stopped: z.number() }).parse(
            await request('/api/synthetic/feed-selection/stop', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(selectionBody(selection)),
            }),
        );
    },

    /**
     * The newest ticks the BFF heard from one feed, oldest first.
     *
     * A tick's `at` is the feed's observation time, which the server holds as a
     * `time_point`, so it is an instant in the wire shape.
     */
    async feedTicks(
        id: string,
        limit: number,
        resource: 'fx-feeds' | 'ir-curve-feeds' = 'fx-feeds',
    ): Promise<{
        readonly sourceName: string;
        readonly ticks: readonly {
            readonly at: WireTimestamp;
            readonly value: number;
            readonly uri: string;
        }[];
    }> {
        return z
            .object({
                sourceName: z.string(),
                ticks: z.array(
                    z.object({
                        at: wireTimestampSchema,
                        value: z.number(),
                        uri: z.string().default(''),
                    }),
                ),
            })
            .parse(
                await request(
                    `/api/synthetic/feeds/${encodeURIComponent(id)}/ticks?${new URLSearchParams({
                        limit: String(limit),
                        resource,
                    }).toString()}`,
                    { method: 'GET' },
                ),
            );
    },

    /**
     * The market-wide arrival factor in force. The factor belongs to the run, so
     * this is one read for the whole screen and not a value of any feed.
     */
    async marketRegime(): Promise<MarketRegime> {
        return marketRegimeSchema.parse(
            await request('/api/synthetic/market-regime', { method: 'GET' }),
        );
    },

    /**
     * Forces the market state, or hands it back to the chain. The answer is the
     * regime the service says is in force after the request, not what was asked.
     */
    async pinMarketRegime(mode: RegimeMode): Promise<MarketRegime> {
        return marketRegimeSchema.parse(
            await request('/api/synthetic/market-regime', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ mode }),
            }),
        );
    },

    /**
     * Sets how the market's pace moves from now on. The answer is the regime the
     * service says is in force after the request; numbers it cannot run on are
     * refused with a message that names the number.
     */
    async setMarketSettings(settings: MarketSettings): Promise<MarketRegime> {
        return marketRegimeSchema.parse(
            await request('/api/synthetic/market-regime/settings', {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(settings),
            }),
        );
    },

    /**
     * The scheduler's decisions over the last window, with its own numbers and
     * every running feed's law: one feed's events and the market's, or all.
     */
    /**
     * The ticks of the last hour by the second, or of the last ten minutes by the tenth, by
     * asset class: what the market's temporal raster folds.
     */
    async marketHistory(resolution: HistoryResolution, seconds?: number): Promise<MarketHistory> {
        const span = seconds === undefined ? '' : `&seconds=${String(seconds)}`;
        return marketHistorySchema.parse(
            await request(`/api/synthetic/market-history?resolution=${resolution}${span}`, {
                method: 'GET',
            }),
        );
    },

    async marketTrace(input: {
        readonly seconds: number;
        readonly source?: string | undefined;
        readonly limit?: number | undefined;
    }): Promise<MarketTrace> {
        const query = new URLSearchParams({ seconds: String(input.seconds) });
        if (input.source !== undefined && input.source !== '') {
            query.set('source', input.source);
        }
        if (input.limit !== undefined) {
            query.set('limit', String(input.limit));
        }
        return marketTraceSchema.parse(
            await request(`/api/synthetic/market-trace?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * When the ticks of every running feed arrived in the last window, one row
     * per feed, oldest first. The rows are the feeds the service says run.
     */
    async feedRaster(input: { readonly seconds: number }): Promise<FeedRaster> {
        return feedRasterSchema.parse(
            await request(
                `/api/synthetic/feed-raster?${new URLSearchParams({
                    seconds: String(input.seconds),
                }).toString()}`,
                { method: 'GET' },
            ),
        );
    },

    /** The materialised days of one calendar in one year. */
    async calendarDays(calendar: string, year: number): Promise<readonly CalendarDay[]> {
        return z
            .object({ days: z.array(calendarDaySchema) })
            .parse(
                await request(
                    `/api/refdata/calendars/${encodeURIComponent(calendar)}/days?year=${String(year)}`,
                    { method: 'GET' },
                ),
            ).days;
    },

    /** Builds the business days of one calendar up to a year; answers the days written. */
    async rebuildCalendar(calendar: string, endYear: number): Promise<number> {
        return z.object({ written: z.int() }).parse(
            await request(`/api/refdata/calendars/${encodeURIComponent(calendar)}/rebuild`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ endYear }),
            }),
        ).written;
    },

    /** The kind's ORE document, written by the server: the files to save and the count of records in them. */
    async oreDocument(resource: string): Promise<OreDocumentResult> {
        return oreDocumentSchema.parse(
            await request(`/api/refdata/${encodeURIComponent(resource)}/ore-document`, {
                method: 'GET',
            }),
        );
    },

    /** What importing an ORE document would do: the counts, the difference and what the system does not know. */
    async previewOreImport(resource: string, content: string): Promise<OrePreview> {
        return orePreviewSchema.parse(
            await request(`/api/refdata/${encodeURIComponent(resource)}/ore-import/preview`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ content }),
            }),
        );
    },

    /** Writes an ORE document with the person's choices and reason. */
    async importOre(
        resource: string,
        body: {
            readonly content: string;
            readonly choices: readonly { readonly iso_code: string; readonly action: string }[];
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<OreImportResult> {
        return oreImportResultSchema.parse(
            await request(`/api/refdata/${encodeURIComponent(resource)}/ore-import`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(body),
            }),
        );
    },

    /**
     * The shared label catalogue: every label, the labels each code domain uses,
     * and the badge each row code of a domain is painted with.
     */
    async labels(): Promise<{
        readonly labels: readonly BadgePresentation[];
        readonly domains: Readonly<Record<string, readonly string[]>>;
        readonly mapped: Readonly<Record<string, Readonly<Record<string, string>>>>;
    }> {
        return z
            .object({
                labels: z.array(badgePresentationSchema),
                domains: z.record(z.string(), z.array(z.string())),
                mapped: z.record(z.string(), z.record(z.string(), z.string())),
            })
            .parse(await request('/api/labels', { method: 'GET' }));
    },

    /** Gives a row a label from the catalogue, or takes it away with null. */
    async setClassificationLabel(
        list: string,
        code: string,
        input: {
            readonly badgeCode: string | null;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(
            `/api/classifications/${encodeURIComponent(list)}/rows/${encodeURIComponent(code)}/label`,
            { method: 'PUT', headers: JSON_HEADERS, body: JSON.stringify(input) },
        );
    },

    /** Every row of one classification list. */
    async classificationRows(list: string): Promise<readonly ClassificationRow[]> {
        return z.object({ rows: z.array(classificationRowSchema) }).parse(
            await request(`/api/classifications/${encodeURIComponent(list)}`, {
                method: 'GET',
            }),
        ).rows;
    },

    /** Adds a row to a classification list. */
    async addClassificationRow(
        list: string,
        input: {
            readonly code: string;
            readonly name: string;
            readonly description: string;
            readonly displayOrder: number | null;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/classifications/${encodeURIComponent(list)}/rows`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Corrects a row, against the version the screen read. */
    async correctClassificationRow(
        list: string,
        code: string,
        input: {
            readonly name: string;
            readonly description: string;
            readonly displayOrder: number | null;
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(
            `/api/classifications/${encodeURIComponent(list)}/rows/${encodeURIComponent(code)}`,
            { method: 'PUT', headers: JSON_HEADERS, body: JSON.stringify(input) },
        );
    },

    /** Writes the new display order of the rows that moved. */
    async reorderClassificationRows(
        list: string,
        input: {
            readonly rows: readonly {
                readonly code: string;
                readonly name: string;
                readonly description: string;
                readonly displayOrder: number;
                readonly version: number;
            }[];
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/classifications/${encodeURIComponent(list)}/order`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Removes a row. Its versions stay in the history. */
    async removeClassificationRow(
        list: string,
        code: string,
        input: { readonly reasonCode: string; readonly commentary: string },
    ): Promise<void> {
        await request(
            `/api/classifications/${encodeURIComponent(list)}/rows/${encodeURIComponent(code)}`,
            { method: 'DELETE', headers: JSON_HEADERS, body: JSON.stringify(input) },
        );
    },

    /**
     * One page of the tenant's sensitivity templates.
     *
     * The search and the order are the server's, so they reach every key and
     * not the page on the screen.
     */
    async sensitivityTemplates(page: {
        readonly offset: number;
        readonly limit: number;
        readonly search: string;
        readonly sort: string;
        readonly descending: boolean;
    }): Promise<{ readonly rows: readonly SensitivityTemplate[]; readonly total: number }> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            search: page.search,
            sort: page.sort,
            descending: page.descending ? 'true' : 'false',
        });
        return z
            .object({ rows: z.array(sensitivityTemplateSchema), total: z.int().nonnegative() })
            .parse(
                await request(`/api/analytics/sensitivity-templates?${query.toString()}`, {
                    method: 'GET',
                }),
            );
    },

    /** The values a template states: the asset classes, and each method with its token. */
    async sensitivityTemplateChoices(): Promise<SensitivityTemplateChoices> {
        return sensitivityTemplateChoicesSchema.parse(
            await request('/api/analytics/sensitivity-templates/choices', { method: 'GET' }),
        );
    },

    /** One sensitivity template, or a 404 that names the code. */
    async sensitivityTemplate(code: string): Promise<SensitivityTemplate> {
        return z.object({ template: sensitivityTemplateSchema }).parse(
            await request(`/api/analytics/sensitivity-templates/${encodeURIComponent(code)}`, {
                method: 'GET',
            }),
        )['template'];
    },

    /** Adds a key. A code the tenant already holds is refused. */
    async addSensitivityTemplate(input: {
        readonly code: string;
        readonly methodCode: string;
        readonly assetClassCode: string | null;
        readonly description: string;
        readonly reasonCode: string;
        readonly commentary: string;
    }): Promise<SensitivityTemplate> {
        return z.object({ template: sensitivityTemplateSchema }).parse(
            await request('/api/analytics/sensitivity-templates', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        )['template'];
    },

    /** Corrects a key against the version the screen read. */
    async correctSensitivityTemplate(
        code: string,
        input: {
            readonly methodCode: string;
            readonly assetClassCode: string | null;
            readonly description: string;
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<SensitivityTemplate> {
        return z.object({ template: sensitivityTemplateSchema }).parse(
            await request(`/api/analytics/sensitivity-templates/${encodeURIComponent(code)}`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        )['template'];
    },

    /** Removes a key, and answers with the row it removed. */
    async removeSensitivityTemplate(
        code: string,
        input: {
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<SensitivityTemplate> {
        return z.object({ removed: sensitivityTemplateSchema }).parse(
            await request(`/api/analytics/sensitivity-templates/${encodeURIComponent(code)}`, {
                method: 'DELETE',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        )['removed'];
    },

    /** Every version of one record, newest first, with what changed in each. */
    async history(entityType: string, entityId: string): Promise<readonly HistoryVersion[]> {
        const query = new URLSearchParams({ entityType, entityId });
        return z
            .object({ versions: z.array(historyVersionSchema) })
            .parse(await request(`/api/history?${query.toString()}`, { method: 'GET' })).versions;
    },

    /**
     * The tenant's published curve sets, with the state each is in.
     *
     * The filters and the pager are the server's, so a page is the page: a
     * screen never filters a page it was given. A candidate and an ended set are
     * drawn only when the caller asks for them.
     */
    async publishedCurves(query: {
        readonly partyId?: string;
        readonly search?: string;
        readonly includeCandidates?: boolean;
        readonly includeEnded?: boolean;
        readonly requestIds?: readonly string[];
        /** The window a publication run published in: half-open, and absent for every instant. */
        readonly publishedFrom?: string;
        readonly publishedTo?: string;
        /** The act whose sets are wanted: one row, so its sets are a join. */
        readonly publicationId?: string;
        /** The sets wanted, by their own ids. None asks for every set. */
        readonly publishIds?: readonly string[];
        readonly offset?: number;
        readonly limit?: number;
    }): Promise<{ readonly sets: readonly PublishedCurveSet[]; readonly total: number }> {
        const answer = z
            .object({
                sets: z.array(publishedCurveSetSchema).default([]),
                shapes: z.array(publishedShapeSchema).default([]),
                total: z.number().default(0),
            })
            .parse(
                await request('/api/curves/published', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        party_id: query.partyId ?? '',
                        search: query.search ?? '',
                        include_candidates: query.includeCandidates ?? false,
                        include_ended: query.includeEnded ?? false,
                        request_id_one_of: query.requestIds ?? [],
                        published_from: query.publishedFrom ?? null,
                        published_to: query.publishedTo ?? null,
                        publication_id: query.publicationId ?? '',
                        publish_id_one_of: query.publishIds ?? [],
                        offset: query.offset ?? 0,
                        limit: query.limit ?? 50,
                    }),
                }),
            );
        return { sets: withShapes(answer.sets, answer.shapes), total: answer.total };
    },

    /**
     * Every latent object of the generator with its state, its values now and a
     * grade for each check. The generator grades, and only a system session
     * reads it.
     */
    async latentMarket(): Promise<LatentMarket> {
        return latentMarketSchema.parse(
            await request('/api/synthetic/latent-market', { method: 'GET' }),
        );
    },

    /**
     * How a currency's derived swaption surface was projected from its history,
     * replayed at a day when one is given. A refused read answers its reason.
     */
    async derivedIrProjection(ccy: string, asOf: string): Promise<DerivedIrProjection> {
        const query = new URLSearchParams({ ccy });
        if (asOf !== '') query.set('asOf', asOf);
        return derivedIrProjectionSchema.parse(
            await request(`/api/synthetic/derived-ir-projection?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    async latentTrace(name: string): Promise<LatentTrace> {
        return latentTraceSchema.parse(
            await request(`/api/synthetic/latent-trace?name=${encodeURIComponent(name)}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * The curves, the ladders and the surfaces in use, the least healthy first,
     * with the counts of the whole set. The counts ignore the health asked for,
     * so a screen states each health beside the one it shows.
     */
    async producedObjects(
        query: {
            readonly partyId?: string;
            readonly assetClass?: ProducedAssetClass;
            readonly kind?: ProducedKind;
            readonly health?: ProducedHealth;
            readonly search?: string;
            readonly offset?: number;
            readonly limit?: number;
        } = {},
    ): Promise<ProducedObjects> {
        return producedObjectsSchema.parse(
            await request('/api/marketdata/produced-objects', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    party_id: query.partyId ?? '',
                    asset_class: query.assetClass ?? '',
                    kind: query.kind ?? '',
                    health: query.health ?? '',
                    search: query.search ?? '',
                    offset: query.offset ?? 0,
                    limit: query.limit ?? 50,
                }),
            }),
        );
    },

    /** The acts of publishing, newest first, and the size of the list. */
    async publications(
        query: {
            readonly offset?: number;
            readonly limit?: number;
            readonly partyId?: string;
            readonly from?: string;
            readonly to?: string;
        } = {},
    ): Promise<{ readonly publications: readonly PublicationAct[]; readonly total: number }> {
        const params = new URLSearchParams({
            offset: String(query.offset ?? 0),
            limit: String(query.limit ?? 50),
        });
        if (query.partyId !== undefined && query.partyId !== '') params.set('party', query.partyId);
        if (query.from !== undefined && query.from !== '') params.set('from', query.from);
        if (query.to !== undefined && query.to !== '') params.set('to', query.to);
        return z
            .object({
                publications: z.array(publicationActSchema).default([]),
                total: z.number().default(0),
            })
            .parse(await request(`/api/publications?${params.toString()}`, { method: 'GET' }));
    },

    /**
     * The party's published volatility surfaces, newest first. The act whose sets
     * are wanted is named by the act page, so one read serves the list and the act.
     */
    async publishedSurfaces(query: {
        readonly partyId?: string;
        readonly search?: string;
        readonly includeEnded?: boolean;
        readonly publicationId?: string;
        /** The sets wanted, by their own ids. None asks for every set. */
        readonly publishIds?: readonly string[];
        readonly offset?: number;
        readonly limit?: number;
    }): Promise<{ readonly surfaces: readonly PublishedSurface[]; readonly total: number }> {
        const answer = z
            .object({
                surfaces: z.array(publishedSurfaceSchema).default([]),
                shapes: z.array(publishedShapeSchema).default([]),
                total: z.number().default(0),
            })
            .parse(
                await request('/api/fx-vol-surfaces/published', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        party_id: query.partyId ?? '',
                        search: query.search ?? '',
                        include_ended: query.includeEnded ?? false,
                        publication_id: query.publicationId ?? '',
                        publish_id_one_of: query.publishIds ?? [],
                        offset: query.offset ?? 0,
                        limit: query.limit ?? 50,
                    }),
                }),
            );
        return { surfaces: withShapes(answer.surfaces, answer.shapes), total: answer.total };
    },

    /** One blueprint's published surface at an as-of, with its grid. */
    async publishedSurface(query: {
        readonly blueprintId: string;
        readonly asOf: string;
        readonly expiry?: string;
        readonly strike?: string;
    }): Promise<PublishedSurfaceGrid> {
        return publishedSurfaceGridSchema.parse(
            await request('/api/fx-vol-surfaces/published-surface', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    blueprint_id: query.blueprintId,
                    as_of: query.asOf,
                    expiry: query.expiry ?? '',
                    strike: query.strike ?? '',
                }),
            }),
        );
    },

    /**
     * The party's published interest rate surfaces, newest first.
     *
     * The filters and the pager are the service's, so a screen never filters a page
     * it was given, and an act of publishing asks for the sets it moved by naming
     * itself.
     */
    async publishedIrSurfaces(query: {
        readonly partyId?: string;
        readonly search?: string;
        readonly includeEnded?: boolean;
        readonly publicationId?: string;
        /** The sets wanted, by their own ids. None asks for every set. */
        readonly publishIds?: readonly string[];
        readonly offset?: number;
        readonly limit?: number;
    }): Promise<{ readonly surfaces: readonly PublishedIrSurface[]; readonly total: number }> {
        const answer = z
            .object({
                surfaces: z.array(publishedIrSurfaceSchema).default([]),
                shapes: z.array(publishedShapeSchema).default([]),
                total: z.number().default(0),
            })
            .parse(
                await request('/api/ir-vol-surfaces/published', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        party_id: query.partyId ?? '',
                        search: query.search ?? '',
                        include_ended: query.includeEnded ?? false,
                        publication_id: query.publicationId ?? '',
                        publish_id_one_of: query.publishIds ?? [],
                        offset: query.offset ?? 0,
                        limit: query.limit ?? 50,
                    }),
                }),
            );
        return { surfaces: withShapes(answer.surfaces, answer.shapes), total: answer.total };
    },

    /**
     * One interest rate blueprint's published surface at an as-of, with its grid.
     *
     * Naming an expiry reads that expiry across the terms and naming a term reads
     * that term across the expiries; naming neither reads the whole cube.
     */
    async publishedIrSurface(query: {
        readonly blueprintId: string;
        readonly asOf: string;
        readonly expiry?: string;
        readonly term?: string;
    }): Promise<PublishedIrSurfaceGrid> {
        return publishedIrSurfaceGridSchema.parse(
            await request('/api/ir-vol-surfaces/published-surface', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    blueprint_id: query.blueprintId,
                    as_of: query.asOf,
                    expiry: query.expiry ?? '',
                    term: query.term ?? '',
                }),
            }),
        );
    },

    /**
     * Takes a published forward set or surface out of use.
     *
     * The kind names which record the id belongs to, because the two kinds are
     * published sets served by one act. The answer states the account and the
     * instant the record now holds, so the screen shows what the record says
     * rather than its own clock.
     */
    async withdrawPublishedSet(request_: {
        readonly kind: 'forward' | 'surface';
        readonly publishId: string;
        readonly reasonCode: string;
        readonly comment?: string;
        readonly approvalRequestId?: string;
    }): Promise<{ readonly withdrawnAt: string; readonly withdrawnBy: string }> {
        const answer = z
            .object({
                publish_id: z.string().default(''),
                withdrawn_at: wireTimestampSchema,
                withdrawn_by: z.string().default(''),
                message: z.string().default(''),
            })
            .parse(
                await request('/api/published-sets/withdraw', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        kind: request_.kind,
                        publish_id: request_.publishId,
                        reason_code: request_.reasonCode,
                        comment: request_.comment ?? '',
                        approval_request_id: request_.approvalRequestId ?? '',
                    }),
                }),
            );
        return { withdrawnAt: answer.withdrawn_at, withdrawnBy: answer.withdrawn_by };
    },

    /** One act of publishing. */
    async publication(id: string): Promise<PublicationAct> {
        return publicationActSchema.parse(
            await request(`/api/publications/${encodeURIComponent(id)}`, { method: 'GET' }),
        );
    },

    /**
     * The session party's published forward set of a pair, at or before an as-of. The server
     * names what a refusal lacks, including a pair the party has not published.
     */
    async fxForwardLadder(query: {
        readonly pairCode: string;
        readonly asOf: string;
    }): Promise<FxForwardLadder> {
        return fxForwardLadderSchema.parse(
            await request('/api/curves/fx-forward-ladder', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ pair_code: query.pairCode, as_of: query.asOf }),
            }),
        );
    },

    /**
     * The instruments of the session party: one entry per instrument, with its
     * axes in draw order and the verdict on each source.
     *
     * A search and a kind filter are the server's to apply, because the name and
     * the kind are facts it states.
     */
    async marketInstruments(query: {
        readonly query?: string;
        readonly kinds?: readonly string[];
        readonly providerCode?: string;
        readonly offset?: number;
        readonly limit?: number;
    }): Promise<InstrumentCatalogue> {
        return instrumentCatalogueSchema.parse(
            await request('/api/market/instruments', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    query: query.query ?? '',
                    kinds: query.kinds ?? [],
                    provider_code: query.providerCode ?? '',
                    offset: query.offset ?? 0,
                    limit: query.limit ?? 200,
                }),
            }),
        );
    },

    /**
     * One currency's rate ladder at an instant, with the server's maturity dates,
     * one quote per provider and the consensus it derives.
     */
    async rateLadder(query: {
        readonly currency: string;
        readonly asOf: string;
        readonly instrumentType?: string;
        readonly forwardStart?: string;
        readonly providers?: readonly string[];
    }): Promise<RateLadder> {
        return rateLadderSchema.parse(
            await request('/api/market/rate-ladder', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    currency: query.currency,
                    instrument_type: query.instrumentType ?? 'discount',
                    forward_start: query.forwardStart ?? '',
                    as_of: query.asOf,
                    providers: query.providers ?? [],
                }),
            }),
        );
    },

    /**
     * One base currency's crosses at an instant, and the instant the server
     * measures their change from.
     */
    async fxMontage(query: {
        readonly baseCurrency: string;
        readonly asOf: string;
        readonly providers?: readonly string[];
    }): Promise<FxMontage> {
        return fxMontageSchema.parse(
            await request('/api/market/fx-montage', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    base_currency: query.baseCurrency,
                    as_of: query.asOf,
                    providers: query.providers ?? [],
                }),
            }),
        );
    },

    /**
     * One curve's conventions, its market pillars and what the bootstrap makes of
     * them, as of an instant.
     */
    async curveAnalytics(query: {
        readonly instrumentId: string;
        readonly asOf: string;
        readonly compareAt?: string | null;
    }): Promise<CurveAnalytics> {
        return curveAnalyticsSchema.parse(
            await request('/api/market/curve-analytics', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    instrument_id: query.instrumentId,
                    as_of: query.asOf,
                    compare_at: query.compareAt ?? null,
                }),
            }),
        );
    },

    /**
     * One curve's last published sets, oldest first, with the pillars each holds.
     *
     * The points travel with the set because a published set is the observations
     * the publish wrote at its own as-of, and the snapshot read serves the market
     * as it stands now.
     */
    async publishedCurveSets(query: {
        readonly seriesId: string;
        readonly limit?: number;
        readonly includeCandidates?: boolean;
    }): Promise<{
        readonly sets: readonly PublishedCurveSet[];
        readonly publishedCount: number;
    }> {
        const answer = z
            .object({
                sets: z.array(publishedCurveSetSchema).default([]),
                published_count: z.number().default(0),
            })
            .parse(
                await request('/api/curves/published-sets', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        series_id: query.seriesId,
                        limit: query.limit ?? 5,
                        include_candidates: query.includeCandidates ?? true,
                    }),
                }),
            );
        return { sets: answer.sets, publishedCount: answer.published_count };
    },

    /**
     * The curve families the session party holds in one currency, or, for an
     * empty currency, only the currencies it holds blueprints in.
     */
    /** Builds a currency's members now; each solved member is stored as a candidate. */
    async buildCurveFamilies(currencyCode: string): Promise<CurveFamilyBuild> {
        return curveFamilyBuildSchema.parse(
            await request('/api/curves/families/build', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ currency_code: currencyCode }),
            }),
        );
    },

    /** Builds a projection as a member of a family in memory; writes nothing. */
    async checkCurveFamilyMember(
        anchorConfigId: string,
        sourceConfigId: string,
    ): Promise<CurveFamilyMemberCheck> {
        return curveFamilyMemberCheckSchema.parse(
            await request('/api/curves/families/check-member', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    anchor_config_id: anchorConfigId,
                    source_config_id: sourceConfigId,
                }),
            }),
        );
    },

    /** Starts the run that adds a projection member to a family. */
    async addCurveFamilyMember(member: {
        readonly anchorConfigId: string;
        readonly sourceConfigId: string;
        readonly name: string;
        readonly commentary: string;
    }): Promise<CurveFamilyMemberAdd> {
        return curveFamilyMemberAddSchema.parse(
            await request('/api/curves/families/add-member', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    anchor_config_id: member.anchorConfigId,
                    source_config_id: member.sourceConfigId,
                    name: member.name,
                    intent: { reason_code: 'system.new_record', commentary: member.commentary },
                }),
            }),
        );
    },

    /** Retires one member's blueprint; refused while a member discounts off it. */
    async removeCurveFamilyMember(
        configId: string,
        intent: { readonly reason_code: string; readonly commentary: string },
    ): Promise<void> {
        await request('/api/curves/families/remove-member', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ config_id: configId, intent }),
        });
    },

    async curveFamilies(currencyCode: string): Promise<CurrencyCurveFamilies> {
        return currencyCurveFamiliesSchema.parse(
            await request('/api/curves/families', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ currency_code: currencyCode }),
            }),
        );
    },

    /**
     * Takes a published set out of use, keeping the reason against the act.
     *
     * The answer states the account and the instant the record now holds, so the
     * screen shows what the record says rather than its own clock.
     */
    async withdrawPublishedCurve(request_: {
        readonly publishId: string;
        readonly reasonCode: string;
        readonly comment?: string;
        readonly approvalRequestId?: string;
    }): Promise<{ readonly withdrawnAt: string; readonly withdrawnBy: string }> {
        const answer = z
            .object({
                withdrawn_at: wireTimestampSchema,
                withdrawn_by: z.string().default(''),
                message: z.string().default(''),
            })
            .parse(
                await request('/api/curves/published/withdraw', {
                    method: 'POST',
                    headers: JSON_HEADERS,
                    body: JSON.stringify({
                        publish_id: request_.publishId,
                        reason_code: request_.reasonCode,
                        comment: request_.comment ?? '',
                        approval_request_id: request_.approvalRequestId ?? '',
                    }),
                }),
            );
        return { withdrawnAt: answer.withdrawn_at, withdrawnBy: answer.withdrawn_by };
    },

    /**
     * One subject's whole story, newest first.
     *
     * The subject is what a screen knows: a person it is looking at, or a
     * request it opened. Which rows make up the story is the server's to
     * decide, so the browser never names an entity type here.
     */
    async timeline(subject: 'person' | 'party' | 'request', id: string): Promise<Timeline> {
        const query = new URLSearchParams({ subject, id });
        const answer = await request(`/api/timeline?${query.toString()}`, { method: 'GET' });
        return timelineSchema.parse(answer);
    },

    /** The tenant's roles, each with the permissions it grants. */
    async roles(): Promise<readonly RoleSummary[]> {
        return z
            .object({ roles: z.array(roleSummarySchema) })
            .parse(await request('/api/roles', { method: 'GET' })).roles;
    },

    /** The roles that could be asked for to hold a permission, less the ones already held. */
    async waysToHold(
        permission: string,
    ): Promise<
        readonly { readonly id: string; readonly name: string; readonly description: string }[]
    > {
        return z
            .object({
                roles: z.array(
                    z.object({ id: z.string(), name: z.string(), description: z.string() }),
                ),
            })
            .parse(
                await request(`/api/me/ways-to-hold?permission=${encodeURIComponent(permission)}`, {
                    method: 'GET',
                }),
            ).roles;
    },

    /** Every permission the platform defines. */
    async permissions(): Promise<readonly PermissionEntry[]> {
        return z
            .object({ permissions: z.array(permissionEntrySchema) })
            .parse(await request('/api/permissions', { method: 'GET' })).permissions;
    },

    /** Creates a role that grants nothing yet, and answers its identifier. */
    async createRole(input: {
        readonly name: string;
        readonly description: string;
    }): Promise<string> {
        return z.object({ id: z.string() }).parse(
            await request('/api/roles', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(input),
            }),
        ).id;
    },

    /** Renames or redescribes a role, against the version the screen read. */
    async updateRole(
        roleId: string,
        input: {
            readonly name: string;
            readonly description: string;
            readonly version: number;
            readonly registrationDefault: boolean;
            readonly requestable: boolean;
        },
    ): Promise<void> {
        await request(`/api/roles/${encodeURIComponent(roleId)}`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
    },

    /** Replaces what a role grants, and answers the codes as stored. */
    async saveRolePermissions(
        roleId: string,
        codes: readonly string[],
        note: string,
    ): Promise<readonly string[]> {
        return z.object({ codes: z.array(z.string()) }).parse(
            await request(`/api/roles/${encodeURIComponent(roleId)}/permissions`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({ codes, note }),
            }),
        ).codes;
    },

    /** Deletes a role by its name. */
    async deleteRole(name: string): Promise<void> {
        await request(`/api/roles/${encodeURIComponent(name)}`, { method: 'DELETE' });
    },

    /**
     * One account by username, or nothing when the tenant has none with it.
     *
     * The caller names a row it has just read out of the list, so the row
     * having gone is an expected answer and not a failure.
     */
    async account(username: string): Promise<Account | null> {
        const answer = z
            .object({ account: accountSchema.nullable() })
            .parse(
                await request(`/api/accounts/${encodeURIComponent(username)}`, { method: 'GET' }),
            );
        return answer.account;
    },

    /**
     * One account's login record, or nothing when it has never signed in.
     *
     * A record is written by signing in, so an account that has never done so
     * has none, and the screen says that rather than showing zeros.
     */
    async loginInfo(accountId: string): Promise<LoginInfo | null> {
        const answer = z.object({ loginInfo: loginInfoSchema.nullable() }).parse(
            await request(`/api/login-info/${encodeURIComponent(accountId)}`, {
                method: 'GET',
            }),
        );
        return answer.loginInfo;
    },

    /** The tenant's login records, one page at a time. */
    async loginInfoPage(page?: { readonly limit: number }): Promise<{
        readonly loginInfo: readonly LoginInfo[];
        readonly totalCount: number;
    }> {
        const query =
            page === undefined
                ? ''
                : `?${new URLSearchParams({ limit: String(page.limit) }).toString()}`;
        return z
            .object({ loginInfo: z.array(loginInfoSchema), totalCount: z.int().nonnegative() })
            .parse(await request(`/api/login-info${query}`, { method: 'GET' }));
    },

    /** The tenant's sessions, one page at a time. */
    async sessions(): Promise<{
        readonly sessions: readonly Session[];
        readonly totalCount: number;
    }> {
        return z
            .object({ sessions: z.array(sessionSchema), totalCount: z.int().nonnegative() })
            .parse(await request('/api/sessions', { method: 'GET' }));
    },

    /** The signed-in person's own open sessions. */
    async mySessions(): Promise<readonly Session[]> {
        const answer = z
            .object({ sessions: z.array(sessionSchema) })
            .parse(await request('/api/me/sessions', { method: 'GET' }));
        return answer.sessions;
    },

    /** The tenant's open sessions, every account's: the administrator's audit. */
    async activeSessions(): Promise<readonly Session[]> {
        const answer = z
            .object({ sessions: z.array(sessionSchema) })
            .parse(await request('/api/sessions/active', { method: 'GET' }));
        return answer.sessions;
    },

    /**
     * One page of the tenant's authentication events, newest first.
     *
     * The period travels as a preset rather than as two instants, because the
     * window is the deployment's to compute: a browser that sent its own times
     * would state a window the deployment never measured.
     */
    async authEvents(query: {
        readonly period: AuditPeriod;
        readonly eventType: string;
        readonly offset: number;
        readonly limit: number;
    }): Promise<readonly AuthEvent[]> {
        const params = new URLSearchParams({
            period: query.period,
            offset: String(query.offset),
            limit: String(query.limit),
        });
        if (query.eventType !== '') {
            params.set('eventType', query.eventType);
        }
        return z
            .object({ events: z.array(authEventSchema) })
            .parse(await request(`/api/auth-events?${params.toString()}`, { method: 'GET' }))
            .events;
    },

    /** One page of the tenant's session statistics, newest day first. */
    async sessionStatistics(query: {
        readonly period: AuditPeriod;
        readonly offset: number;
        readonly limit: number;
    }): Promise<readonly SessionStatisticsRow[]> {
        const params = new URLSearchParams({
            period: query.period,
            offset: String(query.offset),
            limit: String(query.limit),
        });
        return z
            .object({ rows: z.array(sessionStatisticsSchema) })
            .parse(await request(`/api/session-statistics?${params.toString()}`, { method: 'GET' }))
            .rows;
    },

    /** Ends one session of the caller's tenant. */
    async endSession(sessionId: string): Promise<void> {
        await request(`/api/sessions/${encodeURIComponent(sessionId)}/end`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({}),
        });
    },

    /**
     * Locks or unlocks one account.
     *
     * The administrator acts on the account the screen is showing, so the id
     * travels and the server's answer is a refusal the screen renders rather
     * than a list of per-account results it would have to collapse itself.
     */
    async setAccountLocked(accountId: string, locked: boolean): Promise<void> {
        await request(
            `/api/accounts/${encodeURIComponent(accountId)}/${locked ? 'lock' : 'unlock'}`,
            { method: 'POST', headers: JSON_HEADERS },
        );
    },

    async passwordPolicy(): Promise<PasswordPolicy> {
        return passwordPolicySchema.parse(await request('/api/password-policy', { method: 'GET' }));
    },

    /**
     * What the deployment offers somebody who is not in it yet.
     *
     * Asked before the door offers a form, because a deployment that refuses
     * registrations should say so rather than accept a form and refuse it. The
     * answer is a value rather than an error: a closed door is a state the
     * screen renders, and the code beside it says which closure it is.
     */
    async registrationPolicy(): Promise<RegistrationPolicyView> {
        return registrationPolicyViewSchema.parse(
            await request('/api/registration-policy', { method: 'GET' }),
        );
    },

    /**
     * Registers an account.
     *
     * The address the person arrived at is not sent: the BFF forwards the
     * hostname the request was served at, because the tenant is resolved from
     * the address rather than typed into the form.
     */
    async signup(input: SignupRequest): Promise<SignupResult> {
        const payload = await request('/api/signup', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
        return signupResultSchema.parse(payload);
    },

    /**
     * The root legal entities a tenant can be started from, matched against
     * what a person typed.
     *
     * The matching is the read's, because the deployment holds far more
     * entities than one answer can carry: a screen sends the text rather than
     * fetching a page and filtering it here.
     */
    async leiEntities(search: string): Promise<readonly LeiEntityChoice[]> {
        const query = new URLSearchParams({ search });
        const payload = leiEntitiesResponseSchema.parse(
            await request(`/api/lei-entities?${query.toString()}`, { method: 'GET' }),
        );
        return payload.entities;
    },

    /** The starting points a new tenant may be provisioned from. */
    async seedProfiles(): Promise<readonly SeedProfileChoice[]> {
        const payload = seedProfilesResponseSchema.parse(
            await request('/api/seed-profiles', { method: 'GET' }),
        );
        return payload.profiles;
    },

    /**
     * The tenant lifecycle statuses, with the badge each one is painted with.
     *
     * The words are the status's own and the colours are the badge's, so a
     * screen showing a tenant's status reads one list rather than joining two.
     * A status whose badge has left the catalogue carries no colours.
     */
    async tenantStatuses(): Promise<readonly TenantStatus[]> {
        const payload = tenantStatusesResponseSchema.parse(
            await request('/api/tenant-statuses', { method: 'GET' }),
        );
        return payload.statuses;
    },

    /** The tenant types, each with the badge its row names. */
    async tenantTypes(): Promise<readonly TenantType[]> {
        const payload = tenantTypesResponseSchema.parse(
            await request('/api/tenant-types', { method: 'GET' }),
        );
        return payload.types;
    },

    /**
     * The services roster: every expected instance and when it last reported.
     *
     * The BFF marks each row's age from the deployment's clock, so a row's age
     * is the deployment's measurement rather than this browser's subtraction.
     */
    async services(): Promise<readonly ServiceRosterRow[]> {
        const payload = serviceRosterViewSchema.parse(
            await request('/api/operations/services', { method: 'GET' }),
        );
        return payload.rows;
    },

    /**
     * One catalogue entry, with the rows the registry states for it.
     *
     * The catalogue belongs to the deployment, so the read names a service
     * rather than a tenant. A name the catalogue does not carry answers with no
     * service, which the screen states as an unknown service rather than an
     * error.
     */
    async serviceDetails(name: string): Promise<ServiceDetails | null> {
        const payload = serviceDetailsViewSchema.parse(
            await request(`/api/operations/services/details?service=${encodeURIComponent(name)}`, {
                method: 'GET',
            }),
        );
        return payload.service;
    },

    /**
     * Every catalogue entry, enabled or not, ordered by the name a person reads.
     *
     * The list is the screen's way in: it opens on the entries rather than on a
     * name the caller already knows. A disabled entry keeps its row, because the
     * catalogue describes a process the installation chose not to run.
     */
    async serviceCatalogue(): Promise<readonly ServiceSummary[]> {
        const payload = serviceCatalogueViewSchema.parse(
            await request('/api/operations/services/catalogue', { method: 'GET' }),
        );
        return payload.services;
    },

    /**
     * The stores the installation keeps, each with what bounds it, what that
     * bound last did and how large the store is.
     *
     * The server states whether a store is bounded, so the screen never decides
     * it from a policy's presence: a policy whose action the sweep cannot perform
     * reads as a bound and is not one.
     */
    async housekeepingStores(): Promise<StoreBoundsView> {
        return storeBoundsViewSchema.parse(
            await request('/api/operations/housekeeping/stores', { method: 'GET' }),
        );
    },

    /**
     * One store's measurements over a horizon, oldest first, for the plot.
     *
     * The answer states the window it covered, so the plot's axis is the
     * installation's horizon and not this browser's subtraction.
     */
    async housekeepingSamples(storeCode: string, range: StoreRange): Promise<StoreSamplesView> {
        const query = new URLSearchParams({ range });
        return storeSamplesViewSchema.parse(
            await request(
                `/api/operations/housekeeping/stores/${encodeURIComponent(storeCode)}/samples?${query.toString()}`,
                { method: 'GET' },
            ),
        );
    },

    /**
     * The installation's size and the space its host has left, over a horizon.
     *
     * The answer states the window it covered, so a panel that says how fast the
     * disk is filling is stating the deployment's window and not the browser's.
     */
    async housekeepingCapacity(range: StoreRange): Promise<CapacityView> {
        const query = new URLSearchParams({ range });
        return capacityViewSchema.parse(
            await request(`/api/operations/housekeeping/capacity?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * The largest relations the installation holds, with the store that names each.
     *
     * The read starts from the relations, so a table the catalogue does not name
     * answers beside one that it does: that is the question the screen asks.
     */
    async housekeepingTables(
        limit: number,
        range: StoreRange = '7d',
        series = 5,
    ): Promise<LargestRelationsView> {
        const query = new URLSearchParams({ limit: String(limit), range, series: String(series) });
        return largestRelationsViewSchema.parse(
            await request(`/api/operations/housekeeping/tables?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * Changes one store's bound: whether it applies, its period and its cadence.
     *
     * The reason travels with the change so the audit trail names why, and the
     * store's target and action are not sent: the server reads them from the
     * catalogue, and a client that could send them could retarget a bound.
     */
    async saveStoreBound(storeCode: string, write: StoreBoundWrite): Promise<StoreBoundResult> {
        return storeBoundResultSchema.parse(
            await request(
                `/api/operations/housekeeping/stores/${encodeURIComponent(storeCode)}/policy`,
                { method: 'PUT', headers: JSON_HEADERS, body: JSON.stringify(write) },
            ),
        );
    },

    /**
     * The compute grid: the stored counters and the nodes, each with its runner.
     *
     * The BFF joins the host registry onto the node rows and folds each node's
     * runner onto them, so a name and a runner state are the deployment's answer
     * rather than joins this browser makes from pages it would have had to read
     * itself.
     */
    async grid(): Promise<GridView> {
        return gridViewSchema.parse(await request('/api/operations/grid', { method: 'GET' }));
    },

    /**
     * The grid's samples over a range, as columns on one time axis.
     *
     * The range travels as a preset, as the bus and logs ranges do, because the
     * window and the bucket width are the deployment's to compute. The reply
     * holds the grid counters per bucket and one row of buckets per node, and a
     * bucket with no sample says so through its samples column.
     */
    async gridSeries(range: SeriesRange): Promise<GridSeriesView> {
        const query = new URLSearchParams({ range });
        return gridSeriesViewSchema.parse(
            await request(`/api/operations/grid/series?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * Who uses the grid: the work counted by tenant for an operator, and by
     * party for a tenant's administrator.
     *
     * The call names no scope. The server reads the session and decides which
     * rows the caller may count and how to group them.
     */
    async gridUsage(): Promise<GridUsageView> {
        return gridUsageViewSchema.parse(
            await request('/api/operations/grid/usage', { method: 'GET' }),
        );
    },

    /**
     * One page of the batches the session may see, newest first.
     *
     * The call names no tenant and no party. The compute service decides which
     * rows the session may read.
     */
    async gridJobBatches(
        offset: number,
        limit: number,
        filter: { readonly find?: string; readonly status?: string; readonly party?: string } = {},
    ): Promise<BatchPage> {
        const query = new URLSearchParams(pageQuery({ offset, limit }));
        for (const [name, value] of Object.entries(filter)) {
            if (value !== undefined && value !== '') {
                query.set(name, value);
            }
        }
        return batchPageSchema.parse(
            await request(`/api/operations/grid/jobs/batches?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** One page of the workunits of a batch. */
    async gridJobWorkunits(batchId: string, offset: number, limit: number): Promise<WorkunitPage> {
        return workunitPageSchema.parse(
            await request(
                `/api/operations/grid/jobs/batches/${batchId}/workunits?${pageQuery({ offset, limit })}`,
                { method: 'GET' },
            ),
        );
    },

    /** One page of the results of a workunit. */
    async gridJobResults(workunitId: string, offset: number, limit: number): Promise<ResultPage> {
        return resultPageSchema.parse(
            await request(
                `/api/operations/grid/jobs/workunits/${workunitId}/results?${pageQuery({ offset, limit })}`,
                { method: 'GET' },
            ),
        );
    },

    /**
     * One page of the runs that ended with an outcome, newest first.
     *
     * An outcome of 3 reads the runs that failed. The call names no tenant and no party:
     * the compute service decides which runs the session may see.
     */
    async gridJobResultsByOutcome(
        outcome: number,
        offset: number,
        limit: number,
    ): Promise<ResultPage> {
        const query = new URLSearchParams(pageQuery({ offset, limit }));
        query.set('outcome', String(outcome));
        return resultPageSchema.parse(
            await request(`/api/operations/grid/jobs/results?${query.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** One batch by id. */
    async gridJobBatch(id: string): Promise<BatchView> {
        return batchViewSchema.parse(
            await request(`/api/operations/grid/jobs/batches/${id}`, { method: 'GET' }),
        );
    },

    /** One workunit by id. */
    async gridJobWorkunit(id: string): Promise<WorkunitView> {
        return workunitViewSchema.parse(
            await request(`/api/operations/grid/jobs/workunits/${id}`, { method: 'GET' }),
        );
    },

    /** One result by id. */
    async gridJobResult(id: string): Promise<ResultView> {
        return resultViewSchema.parse(
            await request(`/api/operations/grid/jobs/results/${id}`, { method: 'GET' }),
        );
    },

    /** One trade as it stood at one version, which is what a run records. */
    async tradeVersion(id: string, version: number): Promise<unknown | null> {
        const reply = (await request(`/api/trades/${id}/versions/${version}`, {
            method: 'GET',
        })) as { trade?: unknown | null };
        return reply.trade ?? null;
    },

    /**
     * Runs a report definition on demand, and answers the run it created.
     *
     * The definition's concurrency policy decides whether a new run starts, so a
     * refusal is an answer with a reason rather than a failure of the write.
     */
    async reportRunNow(id: string): Promise<string> {
        const reply = (await request(`/api/reporting/reports/${id}/run`, {
            method: 'POST',
            headers: JSON_HEADERS,
        })) as { runId?: string };
        return reply.runId ?? '';
    },

    /**
     * Schedules one report definition, and answers what the operation did.
     *
     * The expression is the schedule the job will fire on, which an on-demand
     * report has none of: giving one is what activates it. A definition that
     * already holds a schedule answers with nothing changed, and a definition of
     * a party the session does not act for is refused in the operation's words.
     */
    async scheduleReport(id: string, scheduleExpression?: string): Promise<ReportScheduleOutcome> {
        return reportScheduleOutcomeSchema.parse(
            await request('/api/reporting/reports/schedule', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    ids: [id],
                    ...(scheduleExpression === undefined
                        ? {}
                        : { schedule_expression: scheduleExpression }),
                }),
            }),
        );
    },

    /** Removes a report definition's schedule, which leaves it on demand. */
    async unscheduleReport(id: string): Promise<ReportScheduleOutcome> {
        return reportScheduleOutcomeSchema.parse(
            await request('/api/reporting/reports/unschedule', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ ids: [id] }),
            }),
        );
    },

    /** The device the reports of a party price on. */
    async partyReportDevice(partyId: string): Promise<ReportDevice> {
        return z
            .object({ device: reportDeviceSchema })
            .parse(await request(`/api/reporting/parties/${partyId}/device`, { method: 'GET' }))
            .device;
    },

    /** Switches the device the next runs of a party price on. */
    async switchPartyReportDevice(partyId: string, device: ReportDevice): Promise<ReportDevice> {
        return z.object({ device: reportDeviceSchema }).parse(
            await request(`/api/reporting/parties/${partyId}/device`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({ device }),
            }),
        ).device;
    },

    /** The runs of one report, newest first. */
    async reportRuns(id: string): Promise<readonly ReportRunRowView[]> {
        // A run list is a stated member, not an array: an answer that leaves it
        // out is a fault and not an empty list, so it is parsed and not defaulted.
        const reply = z
            .object({ runs: z.array(z.unknown()) })
            .parse(await request(`/api/reporting/reports/${id}/runs`, { method: 'GET' }));
        return reply.runs.map((one) => reportRunRowViewSchema.parse(one));
    },

    /** One report run: the state it reached, its batch, and where its output is. */
    async reportRun(id: string): Promise<ReportRunDetailView> {
        return reportRunDetailViewSchema.parse(
            await request(`/api/reporting/runs/${id}`, { method: 'GET' }),
        );
    },

    /** The results of one run, at the level the reader asked for. */
    async reportRunResults(id: string, by: ResultLevel, baseline?: string): Promise<RunResults> {
        const query = new URLSearchParams({ by });
        if (baseline !== undefined && baseline !== '') {
            query.set('baseline', baseline);
        }
        const reply = (await request(`/api/reporting/runs/${id}/results?${query.toString()}`, {
            method: 'GET',
        })) as {
            rows?: readonly unknown[];
            totals?: readonly Money[];
            tradeCount?: number;
            reason?: string;
            recordsComplete?: boolean;
            baseline?: BaselineSummary | null;
        };
        return {
            level: by,
            rows: reply.rows ?? [],
            totals: reply.totals ?? [],
            tradeCount: reply.tradeCount ?? 0,
            reason: resultReasonOf(reply.reason),
            recordsComplete: reply.recordsComplete !== false,
            baseline: reply.baseline ?? null,
        };
    },

    /**
     * The comparison of a diff composite's baseline and candidate, at a level.
     * Two runs that read different inputs are an answer, naming each input.
     */
    async reportRunComparison(
        id: string,
        by: ComparisonLevel,
        tolerance: number,
        onlyMoved: boolean,
        classify = false,
    ): Promise<RunComparisonView> {
        const query = new URLSearchParams({
            by,
            tolerance: String(tolerance),
            only_moved: String(onlyMoved),
        });
        if (classify) query.set('classify', 'true');
        return runComparisonViewSchema.parse(
            await request(
                `/api/reporting/runs/${encodeURIComponent(id)}/comparison?${query.toString()}`,
                { method: 'GET' },
            ),
        );
    },

    /** The sign-off requests raised for a diff composite's comparison, newest first. */
    async reportRunComparisonSignoffs(id: string): Promise<ComparisonSignoffView[]> {
        const payload = await request(
            `/api/reporting/runs/${encodeURIComponent(id)}/comparison/signoffs`,
            { method: 'GET' },
        );
        return comparisonSignoffListSchema.parse(payload).signoffs;
    },

    /**
     * Asks for a diff composite's comparison to be signed off. Only the person
     * who started the composite may ask, and that person cannot decide it.
     */
    async raiseComparisonSignoff(
        id: string,
        reason: string,
        tolerance: number,
    ): Promise<ComparisonSignoffRaised> {
        const payload = await request(
            `/api/reporting/runs/${encodeURIComponent(id)}/comparison/signoff`,
            {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ reason, tolerance }),
            },
        );
        return comparisonSignoffRaisedSchema.parse(payload);
    },

    /** Every file a report run read and wrote, inputs first. */
    async reportRunFiles(id: string): Promise<ReportRunFilesView> {
        return reportRunFilesViewSchema.parse(
            await request(`/api/reporting/runs/${encodeURIComponent(id)}/files`, { method: 'GET' }),
        );
    },

    /** One file of a run, with the ORE file it is and the parameters that name it. */
    async reportRunFileInfo(runId: string, fileId: string): Promise<ReportRunFileInfoView> {
        return reportRunFileInfoViewSchema.parse(
            await request(
                `/api/reporting/runs/${encodeURIComponent(runId)}/files/${encodeURIComponent(fileId)}/info`,
                { method: 'GET' },
            ),
        );
    },

    /** Where an ORE schema is downloaded from, with its includes, at one engine version. */
    oreSchemaUrl(code: string, engineVersion: string): string {
        return `/api/reporting/ore-files/${encodeURIComponent(code)}/schema?version=${encodeURIComponent(engineVersion)}`;
    },

    /** Where one file of a run is downloaded from, by its id in the run's list. */
    reportRunFileUrl(runId: string, fileId: string): string {
        return `/api/reporting/runs/${encodeURIComponent(runId)}/files/${encodeURIComponent(fileId)}`;
    },

    /** The problems a report run recorded, one row each. */
    async reportRunErrors(id: string): Promise<readonly ReportRunErrorView[]> {
        const reply = (await request(`/api/reporting/runs/${id}/errors`, {
            method: 'GET',
        })) as { errors?: readonly unknown[] };
        return (reply.errors ?? []).map((one) => reportRunErrorViewSchema.parse(one));
    },

    /**
     * What a run lost, book by book: the trades it booked, valued and left out,
     * and the trades it left out with the addresses that stopped them.
     */
    async reportRunReadiness(id: string): Promise<readonly ReportBookReadinessView[]> {
        // A stated member, not an array: an answer that leaves the books out is a
        // fault and not a run that valued nothing, so it is parsed and not
        // defaulted, unlike the errors read beside it which defaults to none.
        const reply = z.object({ books: z.array(z.unknown()) }).parse(
            await request(`/api/reporting/runs/${encodeURIComponent(id)}/readiness`, {
                method: 'GET',
            }),
        );
        return reply.books.map((one) => reportBookReadinessViewSchema.parse(one));
    },

    /**
     * What the market makes of this party's trades, at a date.
     *
     * The numbers are the server's: the three counts partition the population and
     * the breaks are derived from the same decision a run records. Naming no book
     * judges the whole population of the party the session acts for, which is the
     * check a person makes after a provisioning. Nothing is written, so the screen
     * asks again whenever it needs to.
     */
    async reportMarketReadiness(asOf?: string): Promise<MarketReadinessView> {
        const query = asOf === undefined || asOf === '' ? '' : `?as_of=${encodeURIComponent(asOf)}`;
        return marketReadinessViewSchema.parse(
            await request(`/api/reporting/market-readiness${query}`, { method: 'GET' }),
        );
    },

    /** One app version with its packages and the other versions of its app. */
    async gridAppVersion(id: string): Promise<AppVersionPageView> {
        return appVersionPageViewSchema.parse(
            await request(`/api/operations/grid/app-versions/${id}`, { method: 'GET' }),
        );
    },

    /**
     * Replaces the release note of an app version.
     *
     * The call states the version the editor read, so a note edited since is refused
     * and not overwritten. The answer is the page as it stands after the write.
     */
    async saveReleaseNote(
        id: string,
        releaseNote: string,
        version: number,
    ): Promise<AppVersionPageView> {
        return appVersionPageViewSchema.parse(
            await request(`/api/operations/grid/app-versions/${id}/release-note`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({ release_note: releaseNote, version }),
            }),
        );
    },

    /**
     * The message bus: the NATS server samples over the chosen range, and one
     * row per stream.
     *
     * The range travels as a preset rather than as two instants, because the
     * window is the deployment's to compute: a browser that sent its own times
     * would state a window the deployment never measured, and the read's range
     * is start-inclusive and end-exclusive.
     */
    async bus(range: BusRange): Promise<BusView> {
        const query = new URLSearchParams({ range });
        return busViewSchema.parse(
            await request(`/api/operations/bus?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * One page of the telemetry logs a filter selects, and the total it matches.
     *
     * The range travels as a preset rather than as two instants, for the same
     * reason the bus range does: the window is the deployment's to compute.
     * Every other filter travels only when the person set it, because an empty
     * one means the filter is off and a value the store cannot match is worse
     * than no filter at all. The services travel as one comma-separated
     * parameter, so every server reads them from one map entry. A drilled
     * window replaces the preset with the two instants the person picked on the
     * chart.
     */
    async logs(query: LogsQuery): Promise<LogsView> {
        const params = new URLSearchParams({
            range: query.range,
            offset: String(query.offset),
            limit: String(query.limit),
        });
        if (query.level !== '') {
            params.set('level', query.level);
        }
        if (query.source !== '') {
            params.set('source', query.source);
        }
        if (query.services.length > 0) {
            params.set('service', query.services.join(','));
        }
        if (query.component !== '') {
            params.set('component', query.component);
        }
        if (query.tag !== '') {
            params.set('tag', query.tag);
        }
        if (query.message !== '') {
            params.set('message', query.message);
        }
        if (query.start !== undefined && query.end !== undefined) {
            params.set('start', query.start);
            params.set('end', query.end);
        }
        return logsViewSchema.parse(
            await request(`/api/operations/logs?${params.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * The entries the same filter selects, counted per time bucket and level.
     *
     * The read is the list's filter without its page, so the chart covers the
     * whole range however far the person has paged. It travels as its own
     * request, so paging through the entries never re-reads the chart.
     */
    async logsHistogram(query: LogsHistogramQuery): Promise<LogsHistogramView> {
        const params = new URLSearchParams({ range: query.range });
        if (query.level !== '') {
            params.set('level', query.level);
        }
        if (query.source !== '') {
            params.set('source', query.source);
        }
        if (query.services.length > 0) {
            params.set('service', query.services.join(','));
        }
        if (query.component !== '') {
            params.set('component', query.component);
        }
        if (query.tag !== '') {
            params.set('tag', query.tag);
        }
        if (query.message !== '') {
            params.set('message', query.message);
        }
        return logsHistogramViewSchema.parse(
            await request(`/api/operations/logs/histogram?${params.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * The tenants this deployment holds.
     *
     * The system tenant is not among them: it is the deployment's own
     * bookkeeping rather than a tenant somebody set up, and the answer has
     * already dropped it.
     */
    async tenants(
        query: {
            readonly search?: string;
            readonly type?: string;
            readonly status?: string;
            readonly includeTest?: boolean;
            readonly sort?: string;
            readonly descending?: boolean;
            readonly offset?: number;
            readonly limit?: number;
        } = {},
    ): Promise<TenantPage> {
        const params = new URLSearchParams();
        for (const key of ['search', 'type', 'status'] as const) {
            const value = query[key];
            if (value !== undefined && value !== '') {
                params.set(key, value);
            }
        }
        if (query.includeTest === true) {
            params.set('includeTest', 'true');
        }
        if (query.sort !== undefined && query.sort !== '') {
            params.set('sort', query.sort);
        }
        if (query.descending === true) {
            params.set('descending', 'true');
        }
        if (query.offset !== undefined) {
            params.set('offset', String(query.offset));
        }
        if (query.limit !== undefined) {
            params.set('limit', String(query.limit));
        }
        const suffix = params.size === 0 ? '' : `?${params.toString()}`;
        return tenantPageSchema.parse(await request(`/api/tenants${suffix}`, { method: 'GET' }));
    },

    /**
     * The state of the deployment's tenants, for the system administrator's
     * home: the counts, what needs attention, the first tenants and the newest
     * setups.
     */
    async overview(): Promise<DeploymentOverview> {
        return deploymentOverviewSchema.parse(await request('/api/overview', { method: 'GET' }));
    },

    /** One page of the parties of the session's own tenant. */
    async parties(query: {
        readonly offset: number;
        readonly limit: number;
        readonly search?: string;
        readonly sort?: string;
        readonly descending?: boolean;
    }): Promise<PartyPage> {
        const params = new URLSearchParams({
            offset: String(query.offset),
            limit: String(query.limit),
        });
        if (query.search !== undefined && query.search !== '') {
            params.set('search', query.search);
        }
        if (query.sort !== undefined && query.sort !== '') {
            params.set('sort', query.sort);
        }
        if (query.descending === true) {
            params.set('descending', 'true');
        }
        return partyPageSchema.parse(
            await request(`/api/parties?${params.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * Removes a tenant. The code is typed again by the person, and the server
     * checks it against the tenant the address names.
     */
    async removeTenant(code: string, confirmCode: string): Promise<void> {
        await request(`/api/tenants/${encodeURIComponent(code)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({ confirmCode }),
        });
    },

    /** One page of a tenant's parties, read inside it from system administration. */
    async tenantParties(
        code: string,
        query: {
            readonly offset: number;
            readonly limit: number;
            readonly search?: string;
            readonly sort?: string;
            readonly descending?: boolean;
        },
    ): Promise<PartyPage> {
        const params = new URLSearchParams({
            offset: String(query.offset),
            limit: String(query.limit),
        });
        if (query.search !== undefined && query.search !== '') {
            params.set('search', query.search);
        }
        if (query.sort !== undefined && query.sort !== '') {
            params.set('sort', query.sort);
        }
        if (query.descending === true) {
            params.set('descending', 'true');
        }
        return partyPageSchema.parse(
            await request(`/api/tenants/${encodeURIComponent(code)}/parties?${params.toString()}`, {
                method: 'GET',
            }),
        );
    },

    /** One page of a tenant's people, read inside it from system administration. */
    async tenantPeople(
        code: string,
        query: { readonly offset: number; readonly limit: number },
    ): Promise<{ readonly accounts: readonly Account[]; readonly totalCount: number }> {
        const params = new URLSearchParams({
            offset: String(query.offset),
            limit: String(query.limit),
        });
        return z
            .object({ accounts: z.array(accountSchema), totalCount: z.int().nonnegative() })
            .parse(
                await request(
                    `/api/tenants/${encodeURIComponent(code)}/people?${params.toString()}`,
                    { method: 'GET' },
                ),
            );
    },

    /** One tenant by its code: the tenant and its setup run. */
    async tenant(code: string): Promise<TenantDetailResponse> {
        return tenantDetailResponseSchema.parse(
            await request(`/api/tenants/${encodeURIComponent(code)}`, { method: 'GET' }),
        );
    },

    /**
     * Creates a tenant from a starting point.
     *
     * The tenant and its administrator exist when this answers, and the run
     * that provisions the rest is followed by the id it carries rather than by
     * waiting here.
     */
    async provisionTenant(input: ProvisionTenantRequest): Promise<ProvisionTenantResult> {
        const payload = await request('/api/provision-tenant', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
        return provisionTenantResultSchema.parse(payload);
    },

    /**
     * Re-scopes the open session to another of the account's parties.
     *
     * A party added during this session is not in the list the login answered
     * with, so the server reads the tenant's parties and states the chosen one
     * in the session rather than taking the caller's word for it.
     */
    async switchParty(partyId: string): Promise<SessionView> {
        const payload = await request('/api/session/switch-party', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ partyId }),
        });
        return sessionViewSchema.parse(payload);
    },

    /**
     * Adds a party to the tenant the person works in.
     *
     * The party exists when this answers, and the run that publishes its data,
     * activates it and joins the person to it is followed by the id it carries.
     */
    async provisionParty(input: ProvisionPartyRequest): Promise<ProvisionPartyResult> {
        const payload = await request('/api/provision-party', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify(input),
        });
        return provisionPartyResultSchema.parse(payload);
    },

    /** The state of a workflow run and of each of its steps. */
    async workflowProgress(instanceId: string): Promise<WorkflowProgress> {
        return workflowProgressSchema.parse(
            await request(`/api/workflow/${encodeURIComponent(instanceId)}`, {
                method: 'GET',
            }),
        );
    },

    /**
     * Resumes a stopped run from the step that failed.
     *
     * A refusal is an answer rather than a failure: a run that has not stopped,
     * or a step it does not hold, is something the person asking can see.
     */
    async retryWorkflow(instanceId: string, stepName = ''): Promise<RetryWorkflowInstanceResult> {
        const payload = await request(`/api/workflow/${encodeURIComponent(instanceId)}/retry`, {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ stepName }),
        });
        return retryWorkflowInstanceResultSchema.parse(payload);
    },

    /**
     * Sets a password of the signed-in account's own.
     *
     * The current password travels with the request, because the account is
     * changing a credential it holds rather than one an administrator issued.
     */
    async changePassword(currentPassword: string, newPassword: string): Promise<void> {
        await request('/api/account/password', {
            method: 'POST',
            headers: JSON_HEADERS,
            body: JSON.stringify({ currentPassword, newPassword }),
        });
    },

    /**
     * Writes the signed-in person's own name, job title and picture.
     *
     * The session names the account, so the body carries no account id. A
     * refusal -- a field a member does not own -- is the answer's result and
     * not a failed call, because the panel has to read its code.
     */
    async saveMyProfile(write: ProfileWrite): Promise<AccountWriteView> {
        return accountWriteViewSchema.parse(
            await request('/api/me/profile', {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(write),
            }),
        );
    },

    /** The signed-in person's own contact record, or nothing when none exists. */
    async myContactInformation(): Promise<AccountContactInformation | null> {
        const view = contactViewSchema.parse(
            await request('/api/me/contact-information', { method: 'GET' }),
        );
        return view.contact;
    },

    /** Writes the signed-in person's own contact record, creating it on the first write. */
    async saveMyContactInformation(write: ContactWrite): Promise<ContactWriteView> {
        return contactWriteViewSchema.parse(
            await request('/api/me/contact-information', {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(write),
            }),
        );
    },

    /**
     * Writes one account's profile fields, as a tenant administrator.
     *
     * The route reads the account and sends the record whole, so the fields
     * this screen does not set are kept. The server refuses a caller without
     * =iam::accounts:update=.
     */
    async saveAccountProfile(username: string, write: ProfileWrite): Promise<void> {
        await request(`/api/accounts/${encodeURIComponent(username)}/profile`, {
            method: 'PUT',
            headers: JSON_HEADERS,
            body: JSON.stringify(write),
        });
    },

    /** One account's contact record, or nothing when none exists. */
    async accountContactInformation(accountId: string): Promise<AccountContactInformation | null> {
        const view = contactViewSchema.parse(
            await request(`/api/accounts/${encodeURIComponent(accountId)}/contact-information`, {
                method: 'GET',
            }),
        );
        return view.contact;
    },

    /**
     * Writes one account's contact record, as a tenant administrator.
     *
     * The version the panel read travels as the claim, so the store refuses a
     * record that moved under the save rather than overwriting it.
     */
    async saveAccountContactInformation(
        accountId: string,
        write: ClaimedContactWrite,
    ): Promise<ContactWriteView> {
        return contactWriteViewSchema.parse(
            await request(`/api/accounts/${encodeURIComponent(accountId)}/contact-information`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify(write),
            }),
        );
    },

    /**
     * Uploads one image and answers its identifier.
     *
     * The upload sets no photo: the identifier rides into the panel's own
     * save. A refused image is the answer's result and not a failed call,
     * because the picker branches on the server's code.
     */
    async uploadImage(mimeType: string, data: string): Promise<ImageUploadView> {
        return imageUploadViewSchema.parse(
            await request('/api/images', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({ mimeType, data }),
            }),
        );
    },

    /** The rule an uploaded image must satisfy, read from the validator that enforces it. */
    async imageUploadPolicy(): Promise<ImageUploadPolicy> {
        return imageUploadPolicyViewSchema.parse(
            await request('/api/image-upload-policy', { method: 'GET' }),
        );
    },

    /**
     * The kinds of cut a person maintains, each with its family's name, the
     * approval kind that signs it and the cuts the party holds of it.
     *
     * The server derives the signed-or-not from the approval kind the type
     * points at, so this side draws the word and derives nothing.
     */
    async cutKinds(page: ServerPage): Promise<CutKindsPage> {
        const query = new URLSearchParams({
            offset: String(page.offset),
            limit: String(page.limit),
            descending: page.descending ? 'true' : 'false',
        });
        if (page.search !== '') {
            query.set('search', page.search);
        }
        if (page.sort !== '') {
            query.set('sort', page.sort);
        }
        return cutKindsPageSchema.parse(
            await request(`/api/reporting/cut-kinds?${query.toString()}`, { method: 'GET' }),
        );
    },

    /** One kind of cut and the cuts the party holds of it. */
    async cutKind(code: string): Promise<CutKindRecord> {
        return cutKindRecordSchema.parse(
            await request(`/api/reporting/cut-kinds/${encodeURIComponent(code)}`, {
                method: 'GET',
            }),
        );
    },

    /** The families, resolution rules and approval kinds a form may name. */
    async cutKindChoices(): Promise<CutKindChoices> {
        return cutKindChoicesSchema.parse(
            await request('/api/reporting/cut-kind-choices', { method: 'GET' }),
        );
    },

    /**
     * Writes the naming and the rules of a kind, and nothing else.
     *
     * The BFF rebuilds the row from the read it makes at write time, so a field
     * the form does not offer keeps its stored value whatever is sent.
     */
    async saveCutKind(
        code: string,
        edit: {
            readonly version: number;
            readonly change: CutKindWrite;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<CutKindRow> {
        return cutKindRowSchema.parse(
            await request(`/api/reporting/cut-kinds/${encodeURIComponent(code)}`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    version: edit.version,
                    change: edit.change,
                    intent: { reason_code: edit.reasonCode, commentary: edit.commentary },
                }),
            }),
        );
    },

    /** Removes a kind no cut was taken under. */
    async removeCutKind(
        code: string,
        removal: {
            readonly version: number;
            readonly reasonCode: string;
            readonly commentary: string;
        },
    ): Promise<void> {
        await request(`/api/reporting/cut-kinds/${encodeURIComponent(code)}`, {
            method: 'DELETE',
            headers: JSON_HEADERS,
            body: JSON.stringify({
                version: removal.version,
                intent: { reason_code: removal.reasonCode, commentary: removal.commentary },
            }),
        });
    },

    /**
     * The cuts the session's party holds, narrowed by a kind, a month, a text in
     * the label and a state.
     *
     * The state and the label arrive derived from the server: both are functions
     * of the facts a cut records, so a screen that derived either would state the
     * rule a second time.
     */
    async cuts(narrow: {
        readonly offset: number;
        readonly limit: number;
        readonly kindCode: string;
        readonly search: string;
        readonly state: string;
    }): Promise<CutsPage> {
        const query = new URLSearchParams({
            offset: String(narrow.offset),
            limit: String(narrow.limit),
        });
        if (narrow.kindCode !== '') {
            query.set('kind_code', narrow.kindCode);
        }
        if (narrow.search !== '') {
            query.set('search', narrow.search);
        }
        if (narrow.state !== '') {
            query.set('state', narrow.state);
        }
        return cutsPageSchema.parse(
            await request(`/api/reporting/cuts?${query.toString()}`, { method: 'GET' }),
        );
    },

    /**
     * The runs that priced from one cut, newest start first.
     *
     * The run records the cut its report's selection resolved to, so this is one
     * read of the runs and one of their states, whatever the cut holds.
     */
    async cutRuns(id: string): Promise<CutRuns> {
        return cutRunsSchema.parse(
            await request(`/api/reporting/cuts/${encodeURIComponent(id)}/runs`, {
                method: 'GET',
            }),
        );
    },

    /** One cut's record: the body, the acts, the gaps and the derived state. */
    async cut(id: string): Promise<CutRecord> {
        return cutRecordSchema.parse(
            await request(`/api/reporting/cuts/${encodeURIComponent(id)}`, { method: 'GET' }),
        );
    },

    /**
     * Assembles the body of a cut, and, unless the call previews, takes it.
     *
     * One call serves the take flow's assembly step and its press, because an
     * assembly computed by a second path is a preview of that path. A body that
     * answers gaps is a successful call: the gaps are what the person reads, and
     * the sentence that refuses a take arrives in `refusal`.
     */
    async takeCut(asked: CutTakeRequest): Promise<CutTake> {
        const body = cutTakeRequestSchema.parse(asked);
        return cutTakeSchema.parse(
            await request('/api/reporting/cuts/take', {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify(body),
            }),
        );
    },
};

export { ApiFailure };

const publicRatesSeriesSchema = z.object({
    id: z.string(),
    oresmd_uri: z.string(),
    base: z.string(),
    quote: z.string(),
});

const publicRatesFeedSchema = z.object({
    id: z.string(),
    name: z.string(),
    service: z.string(),
    provider_key: z.string(),
    is_default: z.boolean(),
    session_code: z.string(),
    supplier_code: z.string(),
    supplier_name: z.string(),
    asset_classes: z.array(z.string()),
});

const publicRatesProviderSchema = z.object({
    code: z.string(),
    version: z.number(),
    name: z.string(),
    kind: z.string(),
    description: z.string(),
    terms_url: z.string(),
    terms_credit: z.string(),
    allows_storage: z.boolean(),
    terms_accepted: z.boolean(),
    terms_accepted_by: z.string(),
    terms_accepted_at: z.string().nullable(),
    feeds: z.array(publicRatesFeedSchema),
    series: z.array(publicRatesSeriesSchema),
});

const publicRatesSchema = z.object({ providers: z.array(publicRatesProviderSchema) });

/** A public publisher: one that releases its rates and feeds them through a session. */
export type PublicRatesProvider = z.infer<typeof publicRatesProviderSchema>;
export type PublicRatesFeed = z.infer<typeof publicRatesFeedSchema>;
export type PublicRatesSeries = z.infer<typeof publicRatesSeriesSchema>;

const publicRatesFixingsSchema = z.object({
    fixings: z.record(z.string(), z.array(z.object({ date: z.string(), value: z.string() }))),
});

/** The fixings of each series asked for, oldest first. */
export type PublicRatesFixings = z.infer<typeof publicRatesFixingsSchema>['fixings'];

const seriesCoverageSchema = z.object({
    first: z.string(),
    last: z.string(),
    count: z.number().int(),
});

const publicRatesCoverageSchema = z.object({
    series: z.record(z.string(), seriesCoverageSchema),
});

/** How far back each series goes, and how many values it holds. */
export type SeriesCoverage = z.infer<typeof seriesCoverageSchema>;

const connectivityPublisherSchema = z.object({
    code: z.string(),
    name: z.string(),
    kind: z.string(),
    description: z.string(),
    terms_url: z.string(),
    terms_credit: z.string(),
    terms_accepted: z.boolean(),
    terms_accepted_by: z.string(),
    terms_accepted_at: z.string().nullable(),
});

const connectivitySupplierSchema = z.object({
    code: z.string(),
    name: z.string(),
    kind: z.string(),
    description: z.string(),
    contract_reference: z.string(),
    support: z.string(),
});

const connectivityAdapterFieldSchema = z.object({
    name: z.string(),
    type: z.string(),
    required: z.boolean(),
    default: z.string(),
});

const connectivityAdapterSchema = z.object({
    code: z.string(),
    name: z.string(),
    module_version: z.string(),
    description: z.string(),
    process: z.string(),
    asset_classes: z.array(z.string()),
    services: z.array(z.string()),
    schema: z.array(connectivityAdapterFieldSchema),
});

const connectivitySessionSchema = z.object({
    code: z.string(),
    name: z.string(),
    supplier_code: z.string(),
    adapter_code: z.string(),
    environment: z.string(),
    endpoint: z.string(),
    credential_ref: z.string(),
    settings: z.record(z.string(), z.unknown()),
    enabled: z.boolean(),
    description: z.string(),
});

const connectivityScopeSchema = z.object({
    asset_class: z.string(),
    item: z.string(),
    vendor_instrument_id: z.string().nullable(),
});

const connectivityRouteSchema = z.object({
    party_id: z.string(),
    publisher_code: z.string(),
    feed_id: z.string(),
});

const connectivityFeedSchema = z.object({
    id: z.string(),
    name: z.string(),
    publisher_code: z.string(),
    session_code: z.string(),
    service: z.string(),
    provider_key: z.string(),
    is_default: z.boolean(),
    description: z.string(),
    scopes: z.array(connectivityScopeSchema),
    routes: z.array(connectivityRouteSchema),
});

const connectivitySchema = z.object({
    publishers: z.array(connectivityPublisherSchema),
    suppliers: z.array(connectivitySupplierSchema),
    adapters: z.array(connectivityAdapterSchema),
    sessions: z.array(connectivitySessionSchema),
    feeds: z.array(connectivityFeedSchema),
});

/** The delivery catalogue the Connectivity screen draws. */
export type Connectivity = z.infer<typeof connectivitySchema>;
export type ConnectivityPublisher = z.infer<typeof connectivityPublisherSchema>;
export type ConnectivitySupplier = z.infer<typeof connectivitySupplierSchema>;
export type ConnectivityAdapter = z.infer<typeof connectivityAdapterSchema>;
export type ConnectivitySession = z.infer<typeof connectivitySessionSchema>;
export type ConnectivityFeed = z.infer<typeof connectivityFeedSchema>;
export type ConnectivityScope = z.infer<typeof connectivityScopeSchema>;

/**
 * One fixing series as the system view lists it: what it fixes, the source its
 * values came from, the value of its latest day and how many days it holds. A
 * series that holds no day has an empty value and no latest day, and it is
 * still a row.
 */
const fixingObservationSchema = z.object({
    series_id: z.string(),
    oresmd_uri: z.string(),
    asset_class: z.string(),
    index_label: z.string(),
    source: z.string(),
    provider_code: z.string(),
    provider_name: z.string().default(''),
    latest_value: z.string(),
    latest_date: z.string().nullable(),
    days: z.number(),
    derivation_kind: z.string().default('OBSERVED'),
});

const fixingObservationsSchema = z.object({
    series: z.array(fixingObservationSchema).default([]),
});

/** One fixing series as the system view lists it. */
export type FixingObservation = z.infer<typeof fixingObservationSchema>;

/**
 * One fixing a party stated, as the fixings manager lists it.
 *
 * The request that states the fixing is its identity. The platform's value of
 * the same day is empty where the platform holds none.
 */
const partyFixingSchema = z.object({
    request_id: z.string().default(''),
    party_id: z.string().default(''),
    oresmd_uri: z.string().default(''),
    asset_class: z.string().default(''),
    fixing_date: z.string().default(''),
    value: z.string().default(''),
    reason_code: z.string().default(''),
    explanation: z.string().default(''),
    stated_by: z.string().default(''),
    stated_at: wireTimestampSchema,
    state: z.string().default(''),
    authorised_at: nullableWireTimestampSchema.optional(),
    /** The request that asks for the fixing to leave force; both empty when none does. */
    withdrawal: z
        .object({
            request_id: z.string().default(''),
            state: z.string().default(''),
        })
        .default({ request_id: '', state: '' }),
    platform_value: z.string().default(''),
    /** The rule that approved the request without a person, or empty. */
    auto_approval_code: z.string().default(''),
    /** Why the platform's value is empty: not_subscribed, or empty. */
    platform_reason: z.string().default(''),
});
const partyFixingsSchema = z.object({
    fixings: z.array(partyFixingSchema).default([]),
});
const partyFixingRaisedSchema = z.object({
    request_id: z.string().default(''),
    state_code: z.string().default(''),
});

export type PartyFixing = z.infer<typeof partyFixingSchema>;
export type PartyFixingRaised = z.infer<typeof partyFixingRaisedSchema>;

/**
 * One series a derived series was made from: a step of the trace of a quote.
 */
const fixingSeriesSourceSchema = z.object({
    series_id: z.string(),
    oresmd_uri: z.string().default(''),
    provider_code: z.string().default(''),
    derivation_kind: z.string().default('OBSERVED'),
    points: z.number().default(0),
});
export type FixingSeriesSource = z.infer<typeof fixingSeriesSourceSchema>;

const fixingSeriesSchema = z.object({
    series: z
        .object({
            id: z.string(),
            oresmd_uri: z.string(),
            provider_code: z.string(),
            version: z.number(),
            derivation_kind: z.string().default('OBSERVED'),
            derivation_config_version: z.int().default(0),
        })
        .nullable(),
    publisher: z.object({ code: z.string(), name: z.string() }).nullable().optional(),
    values: z
        .object({
            first: z.string(),
            last: z.string(),
            count: z.number(),
            rows: z.array(
                z.object({ date: z.string(), value: z.string(), source: z.string().default('') }),
            ),
        })
        .optional(),
    feeds: z
        .array(
            z.object({
                id: z.string(),
                name: z.string(),
                service: z.string(),
                session_code: z.string(),
                environment: z.string().default(''),
                supplier_name: z.string().default(''),
            }),
        )
        .default([]),
    /** The series the last set of points of a derived series was made from. */
    sources: z.array(fixingSeriesSourceSchema).default([]),
    sources_as_of: z.string().nullable().default(null),
    /** False when the read of the sources failed, so an empty list is not an answer. */
    sources_read: z.boolean().default(true),
});

/** One stored item, named by its oresmd URI: the series, its fixings and the feeds that carry it. */
export type FixingSeries = z.infer<typeof fixingSeriesSchema>;

/** What a stated fixing writes back: the day, and what the write did to it. */
const statedFixingSchema = z.object({ day: z.string(), done: z.string() });

export type StatedFixing = z.infer<typeof statedFixingSchema>;
