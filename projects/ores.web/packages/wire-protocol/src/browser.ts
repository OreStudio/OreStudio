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

/**
 * The browser-safe surface of the protocol package.
 *
 * The default entry point pulls in the NATS client and its transport, which
 * reach for Node built-ins. A browser must never load any of that, and the
 * browser also has no business opening a broker connection: the BFF owns it.
 * This entry point therefore re-exports only data, schemas, and limits, and
 * deliberately does not re-export the client, the transport, or the codec.
 */

// Data and schemas.
export { SYSTEM_TENANT_ID, isUuid, uuid } from './primitives.js';
export type { Uuid } from './primitives.js';

export {
    fromWireTimestamp,
    isWireTimestamp,
    nullableWireTimestampSchema,
    toWireDate,
    toWireTimestamp,
    wireInstantOf,
    wireMicros,
    wireMillis,
    wireTimestamp,
    wireTimestampSchema,
} from './time.js';
export type { WireDate, WireTimestamp } from './time.js';

export {
    ACCOUNT_TYPES,
    accountAccessSchema,
    permissionPageSchema,
    rolePageSchema,
    roleHoldersSchema,
    accountContactInformationSchema,
    accountPageSchema,
    accountSignInsSchema,
    accountSchema,
    activePartySchema,
    badgePresentationSchema,
    deploymentOverviewSchema,
    heldRoleSchema,
    partySummarySchema,
    permissionEntrySchema,
    roleSummarySchema,
    classificationListSchema,
    classificationRowSchema,
    classificationShapeSchema,
    historyVersionSchema,
    sensitivityTemplateSchema,
    sensitivityTemplateChoicesSchema,
    tenantDetailResponseSchema,
    tenantDetailSchema,
    tenantPageSchema,
    tenantPartySchema,
    partyPageSchema,
    tenantSetupSchema,
    tenantStatusSchema,
    tenantTypeSchema,
    tenantSummarySchema,
} from './domain.js';
export type {
    Account,
    AccountAccess,
    PermissionArea,
    PermissionPage,
    RolePage,
    RoleHolder,
    RoleHolders,
    RolePageRow,
    PermissionRow,
    AccountContactInformation,
    AccountPage,
    AccountSignIns,
    AccountType,
    ActiveParty,
    BadgePresentation,
    DeploymentOverview,
    HeldRole,
    PartySummary,
    PermissionEntry,
    RoleSummary,
    ClassificationList,
    ClassificationRow,
    ClassificationShape,
    HistoryVersion,
    SensitivityTemplate,
    SensitivityTemplateChoices,
    SetupActivity,
    TenantDetail,
    TenantDetailResponse,
    TenantPage,
    TenantParty,
    PartyPage,
    TenantSetup,
    TenantStatus,
    TenantType,
    TenantSummary,
} from './domain.js';

export {
    apiErrorSchema,
    tenantStatusesResponseSchema,
    tenantTypesResponseSchema,
    bootstrapStatusSchema,
    createAdministratorRequestSchema,
    databaseInfoSchema,
    initialAdministratorSchema,
    loginResultSchema,
    loginSuccessSchema,
    partyChoiceSchema,
    registrationPolicyViewSchema,
    sessionModeSchema,
    sessionViewSchema,
    signupRequestSchema,
    signupResultSchema,
    sseEnvelopeSchema,
    tenantSetupRunSchema,
} from './contracts.js';
export type {
    ApiError,
    TenantStatusesResponse,
    BootstrapStatus,
    CreateAdministratorRequest,
    DatabaseInfo,
    InitialAdministrator,
    LoginResult,
    LoginSuccess,
    PartyChoice,
    RegistrationPolicyView,
    SessionMode,
    SessionView,
    SignupRequest,
    SignupResult,
    TenantSetupRun,
} from './contracts.js';

// One expected service instance and its last report, which the operations
// screens read. It is a generated protocol shape, and the browser surface
// states it rather than making a screen reach through the transport.
export type { ServiceRosterSlot } from './generated/telemetry/protocol/service_samples_protocol.js';

// Subjects, so a browser-side module can name one without importing the
// transport that would know how to reach it.
export { SUBJECTS } from './operations.js';

// The result as a form reads it: the outcome and code, and the field failures
// a profile panel branches on.
export { decidedResultSchema, fieldFailureSchema } from './operations.js';
export type { DecidedResult } from './operations.js';

// The profile screen's answers, as the BFF serves them: the writes' results
// and records, and the contact read. The request shapes ride along so the
// api client can type what it sends.
export {
    accountWriteViewSchema,
    claimedContactWriteSchema,
    contactViewSchema,
    contactWriteSchema,
    contactWriteViewSchema,
    profileWriteSchema,
} from './profile-operations.js';
export type {
    AccountWriteView,
    ClaimedContactWrite,
    ContactView,
    ContactWrite,
    ContactWriteView,
    ProfileWrite,
} from './profile-operations.js';

// The upload and the rule it must satisfy, as the picker reads them.
export { imageUploadPolicyViewSchema, imageUploadViewSchema } from './entities/image.js';
export type { ImageUploadPolicy, ImageUploadView } from './entities/image.js';

// The parties the signed-in member works in, as the Where I work screen reads
// them from the BFF.
export { myPartiesSchema, myPartySchema } from './membership.js';
export type { MyParties, MyParty, ReportingLineWrite } from './membership.js';

// The reporting shape, as the Reporting lines screen reads it from the BFF.
export { reportingTreeNodeSchema, reportingTreeSchema } from './membership.js';
export type { ReportingTree, ReportingTreeNode, ReportingTreeParty } from './membership.js';

// The starting-point read, so the browser parses what the BFF served with the
// definition the server serialised it from.
export { seedProfileChoiceSchema, seedProfilesResponseSchema } from './operations.js';
export type { SeedProfileChoice, SeedProfilesResponse } from './operations.js';

// The legal entities a tenant can be started from, for the search that fills a
// form rather than making somebody type a code they would have to know.
export { leiEntityChoiceSchema, leiEntitiesResponseSchema } from './operations.js';
export type { LeiEntityChoice, LeiEntitiesResponse } from './operations.js';

// The provision request and its answer, parsed by the browser for the same
// reason: the BFF serialised them from these definitions.
export { provisionTenantRequestSchema, provisionTenantResultSchema } from './operations.js';
export type { ProvisionTenantRequest, ProvisionTenantResult } from './operations.js';

// Adding one party of the tenant the person already works in, and the run its
// data is published by. The party row itself is not here: the browser describes
// a party and the BFF places it, so no screen needs the tenant's hierarchy.
export { provisionPartyRequestSchema, provisionPartyResultSchema } from './operations.js';
export type { ProvisionPartyRequest, ProvisionPartyResult } from './operations.js';

// The run a provision starts, which its journey follows by asking again, and
// the retry that resumes it from the step that failed.
export { retryWorkflowInstanceResultSchema, workflowProgressSchema } from './operations.js';
export type {
    RetryWorkflowInstanceResult,
    WorkflowProgress,
    WorkflowStepSummary,
} from './operations.js';

// The rules a password must satisfy, read before anybody has signed in because
// the sign-in screen is where they are shown.
export { passwordPolicySchema } from './operations.js';
export type { PasswordPolicy } from './operations.js';

// The stores the housekeeping screen reads, as the BFF serves them: every store
// the installation keeps, with the bound it carries, what that bound last did
// and how large the store is, and one store's series of measurements. The
// browser parses what the BFF served with the definition the BFF wrote it from,
// and the write is the three numbers a person decided beside the reason for it.
export {
    storeBoundWriteSchema,
    storeBoundResultSchema,
    storeBoundsViewSchema,
    storeSamplesViewSchema,
    capacitySampleSchema,
    capacityViewSchema,
    largestRelationSchema,
    largestRelationsViewSchema,
    relationSizePointSchema,
    STORE_RANGES,
} from './housekeeping.js';
export type {
    StoreBound,
    StoreBoundResult,
    StoreBoundWrite,
    StoreBoundsView,
    CapacitySample,
    CapacityView,
    LargestRelation,
    LargestRelationsView,
    RelationSizePoint,
    StoreRange,
    StoreSample,
    StoreSamplesView,
} from './housekeeping.js';

// The services roster the operations screen reads, as the BFF serves it: one
// row per expected instance, each with the age the BFF marked. The browser
// parses what the BFF served with the definition the BFF wrote it from.
export { serviceRosterViewSchema } from './operations.js';
export type { ServiceRosterRow, ServiceRosterView } from './operations.js';

// The catalogue entry the operations screen reads, as the BFF serves it: one
// entry with its child rows, or no entry when the catalogue does not carry the
// name.
export { serviceDetailsViewSchema } from './operations.js';
export type { ServiceDetails, ServiceDetailsView } from './operations.js';

// The catalogue list the operations screen opens on, as the BFF serves it: one
// row per entry, ordered by the name a person reads.
export { serviceCatalogueViewSchema } from './operations.js';
export type { ServiceCatalogueView, ServiceSummary } from './operations.js';

// The compute grid the operations screen reads, as the BFF serves it: the
// stored counters with their sample time, and one row per node carrying its
// hostname and the runner that reports for it.
export { gridViewSchema, gridNodeRowSchema } from './operations.js';
export type { GridNodeRow, GridView } from './operations.js';
export { SERIES_RANGES, gridSeriesViewSchema, gridUsageViewSchema } from './operations.js';
export type { GridSeriesView, GridUsageGroup, GridUsageView, SeriesRange } from './operations.js';

// The batches, workunits and results the Jobs tab reads, as the BFF serves
// them: a page of rows with the count of everything the read matches.
export {
    batchPageSchema,
    batchViewSchema,
    resultPageSchema,
    resultViewSchema,
    workunitPageSchema,
    workunitViewSchema,
} from './grid-jobs.js';
export type {
    BatchPage,
    BatchView,
    ResultPage,
    ResultView,
    WorkunitPage,
    WorkunitView,
} from './grid-jobs.js';

// The app version page: one build of the compute catalogue with its release note,
// its packages and the other versions of its app.
export { RELEASE_NOTE_MAX, appVersionPageViewSchema } from './grid-app-versions.js';
export type {
    AppVersionPageView,
    AppVersionView,
    PackageView,
    SiblingVersionView,
} from './grid-app-versions.js';

// The report run behind a batch, as the report run page reads it.
export {
    comparisonLevelSchema,
    runComparisonRowViewSchema,
    runComparisonViewSchema,
    classifiedDifferenceViewSchema,
    comparisonSignoffViewSchema,
    comparisonSignoffListSchema,
    comparisonSignoffRaisedSchema,
    runInputDifferenceViewSchema,
    reportRunDetailViewSchema,
    reportRunErrorViewSchema,
    oreFileParameterViewSchema,
    oreFileViewSchema,
    reportRunFileInfoViewSchema,
    reportRunFileNodeViewSchema,
    reportRunFileViewSchema,
    reportRunFilesViewSchema,
    REPORT_DEVICES,
    reportDeviceSchema,
    reportRunRowViewSchema,
    reportBookReadinessViewSchema,
    reportUnvaluedAddressViewSchema,
    reportUnvaluedTradeViewSchema,
    marketReadinessGapViewSchema,
    marketReadinessTradeViewSchema,
    marketReadinessBookViewSchema,
    marketReadinessBreakViewSchema,
    marketReadinessViewSchema,
} from './report-runs.js';
export type {
    ReportRunDetailView,
    ReportRunErrorView,
    OreFileParameterView,
    OreFileView,
    ReportRunFileInfoView,
    ReportRunFileNodeView,
    ReportRunFileView,
    ReportRunFilesView,
    ReportDevice,
    ReportRunRowView,
    ReportBookReadinessView,
    ReportUnvaluedAddressView,
    ReportUnvaluedTradeView,
    MarketReadinessGapView,
    MarketReadinessTradeView,
    MarketReadinessBookView,
    MarketReadinessBreakView,
    MarketReadinessView,
    ComparisonLevel,
    RunComparisonRowView,
    RunComparisonView,
    ClassifiedDifferenceView,
    ComparisonSignoffView,
    ComparisonSignoffRaised,
    RunInputDifferenceView,
} from './report-runs.js';

// The message bus the operations screen reads, as the BFF serves it: the NATS
// server samples and one row per stream, each the newest sample of the range.
export { busViewSchema } from './operations.js';
export type { BusView } from './operations.js';

// The telemetry logs the operations screen reads, as the BFF serves them: one
// page of entries, the total the filter matches, the limit and offset that
// produced the page, and the histogram that counts the same filter per bucket
// and level.
export { logsHistogramViewSchema, logsViewSchema } from './operations.js';
export type { LogsHistogramView, LogsView } from './operations.js';

// The login record a credentials screen reads. It carries no credential
// column, so nothing secret travels with it.
export { loginInfoPageSchema, loginInfoSchema } from './domain.js';
export type { LoginInfo, LoginInfoPage } from './domain.js';

// The sessions the audit screen reads: one page of every session, and the open
// ones on their own. A null endTime is what makes a row open.
export { sessionPageSchema, sessionSchema } from './domain.js';
export type { Session, SessionPage } from './domain.js';

// The authentication events and the session statistics the audit screen reads.
// An event's account and session are text: a failed login carries no account,
// only the username it was tried for.
export { authEventSchema, sessionStatisticsSchema } from './domain.js';
export type { AuthEvent, SessionStatisticsRow } from './domain.js';

// What a request proposes and what running it again says, as the BFF answers.
export {
    bookPreviewViewSchema,
    bookRaiseViewSchema,
    requestChangesViewSchema,
    requestChecksViewSchema,
} from './request-changes.js';
export type {
    BookLineInput,
    PortfolioLineInput,
    BookPreview,
    BookRaise,
    RequestChange,
    RequestCheck,
    RequestChecks,
    RequestFieldChange,
} from './request-changes.js';

// The inbox: the requests screen, the requests queue and the notification
// bell. The BFF drives the transports, so the browser receives only the
// answers these schemas describe, the operations that name them, and the
// subjects, so a browser-side module can name one without importing the
// transport that would know how to reach it.
export {
    INBOX_JOIN_SUBJECTS,
    INBOX_SUBJECTS,
    askForRoles,
    clearNotifications,
    decideRequest,
    inboxNotificationPageSchema,
    inboxNotificationViewSchema,
    inboxPageSchema,
    inboxPublishedSubjectSchema,
    inboxRequestDecisionViewSchema,
    inboxRequestPageSchema,
    inboxRequestPartViewSchema,
    inboxRequestQueueSchema,
    inboxRequestRoleViewSchema,
    inboxRequestStorySchema,
    inboxRequestViewSchema,
    inboxStoryEventSchema,
    inboxStoryFieldSchema,
    markNotificationsRead,
    readMyNotifications,
    readMyRequests,
    readRequest,
    readRequestQueue,
    readRequestStory,
    readUnreadNotificationCount,
    withdrawRequest,
} from './inbox.js';
export type {
    InboxNotificationView,
    InboxPage,
    InboxPublishedSubject,
    InboxRequestDecisionView,
    InboxRequestPartView,
    InboxRequestQueue,
    InboxRequestedRole,
    InboxRequestRoleView,
    InboxRequestStory,
    InboxRequestView,
    InboxStoryEvent,
    InboxStoryField,
    RequestViewer,
} from './inbox.js';

// The timeline the browser parses: the entries, and what the stream cannot show.
export {
    TIMELINE_PROVENANCE_FIELDS,
    fieldValue,
    orderTimeline,
    recordEvents,
    timelineEventSchema,
    timelineFieldSchema,
    timelineGapSchema,
    timelineSchema,
} from './timeline.js';
export type { Timeline, TimelineEvent, TimelineField, TimelineGap } from './timeline.js';

// The cuts: the kinds of cut a person maintains, and the cuts a party holds.
export {
    CUT_STATE_WORDS,
    cutBodySchema,
    cutGapSchema,
    cutKindChoicesSchema,
    cutKindRecordSchema,
    cutKindRowSchema,
    cutKindWriteSchema,
    cutKindsPageSchema,
    cutApprovalDetailSchema,
    cutBodyPartSchema,
    cutRecordSchema,
    cutRowSchema,
    cutRunsSchema,
    cutRunSchema,
    cutStateWordSchema,
    cutTakeRequestSchema,
    cutTakeSchema,
    cutsPageSchema,
} from './cuts.js';
export type {
    CutApprovalDetail,
    CutBody,
    CutBodyPart,
    CutGap,
    CutKindChoices,
    CutKindRecord,
    CutKindRow,
    CutKindWrite,
    CutKindsPage,
    CutRecord,
    CutRow,
    CutRuns,
    CutRun,
    CutStateWord,
    CutTake,
    CutTakeRequest,
    CutsPage,
} from './cuts.js';

// The reports a party runs: a definition composed with its latest run.
export {
    REPORT_HEALTH_WORDS,
    configurationDetailSchema,
    reportConfigurationBindingSchema,
    reportConfigurationBindingsSchema,
    reportDefinitionViewSchema,
    reportDetailSchema,
    reportHealthTallySchema,
    reportHealthWordSchema,
    reportIdReplySchema,
    reportNameChoiceSchema,
    reportNameChoicesSchema,
    reportRowViewSchema,
    reportRunViewSchema,
    reportScheduleOutcomeSchema,
    reportUnreadSchema,
    reportsPageSchema,
} from './reporting.js';
export type {
    ConfigurationDetail,
    ReportConfigurationBinding,
    ReportConfigurationBindings,
    ReportDefinitionView,
    ReportDetail,
    ReportHealthTally,
    ReportHealthWord,
    ReportId,
    ReportNameChoice,
    ReportNameChoices,
    ReportRowView,
    ReportRunView,
    ReportScheduleOutcome,
    ReportUnread,
    ReportsPage,
} from './reporting.js';
