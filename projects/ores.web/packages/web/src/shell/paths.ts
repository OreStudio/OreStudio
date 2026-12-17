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
 * The address of every screen that belongs to an area, in one place.
 *
 * A screen is under the address of its area, so the address and the breadcrumb
 * say the same thing. See the Menu structure page for the area of each screen.
 * No screen writes its own address as text: it asks this table, so moving a
 * screen is one change.
 */
export const PATHS = {
    refdata: '/refdata',
    calendars: '/refdata/calendars',
    counterparties: '/refdata/counterparties',
    books: '/refdata/books',
    trading: '/trading',
    blotter: '/trading/blotter',
    trades: '/trading/trades',
    newTrade: '/trading/trades/new',
    structures: '/trading/structures',
    groupStructures: '/trading/structures/group',
    parties: '/refdata/parties',
    newParty: '/refdata/parties/new',
    onboardCounterparty: '/refdata/counterparties/onboard',
    bookStructure: '/refdata/books/structure',
    portfolios: '/refdata/portfolios',
    portfolioTree: '/refdata/portfolio-tree',
    conventions: '/refdata/conventions',
    conventionAuthoring: '/refdata/conventions/define',
    tenors: '/refdata/tenors',
    tenorAuthoring: '/refdata/tenors/author',
    organisation: '/organisation',
    people: '/organisation/people',
    hierarchy: '/organisation/hierarchy',
    roles: '/organisation/roles',
    rescue: '/organisation/rescue',
    operations: '/operations',
    serviceCatalogue: '/operations/services/catalogue',
    signIns: '/operations/sign-ins',
    agentGrants: '/operations/agent-grants',
    marketDataFeeds: '/operations/market-data-feeds',
    housekeeping: '/operations/housekeeping',
    housekeepingTables: '/operations/housekeeping/tables',
    housekeepingCapacity: '/operations/housekeeping/capacity',
    authorisationQueue: '/operations/authorisation-queue',
    fixingsManager: '/operations/fixings-manager',
    synthetic: '/market-data/synthetic',
    publishedCurves: '/market-data/published-curves',
    publications: '/market-data/publications',
    publishedSurfaces: '/market-data/published-surfaces',
    publishedIrSurfaces: '/market-data/published-ir-surfaces',
    fxForwards: '/market-data/fx-forwards',
    curveBlueprints: '/market-data/curve-blueprints',
    curveFamilies: '/market-data/curve-families',
    subscriptions: '/market-data/subscriptions',
    connectivity: '/market-data/connectivity',
    identityShapes: '/market-data/identity-shapes',
    fixingSeries: '/market-data/fixings',
    fixingObservations: '/market-data/fixing-observations',
    instruments: '/market-data/instruments',
    rateLadder: '/market-data/rate-ladder',
    fxMontage: '/market-data/fx-montage',
    quotes: '/market-data/quotes',
    marketReadiness: '/market-data/readiness',
    marketHealth: '/market-data/health',
    curveAnalytics: '/market-data/curve-analytics',
    publicRates: '/market-data/public-rates',
    calibration: '/market-data/calibration',
    fxFeed: '/market-data/synthetic/fx',
    irFeed: '/market-data/synthetic/ir',
    volFeed: '/market-data/synthetic/vol',
    volView: '/market-data/synthetic/view',
    volContributor: '/market-data/synthetic/vol-contributors',
    latentObject: '/market-data/synthetic/latent',
    reporting: '/reporting',
    reports: '/reporting/reports',
    configurations: '/reporting/configurations',
    pricingEngines: '/reporting/pricing-engines',
    pricingEngineAuthoring: '/reporting/pricing-engines/author',
    engineSettings: '/reporting/engine-settings',
    curveConfigurations: '/reporting/curve-configurations',
    sensitivityTemplates: '/reporting/sensitivity-templates',
    cuts: '/reporting/cuts',
    cutTypes: '/refdata/cut-types',
    dataQuality: '/data-quality',
    dataQualityCoverage: '/data-quality/coverage',
    dataQualityDatasets: '/data-quality/datasets',
    dataQualityPublish: '/data-quality/publish',
    dataQualityPublications: '/data-quality/publications',
    secrets: '/operations/secrets',
    secretsConsumers: '/operations/secrets/consumers',
} as const;

/** The address of one secret's record page, under the list. */
export function secretPath(name: string): string {
    return `${PATHS.secrets}/${encodeURIComponent(name)}`;
}

/**
 * The address of one folder of the vault, as the list shows it.
 *
 * A secret's name is a path, so the list is a namespace and the folder is the
 * address: `vendor/bloomberg/` is a folder and `vendor/bloomberg` is a name. The
 * root is no path at all.
 */
export function secretsPath(folder = ''): string {
    return folder === '' ? PATHS.secrets : `${PATHS.secrets}?path=${encodeURIComponent(folder)}`;
}

/** The address of the coverage screen, which names the bundles a tenant holds. */
export function coveragePath(): string {
    return PATHS.dataQualityCoverage;
}

/**
 * The address of one bundle's publish: the run a person reads before it happens.
 *
 * The bundle is the only thing the address states. The step, the choices and the
 * instance are the screen's own query, because they are what a person chose and
 * not what they asked to open.
 */
export function bundlePublishPath(bundleCode: string): string {
    return `${PATHS.dataQualityPublish}/${encodeURIComponent(bundleCode)}`;
}

/**
 * The address of one run: the log's rows that share an instance, and what each of
 * them wrote.
 *
 * A run has a page of its own because it has an identity: the instance is what
 * names it, and it is the same address wherever the run is met — from the history,
 * from a dataset's publication row, or from the end of the rail that started it.
 */
export function publicationRunPath(instanceId: string): string {
    return `${PATHS.dataQualityPublications}/${encodeURIComponent(instanceId)}`;
}

/** The address of one dataset's page, under the coverage area. */
export function datasetPath(code: string): string {
    return `${PATHS.dataQualityDatasets}/${encodeURIComponent(code)}`;
}

/** The address of one asset class's calibration list. */
export function calibrationPath(assetClass: string): string {
    return `${PATHS.calibration}/${encodeURIComponent(assetClass)}`;
}

/** The address of one feed's calibration record. */
export function calibrationFeedPath(assetClass: string, configId: string): string {
    return `${calibrationPath(assetClass)}/feeds/${encodeURIComponent(configId)}`;
}

/** The address of one asset class's calibration policy. */
export function calibrationPolicyPath(assetClass: string): string {
    return `${calibrationPath(assetClass)}/policy`;
}

/** The address of one public publisher's record. */
export function publicRatesPublisherPath(code: string): string {
    return `${PATHS.publicRates}/${encodeURIComponent(code)}`;
}

/** The address of the documents of one convention kind. */
export function conventionPath(family: string): string {
    return `${PATHS.conventions}/${encodeURIComponent(family)}`;
}

/**
 * The address of one curve blueprint's record page.
 *
 * A blueprint's key is a UUID and it has no name of its own, so the address
 * carries the id and the page names the record by the series it publishes into.
 */
export function curveBlueprintPath(id?: string): string {
    return id === undefined || id === ''
        ? PATHS.curveBlueprints
        : `${PATHS.curveBlueprints}/${encodeURIComponent(id)}`;
}

/** The address of one convention's record page: its id within its family, and the party that holds it. */
export function conventionDocumentPath(family: string, id: string, party?: string): string {
    const query = party === undefined || party === '' ? '' : `?party=${encodeURIComponent(party)}`;
    return `${conventionPath(family)}/${encodeURIComponent(id)}${query}`;
}

/**
 * The address of one published curve's record: the curve it names and the party
 * the set belongs to.
 *
 * The curve is the curve id its output series carries, and the party is the
 * short code a person reads, because the same curve id in two parties is two
 * curves. The tab and the as-of are the page's own parameters, so leaving them
 * out opens the record on its details.
 */
/**
 * The address of one act of publishing: the row a firing wrote, which names every
 * set it moved.
 */
export function publicationPath(id: string): string {
    return `${PATHS.publications}/${encodeURIComponent(id)}`;
}

/**
 * The address of one published surface: the blueprint it was fitted from and the
 * market as-of it was built at. Two publishes of one blueprint are told apart by
 * their as-of, so both are in the path.
 */
export function publishedSurfacePath(blueprintId: string, asOf: string): string {
    return `${PATHS.publishedSurfaces}/${encodeURIComponent(blueprintId)}/${encodeURIComponent(asOf)}`;
}

/**
 * The address of one published interest rate surface: the blueprint it was fitted
 * from and the market as-of it was built at, as the FX one is.
 */
export function publishedIrSurfacePath(blueprintId: string, asOf: string): string {
    return `${PATHS.publishedIrSurfaces}/${encodeURIComponent(blueprintId)}/${encodeURIComponent(asOf)}`;
}

/**
 * The address of the screen that resolves the findings of a blueprint's interest
 * rate surface, opened at an as-of when one is named.
 */
export function surfaceResolutionPath(blueprintId: string, asOf?: string): string {
    const query = asOf === undefined || asOf === '' ? '' : `?as_of=${encodeURIComponent(asOf)}`;
    return `${PATHS.publishedIrSurfaces}/${encodeURIComponent(blueprintId)}/resolve${query}`;
}

export function publishedCurvePath(curve: string, party?: string): string {
    const query = party === undefined || party === '' ? '' : `?party=${encodeURIComponent(party)}`;
    return `${PATHS.publishedCurves}/${encodeURIComponent(curve)}${query}`;
}

/**
 * The address of one published curve's comparison, at the as-of a request names.
 *
 * This is the door a decider takes from the queue: the record opens on the tab
 * that shows what the candidate changes, and no second screen holds the same
 * comparison.
 */
export function publishedCurveComparisonPath(curve: string, party: string, asOf: string): string {
    const query = new URLSearchParams({ party, tab: 'compare' });
    if (asOf !== '') query.set('asof', asOf);
    return `${PATHS.publishedCurves}/${encodeURIComponent(curve)}?${query.toString()}`;
}

/** The address of one person's page. */
export function personPath(username: string): string {
    return `${PATHS.people}/${encodeURIComponent(username)}`;
}

/** The page a waiting sign-up is decided on, which belongs to the person. */
export function signOffPath(username: string): string {
    return `${personPath(username)}/sign-off`;
}

/** The address of one role's page. */
export function rolePath(roleId: string): string {
    return `${PATHS.roles}/${encodeURIComponent(roleId)}`;
}

/** The node list narrowed to the nodes that run on one machine. */
export function gridMachinePath(machine: string): string {
    return `/operations/grid?tab=nodes&machine=${encodeURIComponent(machine)}`;
}

/** The address of the page of one job: the workunit and the runs of it. */
export function gridJobPath(workunitId: string): string {
    return `/operations/grid/jobs/${encodeURIComponent(workunitId)}`;
}

/** The address of the Jobs tab with a batch open and selected. */
export function gridBatchPath(batchId: string): string {
    const query = new URLSearchParams({ tab: 'jobs', open: batchId, sel: `batch:${batchId}` });
    return `/operations/grid?${query.toString()}`;
}

/** The address of the page of one app version of the compute catalogue. */
export function gridAppVersionPath(appVersionId: string): string {
    return `/operations/grid/app-versions/${encodeURIComponent(appVersionId)}`;
}

/** The address of the page of one compute node. */
export function gridNodePath(hostId: string): string {
    return `/operations/grid/nodes/${encodeURIComponent(hostId)}`;
}

/** The page of one structure, named by its reference so a link carries what a person reads. */
export function structurePath(reference: string): string {
    return `${PATHS.structures}/${encodeURIComponent(reference)}`;
}

/** The page of one authorisation request: the deal and the decision it awaits. */
export function authorisationRequestPath(requestId: string): string {
    return `${PATHS.authorisationQueue}/${encodeURIComponent(requestId)}`;
}

/** The page of one store the installation keeps, named by its catalogue code. */
export function housekeepingStorePath(code: string): string {
    return `${PATHS.housekeeping}/${encodeURIComponent(code)}`;
}

/** The page of one trade. */
export function tradePath(id: string): string {
    return `/trading/trades/${encodeURIComponent(id)}`;
}

/** The page of one book. */
export function bookPath(id: string): string {
    return `/refdata/books/${encodeURIComponent(id)}`;
}

/** The page of one portfolio. */
export function portfolioPath(id: string): string {
    return `/refdata/portfolios/${encodeURIComponent(id)}`;
}

/** The page of one counterparty. */
export function counterpartyPath(id: string): string {
    return `/refdata/counterparties/${encodeURIComponent(id)}`;
}

/** The reporting area's page for one run. */
export function reportRunPath(reportInstanceId: string): string {
    return `/reporting/runs/${encodeURIComponent(reportInstanceId)}`;
}

/** The page of one file a run read or wrote, by its id in the run's list of files. */
export function reportRunFilePath(reportInstanceId: string, fileId: string): string {
    return `${reportRunPath(reportInstanceId)}/files/${encodeURIComponent(fileId)}`;
}

export function reportPath(id: string): string {
    return `${PATHS.reports}/${encodeURIComponent(id)}`;
}

/** The address of one pricing engine configuration's page. */
export function pricingEnginePath(id: string): string {
    return `${PATHS.pricingEngines}/${encodeURIComponent(id)}`;
}

/** The address of one engine settings configuration's page. */
export function engineSettingsPath(id: string): string {
    return `${PATHS.engineSettings}/${encodeURIComponent(id)}`;
}

/** The address of one cut's record page. */
export function cutPath(id: string): string {
    return `${PATHS.cuts}/${encodeURIComponent(id)}`;
}

/**
 * The address of the take flow: the kind and the instant, the body, the press.
 *
 * A take offered for one occasion — a refused body's *Take it again* — states
 * the kind, the scope and the centre it would fix, so the flow opens on the
 * occasion that failed rather than on an empty first step.
 */
export function takeCutPath(again?: {
    readonly kindCode: string;
    readonly scopeCode: string;
    readonly centreCode: string;
}): string {
    const base = `${PATHS.cuts}/take`;
    if (again === undefined) {
        return base;
    }
    const query = new URLSearchParams({
        kind: again.kindCode,
        scope: again.scopeCode,
        centre: again.centreCode,
    });
    return `${base}?${query.toString()}`;
}

/**
 * The address of one approval request: the inbox's record of the ask, the wait
 * and the decision.
 *
 * A cut's page names the request its take raised, and the request's own page is
 * where a decider answers it, so the cut links there and copies nothing.
 */
export function requestPath(id: string): string {
    return `/requests/${encodeURIComponent(id)}`;
}

/** The address of one kind of cut's page, by its code. */
export function cutTypePath(code: string): string {
    return `${PATHS.cutTypes}/${encodeURIComponent(code)}`;
}

/** The address of one curve configuration's page, by the report configuration it fills. */
export function curveConfigurationPath(configurationId: string): string {
    return `${PATHS.curveConfigurations}/${encodeURIComponent(configurationId)}`;
}

/** The address of one sensitivity template's page. */
export function sensitivityTemplatePath(code: string): string {
    return `${PATHS.sensitivityTemplates}/${encodeURIComponent(code)}`;
}

/** The address of one report configuration's page. */
export function configurationPath(id: string): string {
    return `${PATHS.configurations}/${encodeURIComponent(id)}`;
}

/** The address of the rescue screen for one account. */
export function rescuePath(username: string): string {
    return `${PATHS.rescue}?username=${encodeURIComponent(username)}`;
}

/**
 * The addresses screens had before they moved under their area, and where each
 * one goes now. A saved link and a notification that names an earlier address
 * still arrive. A `:name` in the target is filled from the same name in the
 * earlier address.
 */
export const MOVED: readonly (readonly [from: string, to: string])[] = [
    ['/parties', PATHS.parties],
    ['/parties/new', PATHS.newParty],
    ['/counterparties/onboard', PATHS.onboardCounterparty],
    ['/books/structure', PATHS.bookStructure],
    ['/conventions', PATHS.conventions],
    ['/staff', PATHS.people],
    ['/people', PATHS.people],
    ['/people/:username', `${PATHS.people}/:username`],
    ['/hierarchy', PATHS.hierarchy],
    ['/reporting-lines', PATHS.hierarchy],
    ['/roles', PATHS.roles],
    ['/roles/:roleId', `${PATHS.roles}/:roleId`],
    ['/rescue', PATHS.rescue],
    ['/audit', PATHS.signIns],
    ['/reporting/:name', `${PATHS.reports}/:name`],
];

/**
 * The fixing series page of one item, named by its oresmd URI.
 *
 * The page titles itself with the name the list gave the item, so a reader who
 * arrives from a list keeps the name they clicked; the name is carried in the
 * address because the page cannot derive it from the URI. Several providers
 * publish a series of one address, so a link that knows the provider names it.
 */
export function fixingSeriesPath(uri: string, label?: string, provider?: string): string {
    let address = `${PATHS.fixingSeries}?uri=${encodeURIComponent(uri)}`;
    if (label !== undefined && label !== '') address += `&label=${encodeURIComponent(label)}`;
    if (provider !== undefined && provider !== '')
        address += `&provider=${encodeURIComponent(provider)}`;
    return address;
}
