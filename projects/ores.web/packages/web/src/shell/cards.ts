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

import type { IconName } from '../ui/Icon.js';
import { DEPLOYMENT_READ } from '@ores/contracts';
import { PERMISSION, PRODUCED_OBJECT_READS } from '../access/permissions.js';
import { PATHS } from './paths.js';
import type { MenuItem } from './areas.js';

/**
 * Every card of the application, defined once.
 *
 * A card leads to one screen. An area page draws the cards of its area, and
 * Home draws the same cards as shortcuts, so a screen has the same name, the
 * same line about it and the same glyph wherever it is offered. A screen that
 * needs a read says so here, and the read decides who sees the card.
 */
export interface CardDef extends Pick<MenuItem, 'permission'> {
    readonly titleKey: string;
    readonly bodyKey: string;
    readonly to: string;
    readonly icon: IconName;
    /**
     * The key of the title the screen draws, when it is not the card's own key.
     * A file card names its screen word for word, so a test holds the two
     * texts equal in every language.
     */
    readonly screenTitleKey?: string;
    /**
     * A workflow card starts a guided run of steps and not a screen. Its title
     * is a verb and its object, and it wears its own hue and a tag.
     */
    readonly kind?: 'workflow';
    /**
     * The screen card a workflow acts on. The workflow is listed on that
     * screen, in its Workflows menu, and not on the area page. A workflow with
     * no such screen is drawn in the area's Workflows group.
     */
    readonly on?: string;
}

export const CARDS = {
    secrets: {
        titleKey: 'vault.secrets.title',
        bodyKey: 'vault.secrets.lead',
        to: PATHS.secrets,
        icon: 'locked',
        screenTitleKey: 'vault.secrets.title',
        // The vault's own read, which only the platform super administrator
        // holds today, so the card is drawn for that account alone.
        permission: 'vault::secrets:read',
    },
    coverage: {
        titleKey: 'dq.library.title',
        bodyKey: 'dq.library.lead',
        to: PATHS.dataQualityCoverage,
        icon: 'record',
        screenTitleKey: 'dq.library.title',
        // The roster asks for this one read, so the card asks for it too.
        permission: 'dq::datasets:read',
    },
    dqPublications: {
        titleKey: 'dq.publications.title',
        bodyKey: 'dq.publications.lead',
        to: PATHS.dataQualityPublications,
        icon: 'document',
        screenTitleKey: 'dq.publications.title',
        // The history is the run log, which the publications read answers.
        permission: 'dq::publications:read',
    },
    publish: {
        titleKey: 'dq.publish.card.title',
        bodyKey: 'dq.publish.card.lead',
        to: PATHS.dataQualityPublish,
        icon: 'add',
        // A publish is a run of steps rather than a form, so the card says so.
        kind: 'workflow',
        permission: 'dq::datasets:write',
    },
    blotter: {
        titleKey: 'trading.blotter.title',
        bodyKey: 'trading.blotter.lead',
        to: PATHS.blotter,
        icon: 'document',
        permission: 'trading::trade_summaries:read',
    },
    parties: {
        titleKey: 'home.tenant.parties',
        bodyKey: 'home.tenant.partiesBody',
        to: PATHS.parties,
        icon: 'party',
        permission: 'refdata::parties:read',
        screenTitleKey: 'parties.title',
    },
    newParty: {
        titleKey: 'home.tenant.newParty',
        bodyKey: 'home.tenant.newPartyBody',
        to: PATHS.newParty,
        icon: 'add',
        permission: 'refdata::parties:write',
        kind: 'workflow',
        on: 'parties',
    },
    onboardCounterparty: {
        titleKey: 'home.tenant.counterpartyOnboard',
        bodyKey: 'home.tenant.counterpartyOnboardBody',
        to: PATHS.onboardCounterparty,
        icon: 'people',
        permission: 'refdata::counterparties:write',
        kind: 'workflow',
        on: 'parties',
    },
    books: {
        titleKey: 'refdata.area.screens.books',
        bodyKey: 'refdata.area.screens.booksBody',
        to: PATHS.books,
        icon: 'record',
        permission: 'refdata::books:read',
        screenTitleKey: 'refdata.books.listTitle',
    },
    portfolios: {
        titleKey: 'refdata.area.screens.portfolios',
        bodyKey: 'refdata.area.screens.portfoliosBody',
        to: PATHS.portfolios,
        icon: 'database',
        permission: 'refdata::portfolios:read',
        screenTitleKey: 'refdata.portfolios.title',
    },
    portfolioTree: {
        titleKey: 'refdata.area.screens.portfolioTree',
        bodyKey: 'refdata.area.screens.portfolioTreeBody',
        to: PATHS.portfolioTree,
        icon: 'apps',
        permission: 'refdata::portfolios:read',
        screenTitleKey: 'refdata.portfolios.tree.title',
    },
    bookStructure: {
        titleKey: 'home.tenant.bookStructure',
        bodyKey: 'home.tenant.bookStructureBody',
        to: PATHS.bookStructure,
        icon: 'database',
        kind: 'workflow',
        on: 'books',
    },
    currencies: {
        titleKey: 'refdata.area.screens.currencies',
        bodyKey: 'refdata.area.screens.currenciesBody',
        to: '/refdata/currencies',
        icon: 'currency',
        screenTitleKey: 'refdata.currencies.title',
    },
    currencyPairs: {
        titleKey: 'refdata.area.screens.currencyPairs',
        bodyKey: 'refdata.area.screens.currencyPairsBody',
        to: '/refdata/currency-pairs',
        icon: 'pairs',
        screenTitleKey: 'refdata.pairs.title',
    },
    deskGroups: {
        titleKey: 'refdata.area.screens.deskGroups',
        bodyKey: 'refdata.area.screens.deskGroupsBody',
        to: '/refdata/desk-groups',
        icon: 'desk',
        screenTitleKey: 'refdata.deskGroups.title',
    },
    calendars: {
        titleKey: 'refdata.area.screens.calendars',
        bodyKey: 'refdata.area.screens.calendarsBody',
        to: '/refdata/calendars',
        icon: 'calendar',
        screenTitleKey: 'refdata.calendars.title',
    },
    conventions: {
        titleKey: 'refdata.area.screens.conventions',
        bodyKey: 'refdata.area.screens.conventionsBody',
        to: PATHS.conventions,
        icon: 'document',
        screenTitleKey: 'refdata.conventions.title',
    },
    conventionAuthoring: {
        titleKey: 'home.tenant.conventions',
        bodyKey: 'home.tenant.conventionsBody',
        to: PATHS.conventionAuthoring,
        icon: 'document',
        kind: 'workflow',
        on: 'conventions',
    },
    tenors: {
        titleKey: 'refdata.area.screens.tenors',
        bodyKey: 'refdata.area.screens.tenorsBody',
        to: PATHS.tenors,
        icon: 'document',
        screenTitleKey: 'refdata.tenors.title',
    },
    tenorAuthoring: {
        titleKey: 'home.tenant.tenors',
        bodyKey: 'home.tenant.tenorsBody',
        to: PATHS.tenorAuthoring,
        icon: 'document',
        kind: 'workflow',
        on: 'tenors',
    },
    classifications: {
        titleKey: 'refdata.classifications.title',
        bodyKey: 'refdata.area.classificationsBody',
        to: '/refdata/classifications',
        icon: 'classification',
        screenTitleKey: 'refdata.classifications.title',
    },
    marketReadiness: {
        titleKey: 'marketdata.readiness.title',
        bodyKey: 'marketdata.readiness.lead',
        to: PATHS.marketReadiness,
        icon: 'chart',
        permission: PERMISSION.marketReadinessRead,
        screenTitleKey: 'marketdata.readiness.title',
    },
    marketHealth: {
        titleKey: 'marketdata.health.title',
        bodyKey: 'marketdata.health.lead',
        to: PATHS.marketHealth,
        icon: 'chart',
        permission: PRODUCED_OBJECT_READS,
        screenTitleKey: 'marketdata.health.title',
    },
    synthetic: {
        titleKey: 'marketdata.area.screens.synthetic',
        bodyKey: 'marketdata.area.screens.syntheticBody',
        to: PATHS.synthetic,
        icon: 'chart',
        permission: [
            'synthetic::fx_spot_generation_configs:read',
            'synthetic::ir_curve_generation_configs:read',
        ],
        screenTitleKey: 'marketdata.synthetic.title',
    },
    subscriptions: {
        titleKey: 'marketdata.area.screens.subscriptions',
        bodyKey: 'marketdata.area.screens.subscriptionsBody',
        to: PATHS.subscriptions,
        icon: 'document',
        permission: 'marketdata::subscriptions:read',
        screenTitleKey: 'marketdata.subscriptions.title',
    },
    curveFamilies: {
        titleKey: 'marketdata.curveFamilies.title',
        bodyKey: 'marketdata.curveFamilies.cardBody',
        to: PATHS.curveFamilies,
        icon: 'document',
        permission: 'marketdata::curve_publishes:read',
        screenTitleKey: 'marketdata.curveFamilies.title',
    },
    curveBlueprints: {
        titleKey: 'marketdata.curveBlueprints.title',
        bodyKey: 'marketdata.curveBlueprints.lead',
        to: PATHS.curveBlueprints,
        icon: 'document',
        permission: 'refdata::ir_curve_bootstrap_configs:read',
        screenTitleKey: 'marketdata.curveBlueprints.title',
    },
    connectivity: {
        titleKey: 'marketdata.connectivity.title',
        bodyKey: 'marketdata.connectivity.lead',
        to: PATHS.connectivity,
        icon: 'document',
        permission: 'marketdata::providers:read',
        screenTitleKey: 'marketdata.connectivity.title',
    },
    identityShapes: {
        titleKey: 'marketdata.identityShapes.title',
        bodyKey: 'marketdata.identityShapes.lead',
        to: PATHS.identityShapes,
        icon: 'document',
        permission: 'marketdata::series_identity_shapes:read',
        screenTitleKey: 'marketdata.identityShapes.title',
    },
    fixingObservations: {
        titleKey: 'marketdata.fixingObservations.title',
        bodyKey: 'marketdata.fixingObservations.lead',
        to: PATHS.fixingObservations,
        icon: 'chart',
        permission: 'marketdata::market_fixings:read',
        screenTitleKey: 'marketdata.fixingObservations.title',
    },
    publicRates: {
        titleKey: 'marketdata.publicRates.title',
        bodyKey: 'marketdata.publicRates.lead',
        to: PATHS.publicRates,
        icon: 'chart',
        permission: 'marketdata::providers:read',
        screenTitleKey: 'marketdata.publicRates.title',
    },
    calibration: {
        titleKey: 'marketdata.calibration.title',
        bodyKey: 'marketdata.calibration.lead',
        to: PATHS.calibration,
        icon: 'chart',
        permission: 'synthetic::fx_spot_generation_configs:write',
        screenTitleKey: 'marketdata.calibration.title',
    },
    instruments: {
        titleKey: 'marketdata.instruments.title',
        bodyKey: 'marketdata.instruments.lead',
        to: PATHS.instruments,
        icon: 'chart',
        permission: 'marketdata::market_observations:read',
        screenTitleKey: 'marketdata.instruments.title',
    },
    rateLadder: {
        titleKey: 'marketdata.rateLadder.title',
        bodyKey: 'marketdata.rateLadder.lead',
        to: PATHS.rateLadder,
        icon: 'chart',
        permission: 'marketdata::market_observations:read',
        screenTitleKey: 'marketdata.rateLadder.title',
    },
    quotes: {
        titleKey: 'marketdata.quotes.title',
        bodyKey: 'marketdata.quotes.lead',
        to: PATHS.quotes,
        icon: 'chart',
        permission: 'marketdata::market_observations:read',
        screenTitleKey: 'marketdata.quotes.title',
    },
    fxMontage: {
        titleKey: 'marketdata.fxMontage.title',
        bodyKey: 'marketdata.fxMontage.lead',
        to: PATHS.fxMontage,
        icon: 'chart',
        permission: 'marketdata::market_observations:read',
        screenTitleKey: 'marketdata.fxMontage.title',
    },
    publishedCurves: {
        titleKey: 'marketdata.published.title',
        bodyKey: 'marketdata.published.lead',
        to: PATHS.publishedCurves,
        icon: 'chart',
        permission: 'marketdata::curve_snapshots:read',
        screenTitleKey: 'marketdata.published.title',
    },
    publications: {
        titleKey: 'marketdata.publications.title',
        bodyKey: 'marketdata.publications.lead',
        to: PATHS.publications,
        icon: 'chart',
        permission: 'marketdata::publications:read',
        screenTitleKey: 'marketdata.publications.title',
    },
    publishedSurfaces: {
        titleKey: 'marketdata.surfaces.title',
        bodyKey: 'marketdata.surfaces.lead',
        to: PATHS.publishedSurfaces,
        icon: 'chart',
        permission: 'marketdata::fx_vol_surface_publishes:read',
        screenTitleKey: 'marketdata.surfaces.title',
    },
    publishedIrSurfaces: {
        titleKey: 'marketdata.irSurfaces.title',
        bodyKey: 'marketdata.irSurfaces.lead',
        to: PATHS.publishedIrSurfaces,
        icon: 'chart',
        permission: 'marketdata::ir_vol_surface_publishes:read',
        screenTitleKey: 'marketdata.irSurfaces.title',
    },
    fxForwards: {
        titleKey: 'marketdata.fxForwards.title',
        bodyKey: 'marketdata.fxForwards.lead',
        to: PATHS.fxForwards,
        icon: 'chart',
        permission: 'marketdata::market_observations:read',
        screenTitleKey: 'marketdata.fxForwards.title',
    },
    curveEvolution: {
        titleKey: 'market.evolution.title',
        bodyKey: 'marketdata.area.screens.evolutionBody',
        to: '/market-data/evolution',
        icon: 'chart',
        permission: 'marketdata::curve_snapshots:read',
        screenTitleKey: 'market.evolution.title',
    },
    people: {
        titleKey: 'access.hub.staff',
        bodyKey: 'access.hub.staffBody',
        to: PATHS.people,
        icon: 'person',
        permission: ['iam::accounts:read', 'iam::organisation:read'],
        screenTitleKey: 'access.people.title',
    },
    hierarchy: {
        titleKey: 'access.hub.hierarchy',
        bodyKey: 'access.hub.hierarchyBody',
        to: PATHS.hierarchy,
        icon: 'people',
        permission: ['iam::accounts:read', 'iam::organisation:read'],
        screenTitleKey: 'access.hub.hierarchy',
    },
    roles: {
        titleKey: 'home.tenant.roles',
        bodyKey: 'home.tenant.rolesBody',
        to: PATHS.roles,
        icon: 'access',
        permission: 'iam::roles:read',
        screenTitleKey: 'access.roles.title',
    },
    rescue: {
        titleKey: 'home.tenant.rescue',
        bodyKey: 'home.tenant.rescueBody',
        to: PATHS.rescue,
        icon: 'unlock',
        permission: 'iam::accounts:lock',
        screenTitleKey: 'rescue.title',
    },
    authorisationQueue: {
        titleKey: 'operations.screens.authorisationQueue',
        bodyKey: 'operations.screens.authorisationQueueBody',
        to: PATHS.authorisationQueue,
        icon: 'record',
        permission: 'trading::trade_summaries:read',
        screenTitleKey: 'operations.authorisationQueue.title',
    },
    fixingsManager: {
        titleKey: 'operations.screens.fixingsManager',
        bodyKey: 'operations.screens.fixingsManagerBody',
        to: PATHS.fixingsManager,
        icon: 'record',
        permission: 'marketdata::party_fixings:read',
        screenTitleKey: 'operations.fixingsManager.title',
    },
    services: {
        titleKey: 'operations.screens.services',
        bodyKey: 'operations.screens.servicesBody',
        to: '/operations/services',
        icon: 'server',
        permission: DEPLOYMENT_READ,
        screenTitleKey: 'operations.services.title',
    },
    grid: {
        titleKey: 'operations.screens.grid',
        bodyKey: 'operations.screens.gridBody',
        to: '/operations/grid',
        icon: 'apps',
        permission: 'compute::grid_samples:read',
        screenTitleKey: 'operations.grid.title',
    },
    housekeeping: {
        titleKey: 'operations.screens.housekeeping',
        bodyKey: 'operations.screens.housekeepingBody',
        to: PATHS.housekeeping,
        icon: 'trend',
        permission: 'scheduler::job_instances:read',
        screenTitleKey: 'operations.housekeeping.title',
    },
    bus: {
        titleKey: 'operations.screens.bus',
        bodyKey: 'operations.screens.busBody',
        to: '/operations/bus',
        icon: 'bus',
        permission: DEPLOYMENT_READ,
        screenTitleKey: 'operations.bus.title',
    },
    logs: {
        titleKey: 'operations.screens.logs',
        bodyKey: 'operations.screens.logsBody',
        to: '/operations/logs',
        icon: 'log',
        permission: DEPLOYMENT_READ,
        screenTitleKey: 'operations.logs.title',
    },
    signIns: {
        titleKey: 'home.tenant.audit',
        bodyKey: 'home.tenant.auditBody',
        to: PATHS.signIns,
        icon: 'record',
        permission: ['iam::sessions:read', 'iam::login_info:read'],
        screenTitleKey: 'auditSignIns.title',
    },
    agentGrants: {
        titleKey: 'agentGrantsAdmin.card',
        bodyKey: 'agentGrantsAdmin.cardBody',
        to: PATHS.agentGrants,
        icon: 'access',
        permission: PERMISSION.agentGrantsRead,
        screenTitleKey: 'agentGrantsAdmin.title',
    },
    marketDataFeeds: {
        titleKey: 'operations.screens.feeds',
        bodyKey: 'operations.screens.feedsBody',
        to: PATHS.marketDataFeeds,
        icon: 'server',
        permission: 'marketdata::feeds:read',
        screenTitleKey: 'operations.feeds.title',
    },
    versions: {
        titleKey: 'operations.screens.versions',
        bodyKey: 'operations.screens.versionsBody',
        to: '/operations/versions',
        icon: 'history',
        screenTitleKey: 'operations.versions.title',
    },
    reports: {
        titleKey: 'reporting.area.screens.reports',
        bodyKey: 'reporting.area.screens.reportsBody',
        to: PATHS.reports,
        icon: 'chart',
        permission: 'reporting::report_definitions:read',
        screenTitleKey: 'reporting.title',
    },
    pricingEngines: {
        titleKey: 'reporting.area.screens.pricingEngines',
        bodyKey: 'reporting.area.screens.pricingEnginesBody',
        to: PATHS.pricingEngines,
        icon: 'pairs',
        permission: 'analytics::pricing_model_configs:read',
        screenTitleKey: 'pricingEngines.title',
    },
    sensitivityTemplates: {
        titleKey: 'reporting.area.screens.sensitivityTemplates',
        bodyKey: 'reporting.area.screens.sensitivityTemplatesBody',
        to: PATHS.sensitivityTemplates,
        icon: 'pairs',
        permission: 'analytics::sensitivity_templates:read',
        screenTitleKey: 'sensitivityTemplates.title',
    },
    /*
     * The card asks for the code its own screen is opened by; the list behind it
     * also reads the curve definitions to count the curves of each row. Member
     * holds both, so the door and the screen agree today. A custom role that
     * holds one and not the other sees the card and then the route's refusal,
     * which is the route's answer to give.
     */
    curveConfigurations: {
        titleKey: 'reporting.area.screens.curveConfigurations',
        bodyKey: 'reporting.area.screens.curveConfigurationsBody',
        to: PATHS.curveConfigurations,
        icon: 'chart',
        permission: 'refdata::curve_configurations:read',
        screenTitleKey: 'curveConfiguration.list.title',
    },
    /*
     * The cuts, and the kinds of cut a report may select. A person who asks what
     * a number was computed from looks where the reports are, so the cuts sit in
     * the reporting area; the kinds are a lookup the take and the resolution
     * read, so they sit in Reference data.
     */
    cuts: {
        titleKey: 'reporting.area.screens.cuts',
        bodyKey: 'reporting.area.screens.cutsBody',
        to: PATHS.cuts,
        icon: 'record',
        permission: PERMISSION.cutsRead,
        screenTitleKey: 'cuts.title',
    },
    cutTypes: {
        titleKey: 'refdata.area.screens.cutTypes',
        bodyKey: 'refdata.area.screens.cutTypesBody',
        to: PATHS.cutTypes,
        icon: 'apps',
        permission: PERMISSION.cutKindsRead,
        screenTitleKey: 'cuts.types.title',
    },
    engineSettings: {
        titleKey: 'reporting.area.screens.engineSettings',
        bodyKey: 'reporting.area.screens.engineSettingsBody',
        to: PATHS.engineSettings,
        icon: 'apps',
        permission: 'reporting::engine_settings:read',
        screenTitleKey: 'engineSettings.title',
    },
    pricingEngineAuthoring: {
        titleKey: 'pricingEngines.workflows.author',
        bodyKey: 'pricingEngines.workflows.authorBody',
        to: PATHS.pricingEngineAuthoring,
        icon: 'document',
        kind: 'workflow',
        on: 'pricingEngines',
        permission: 'analytics::pricing_model_configs:write',
    },
    tenants: {
        titleKey: 'home.system.tenants',
        bodyKey: 'home.system.tenantsLead',
        to: '/tenants',
        icon: 'party',
        permission: DEPLOYMENT_READ,
        screenTitleKey: 'tenants.title',
    },
    myAccess: {
        titleKey: 'home.tenant.access',
        bodyKey: 'home.tenant.accessBody',
        to: '/access',
        icon: 'person',
        screenTitleKey: 'access.mine.title',
    },
    security: {
        titleKey: 'home.tenant.security',
        bodyKey: 'home.tenant.securityBody',
        to: '/security',
        icon: 'locked',
        screenTitleKey: 'security.title',
    },
} as const satisfies Record<string, CardDef>;

export type CardId = keyof typeof CARDS;

/** A named run of an area's cards, which the area page draws under one heading. */
export interface CardGroup {
    readonly nameKey: string;
    readonly cards: readonly CardId[];
}

/**
 * The groups of the market data area, in the order the page draws them: what
 * the market is, what the platform builds, what arrives, how a build is
 * defined, and where the data comes from. Each card of the area is in one
 * group and in no other.
 */
const MARKETDATA_GROUPS = [
    { nameKey: 'marketdata.area.groups.overview', cards: ['marketHealth', 'marketReadiness'] },
    {
        nameKey: 'marketdata.area.groups.produced',
        cards: [
            'publishedCurves',
            'fxForwards',
            'publishedSurfaces',
            'publishedIrSurfaces',
            'publications',
            'curveEvolution',
        ],
    },
    {
        nameKey: 'marketdata.area.groups.arrivals',
        cards: [
            'quotes',
            'fxMontage',
            'rateLadder',
            'fixingObservations',
            'publicRates',
            'instruments',
        ],
    },
    {
        nameKey: 'marketdata.area.groups.method',
        cards: ['curveFamilies', 'curveBlueprints', 'calibration', 'identityShapes'],
    },
    {
        nameKey: 'marketdata.area.groups.sources',
        cards: ['synthetic', 'subscriptions', 'connectivity'],
    },
] as const satisfies readonly CardGroup[];

/**
 * The cards of each area, in the order the area page draws them: the screens,
 * then the workflows that have no screen to be listed on. An area with groups
 * draws a heading above each; the others have none. A workflow is told from a
 * screen by its hue and its tag.
 */
export const AREA_CARDS = {
    refdata: [
        'parties',
        'currencies',
        'currencyPairs',
        'deskGroups',
        'calendars',
        'classifications',
        'tenors',
        'conventions',
        'cutTypes',
        'books',
        'portfolios',
        'portfolioTree',
    ],
    organisation: ['people', 'hierarchy', 'roles', 'rescue'],
    marketdata: MARKETDATA_GROUPS.flatMap((group): readonly CardId[] => group.cards),
    operations: [
        'authorisationQueue',
        'fixingsManager',
        'services',
        'grid',
        'bus',
        'housekeeping',
        'logs',
        'signIns',
        'agentGrants',
        'versions',
        'marketDataFeeds',
        'secrets',
    ],
    reporting: [
        'reports',
        'cuts',
        'pricingEngines',
        'sensitivityTemplates',
        'curveConfigurations',
        'conventions',
        'engineSettings',
    ],
    dq: ['coverage', 'dqPublications', 'publish'],
    tenants: ['tenants'],
    trading: ['blotter', 'authorisationQueue'],
} as const satisfies Record<string, readonly CardId[]>;

export type CardArea = keyof typeof AREA_CARDS;

/** The groups an area's page draws its cards in. An area with none draws one run. */
export const AREA_GROUPS: Partial<Record<CardArea, readonly CardGroup[]>> = {
    marketdata: MARKETDATA_GROUPS,
};

/** The address of each area's page, which is also the start of every address inside it. */
export const AREA_PAGE: Record<CardArea, string> = {
    refdata: PATHS.refdata,
    organisation: PATHS.organisation,
    marketdata: '/market-data',
    operations: PATHS.operations,
    reporting: PATHS.reporting,
    dq: PATHS.dataQuality,
    tenants: '/tenants',
    trading: PATHS.trading,
};

/** The cards of a person's own account, which Home offers beside the areas. */
export const ACCOUNT_CARDS: readonly CardId[] = ['myAccess', 'security'];

/** The definition of one card. */
export function cardOf(id: CardId): CardDef {
    return CARDS[id];
}

/**
 * The area a card's screen belongs to. A workflow listed on the screen it acts
 * on has no area page of its own, so its area is that screen's. A card of a
 * person themselves has none.
 */
export function screenAreaOf(id: CardId): CardArea | undefined {
    const on = (CARDS[id] as CardDef).on;
    return areaOfCard(id) ?? (on === undefined ? undefined : areaOfCard(on as CardId));
}

/** The area whose page draws this card, or undefined for a card outside the areas. */
export function areaOfCard(id: CardId): CardArea | undefined {
    return (Object.keys(AREA_CARDS) as CardArea[]).find((area) =>
        (AREA_CARDS[area] as readonly CardId[]).includes(id),
    );
}

/**
 * A folder card: the card of an area, which opens that area's page of cards.
 * Its name and its address are the menu entry's, so the menu and Home cannot
 * differ. Home draws one for each entry of the menu except Home.
 */
export interface FolderDef {
    readonly to: string;
    readonly bodyKey: string;
    readonly icon: IconName;
    /** Whether the card opens a page of the server rather than a screen of this one. */
    readonly external?: boolean;
}

export const FOLDERS: readonly FolderDef[] = [
    { to: PATHS.refdata, bodyKey: 'refdata.area.lead', icon: 'database' },
    { to: PATHS.organisation, bodyKey: 'access.hub.lead', icon: 'people' },
    { to: '/market-data', bodyKey: 'home.party.marketdataBody', icon: 'chart' },
    { to: PATHS.trading, bodyKey: 'trading.area.lead', icon: 'document' },
    { to: '/requests', bodyKey: 'inbox.queue.lead', icon: 'document' },
    { to: PATHS.operations, bodyKey: 'operations.hub.description', icon: 'server' },
    { to: PATHS.reporting, bodyKey: 'reporting.area.lead', icon: 'chart' },
    { to: PATHS.dataQuality, bodyKey: 'dq.area.lead', icon: 'database' },
    { to: '/development', bodyKey: 'development.lead', icon: 'apps' },
    { to: '/swagger', bodyKey: 'shell.api.lead', icon: 'server', external: true },
    { to: '/tenants', bodyKey: 'home.system.tenantsLead', icon: 'party' },
];

/** The workflows listed on a screen: those that act on it. */
export function workflowsOn(screen: CardId): readonly CardId[] {
    return (Object.keys(CARDS) as CardId[]).filter((id) => (CARDS[id] as CardDef).on === screen);
}
