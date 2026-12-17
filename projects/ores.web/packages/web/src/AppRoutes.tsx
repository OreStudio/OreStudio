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

import { useEffect, useRef, useState, type ReactNode } from 'react';
import {
    Navigate,
    Route,
    Routes,
    useLocation,
    useNavigate,
    useParams,
    useSearchParams,
} from 'react-router';
import { CardScreen } from './shell/CardScreen.js';
import { MOVED, PATHS, takeCutPath } from './shell/paths.js';
import { useQuery } from '@tanstack/react-query';
import { api } from './api/client.js';
import { useTranslation } from './i18n/Provider.js';
import { AreaTrail } from './shell/AreaTrail.js';
import { useBootstrap, type BootstrapState } from './session/BootstrapProvider.js';
import { EntityEventsProvider } from './events/EntityEvents.js';
import { useSession, type SessionState } from './session/SessionProvider.js';
import { useSite } from './session/SiteProvider.js';
import { ErrorBoundary } from './components/ErrorBoundary.js';
import { ErrorBanner } from './components/ErrorBanner.js';
import { ToastViewport } from './ui/Toasts.js';
import { setupAnswerStep } from './session/setupAnswer.js';
import { useJourneyServer } from './journeys/server.js';
import { FirstRunJourney } from './journeys/FirstRunJourney.js';
import { NewTenantJourney } from './journeys/NewTenantJourney.js';
import { NewPartyJourney } from './journeys/NewPartyJourney.js';
import { CounterpartyJourney } from './journeys/CounterpartyJourney.js';
import { useCounterpartyServer } from './journeys/counterpartyServer.js';
import { ConventionJourney } from './journeys/ConventionJourney.js';
import { useConventionsServer } from './journeys/conventionsServer.js';
import { TenorJourney } from './journeys/TenorJourney.js';
import { useTenorsServer } from './journeys/tenorsServer.js';
import { BookStructureJourney } from './journeys/BookStructureJourney.js';
import { useBooksServer } from './journeys/booksServer.js';
import { SignUpJourney } from './journeys/SignUpJourney.js';
import { TenantSetupJourney } from './journeys/TenantSetupJourney.js';
import { AppShell } from './components/AppShell.js';
import type { ShellWidth } from './shell/layout.js';
import { PublicShell } from './components/PublicShell.js';
import { AuditPage } from './pages/AuditPage.js';
import { AgentGrantsAdminPage } from './access/AgentGrantsAdminPage.js';
import { HomePage } from './pages/HomePage.js';
import { DevelopmentArea } from './development/DevelopmentArea.js';
import { DocPage } from './development/DocPage.js';
import { ScenarioPage } from './development/ScenarioPage.js';
import { OperationsArea } from './operations/OperationsArea.js';
import { BusPage } from './operations/BusPage.js';
import { EvolutionPage } from './market/EvolutionPage.js';
import { SeriesPage } from './market/SeriesPage.js';
import { GridNodePage } from './operations/GridNodePage.js';
import { GridAppVersionPage } from './operations/GridAppVersionPage.js';
import { GridJobPage } from './operations/GridJobPage.js';
import { GridPage } from './operations/GridPage.js';
import { LogsPage } from './operations/LogsPage.js';
import { HousekeepingPage } from './operations/HousekeepingPage.js';
import { HousekeepingTablesPage } from './operations/HousekeepingTablesPage.js';
import { HousekeepingCapacityPage } from './operations/HousekeepingCapacityPage.js';
import { HousekeepingStorePage } from './operations/HousekeepingStorePage.js';
import {
    AuthorisationQueuePage,
    AuthorisationRequestPage,
} from './operations/AuthorisationQueuePage.js';
import { ServicesPage } from './operations/ServicesPage.js';
import { ServiceCataloguePage } from './operations/ServiceCataloguePage.js';
import { ConnectivityPage } from './marketdata/ConnectivityPage.js';
import { IdentityShapePage, IdentityShapesPage } from './marketdata/IdentityShapesPage.js';
import { FixingObservationsPage } from './marketdata/FixingObservationsPage.js';
import { FixingsManagerPage } from './operations/FixingsManagerPage.js';
import { FixingSeriesPage } from './marketdata/FixingSeriesPage.js';
import { MarketDataFeedsPage } from './operations/MarketDataFeedsPage.js';
import { PublicRatesPage } from './marketdata/PublicRatesPage.js';
import { PublicRatesPublisherPage } from './marketdata/PublicRatesPublisherPage.js';
import {
    CalibrationFeedPage,
    CalibrationPage,
    CalibrationPolicyPage,
} from './marketdata/calibration/CalibrationPages.js';
import { VersionsPage } from './operations/VersionsPage.js';
import { RescuePage } from './pages/RescuePage.js';
import { SecurityPage } from './pages/SecurityPage.js';
import { MyAccessPage } from './access/MyAccessPage.js';
import { WhereIWorkPage } from './membership/WhereIWorkPage.js';
import { ReportingLinesPage } from './membership/ReportingLinesPage.js';
import { OrganisationPage } from './access/OrganisationPage.js';
import { RouteTrail } from './log/RouteTrail.js';
import { PeoplePage } from './access/PeoplePage.js';
import { FirstAvailable, Requires } from './access/Requires.js';
import { RefusalGuard } from './access/RefusalGuard.js';
import { NEEDS } from './access/screens.js';
import { StaffOfMyParties } from './membership/StaffOfMyParties.js';
import { PersonPage } from './access/PersonPage.js';
import { RolePage } from './access/RolePage.js';
import { SignOffPage } from './access/SignOffPage.js';
import { RolesPage } from './access/RolesPage.js';
import { RequestPage } from './inbox/RequestPage.js';
import { RequestStoryPage } from './inbox/RequestStoryPage.js';
import { RequestsPage } from './inbox/RequestsPage.js';
import { ClassificationListPage } from './refdata/ClassificationListPage.js';
import { ClassificationRowPage } from './refdata/ClassificationRowPage.js';
import { ClassificationsPage } from './refdata/ClassificationsPage.js';
import { RefdataPage } from './refdata/RefdataPage.js';
import { DqArea } from './dq/DqArea.js';
import { CoveragePage } from './dq/CoveragePage.js';
import { DatasetPage } from './dq/DatasetPage.js';
import { PublicationRunPage } from './dq/PublicationRunPage.js';
import { DqPublicationsPage } from './dq/DqPublicationsPage.js';
import { PublishBundlePage } from './dq/PublishBundlePage.js';
import { PublishStartPage } from './dq/PublishStartPage.js';
import { SecretsPage } from './vault/SecretsPage.js';
import { SecretPage } from './vault/SecretPage.js';
import { ConsumersPage } from './vault/ConsumersPage.js';
import { CurrenciesPage, CurrencyImportPage, CurrencyPage } from './refdata/currencies.js';
import { BookTradePage } from './trading/BookTradePage.js';
import { BlotterPage } from './trading/BlotterPage.js';
import { GroupStructuresPage } from './trading/GroupStructuresPage.js';
import { StructurePage } from './trading/StructurePage.js';
import { TradePage } from './trading/TradePage.js';
import { TradingPage } from './trading/TradingPage.js';
import { CalendarPage, CalendarsPage } from './refdata/calendars.js';
import { TenorResolutionPage } from './refdata/TenorResolutionPage.js';
import { CurrencyPairPage, CurrencyPairsPage } from './refdata/currencyPairs.js';
import { ConventionDocumentsPage, ConventionKindsPage } from './refdata/conventions.js';
import { ConventionRecordPage } from './refdata/ConventionRecordPage.js';
import { DeskGroupPage, DeskGroupsPage } from './refdata/deskGroups.js';
import { MarketDataPage } from './marketdata/MarketDataPage.js';
import { FxForwardLadderPage } from './marketdata/FxForwardLadderPage.js';
import { InstrumentFinderPage } from './marketdata/InstrumentFinderPage.js';
import { RateLadderPage } from './marketdata/RateLadderPage.js';
import { FxMontagePage } from './marketdata/FxMontagePage.js';
import { QuotesPage } from './marketdata/QuotesPage.js';
import { MarketHealthPage } from './marketdata/MarketHealthPage.js';
import { MarketReadinessPage } from './marketdata/MarketReadinessPage.js';
import { CurveAnalyticsPage } from './marketdata/CurveAnalyticsPage.js';
import { PublishedCurvePage } from './marketdata/PublishedCurvePage.js';
import { PublicationPage } from './marketdata/PublicationPage.js';
import { PublicationsPage } from './marketdata/PublicationsPage.js';
import { PublishedCurvesPage } from './marketdata/PublishedCurvesPage.js';
import { PublishedIrSurfacePage } from './marketdata/PublishedIrSurfacePage.js';
import { SurfaceResolutionPage } from './marketdata/SurfaceResolutionPage.js';
import { PublishedIrSurfacesPage } from './marketdata/PublishedIrSurfacesPage.js';
import { PublishedSurfacePage } from './marketdata/PublishedSurfacePage.js';
import { PublishedSurfacesPage } from './marketdata/PublishedSurfacesPage.js';
import { CurveBlueprintsPage, CurveBlueprintPage } from './marketdata/curveBlueprints.js';
import { CurveFamiliesPage } from './marketdata/CurveFamiliesPage.js';
import { SubscriptionsPage } from './marketdata/SubscriptionsPage.js';
import { FxFeedPage } from './marketdata/synthetic/fxFeeds.js';
import { IrFeedPage } from './marketdata/synthetic/irFeeds.js';
import { VolFeedPage } from './marketdata/synthetic/volFeeds.js';
import { LatentObjectPage } from './marketdata/synthetic/market/LatentObjectPage.js';
import { VolViewPage } from './marketdata/synthetic/viewFeeds.js';
import { VolContributorPage } from './marketdata/synthetic/volContributors.js';
import { SyntheticScreen } from './marketdata/synthetic/SyntheticScreen.js';
import { TenantAccountPage } from './access/TenantAccountPage.js';
import { BookPage, BooksPage } from './refdata/books.js';
import { PortfolioPage, PortfolioTreePage, PortfoliosPage } from './refdata/portfolios.js';
import { ProductPage } from './trading/ProductPage.js';
import { CounterpartyPage } from './refdata/CounterpartyPage.js';
import { PartiesPage, PartyPage } from './refdata/parties.js';
import { ConfigurationPage } from './reporting/ConfigurationPage.js';
import { CurveConfigurationPage } from './curveConfiguration/CurveConfigurationPage.js';
import { CurveConfigurationsPage } from './curveConfiguration/CurveConfigurationsPage.js';
import { EngineSettingsPage } from './engineSettings/EngineSettingsPage.js';
import { EngineSettingsRecordPage } from './engineSettings/EngineSettingsRecordPage.js';
import { PricingEnginesPage } from './pricingEngines/PricingEnginesPage.js';
import { PricingEnginePage } from './pricingEngines/PricingEnginePage.js';
import { PricingEngineImportPage } from './pricingEngines/PricingEngineImportPage.js';
import { PricingEngineJourney } from './pricingEngines/PricingEngineJourney.js';
import { SensitivityTemplatesPage } from './sensitivityTemplates/SensitivityTemplatesPage.js';
import { SensitivityTemplatePage } from './sensitivityTemplates/SensitivityTemplatePage.js';
import { ReportPage } from './reporting/ReportPage.js';
import { ReportRunPage, ReportRunRedirect } from './reporting/ReportRunPage.js';
import { RunFilePage } from './reporting/RunFilePage.js';
import { ReportingPage } from './reporting/ReportingPage.js';
import { ReportsPage } from './reporting/ReportsPage.js';
import { CutsPage } from './reporting/cuts/CutsPage.js';
import { CutPage } from './reporting/cuts/CutPage.js';
import { TakeCutPage } from './reporting/cuts/TakeCutPage.js';
import { CutTypesPage } from './reporting/cuts/CutTypesPage.js';
import { CutTypePage } from './reporting/cuts/CutTypePage.js';
import { ProfilePage } from './pages/ProfilePage.js';
import { TenantPage } from './pages/TenantPage.js';
import { TenantRunPage } from './pages/TenantRunPage.js';
import { SetupReportPage } from './shell/SetupReport.js';
import { TenantsPage } from './pages/TenantsPage.js';
import { SignInPage, type SignInPageProps } from './pages/SignInPage.js';
import { CONSENT_PATH, ConsentPage, ConsentRefused } from './pages/ConsentPage.js';
import { oauthConsent } from './api/oauthConsent.js';
import { AwaitingAuthorisation } from './access/AwaitingAuthorisation.js';
import { Button, Notice } from './ui/Primitives.js';
import type { Account, PartySummary, SessionView } from '@ores/wire-protocol/browser';
import type { EnvironmentView } from '@ores/contracts';

/**
 * The route table, and the gate that keeps an installation on its setup screen.
 *
 * The gate is the whole reason this is a function of two states rather than a
 * component that reads them: "while the deployment is not set up, the setup
 * page is the only page" is a rule, and a rule a test cannot call is a rule
 * nobody has checked. `ConnectedApp` below is the wiring.
 *
 * A deployment with no administrator has nobody to sign in as, so every path
 * renders the first run journey rather than redirecting to a setup path: there
 * is nothing else to be at, and a redirect leaves a URL somebody can share that
 * leads nowhere. Creating the administrator closes that question but not the
 * job, so the gate carries further reasons to stay. The first is that the
 * journey has begun in this browser, which holds the rail until the person
 * finishes. The second is that a system administrator is signed in and the
 * system provisioner wizard has not recorded that it finished: a first-run
 * installation may keep only the system tenant, and the wizard signs the person
 * out at the end, so the flag is read through their session while they have
 * one. The third is a session whose tenant is still bootstrapping, which holds
 * the browser on the tenant setup screen: the fact comes from the tenant's own
 * lifecycle status, so it reads the same in every party of the tenant. A
 * visitor with no session is never held, and neither is a session in a tenant
 * that has finished its run or whose deployment kept no tenant of its own: the
 * deployment's lacking a tenant of its own is not a reason to hold the rail.
 * The deployment's own state is what survives a reload; the tab's memory only
 * outlives the run.
 */
export interface AppRoutesProps {
    readonly gate: BootstrapState;
    readonly session: SessionState;
    /** The first run journey, which only the wiring can reach the server for. */
    readonly journey: ReactNode;
    /**
     * The tenant setup screen, which a signed-in tenant administrator runs.
     *
     * It follows the run the tenant owns, and the gate holds that administrator
     * on it until the run records its finish.
     */
    readonly tenantSetupJourney: ReactNode;
    /**
     * The new tenant journey, which a signed-in administrator runs.
     *
     * It is a route rather than a gate: the installation is already set up, so
     * the person arrives at it from a screen and leaves it for one.
     */
    readonly newTenantJourney: ReactNode;
    /**
     * The new party journey, which a tenant administrator runs.
     *
     * It is a route for the same reason, and it is the tenant's own: the
     * session already names the tenant, so the journey adds a party to it
     * rather than asking which one.
     */
    readonly newPartyJourney: ReactNode;
    /**
     * The counterparty onboarding screen, which a tenant administrator or an
     * Operations account runs.
     *
     * It is a route for the same reason the party journey is: the session
     * already names the tenant, and the person arrives at it from a screen and
     * leaves it for one.
     */
    readonly counterpartyJourney: ReactNode;
    /**
     * The party details screen, which a tenant administrator runs to correct
     * one of the tenant's own parties.
     *
     * It is a route for the same reason the counterparty screen is: the session
     * already names the tenant.
     */
    /**
     * The book structure screen, which a tenant administrator runs to place
     * books in portfolios and classify them.
     *
     * It is a route for the same reason the party screens are: the session
     * already names the tenant.
     */
    readonly bookStructureJourney: ReactNode;
    /**
     * The instrument convention screen, which a person who maintains reference
     * data runs to author the terms ORE uses for one instrument.
     */
    readonly conventionJourney: ReactNode;
    /**
     * The tenor resolution screen, which a person who maintains reference data
     * runs to author the tenors and the conventions that resolve them.
     */
    readonly tenorJourney: ReactNode;
    /**
     * The registration door, which a visitor with no account runs.
     *
     * It is a route rather than a gate for the same reason the other two are:
     * the installation is set up, and this is a screen a person arrives at from
     * the sign-in dialog and leaves for it.
     */
    readonly signUpJourney: ReactNode;
    /** Whether that journey is running, which keeps the browser on its rail. */
    readonly journeyInProgress: boolean;
    /**
     * The signed-in person's own account, when the wiring has read it.
     *
     * The shell's account menu shows their name and picture from it, and the
     * profile screen is the one place that changes both.
     */
    readonly self?: Account | null;
    /**
     * The environment the deployment serves, when the wiring has read it.
     *
     * Every shell states it in the footer beside the two builds, so a person
     * can tell which checkout they are pointed at and whether it is
     * production.
     */
    readonly environment?: EnvironmentView | undefined;
    readonly onSignIn: SignInPageProps['onSignIn'];
    readonly onChooseParty: SignInPageProps['onChooseParty'];
    /** Whether the person is at the sign-in form because their session ended under them. */
    readonly sessionEnded?: boolean;
    readonly onSignOut: () => void;
    readonly onSwitchParty: (partyId: string) => Promise<void>;
    readonly onRetryBootstrap: () => void;
}

export function AppRoutes({
    gate,
    session,
    journey,
    tenantSetupJourney,
    newTenantJourney,
    newPartyJourney,
    counterpartyJourney,
    bookStructureJourney,
    conventionJourney,
    tenorJourney,
    signUpJourney,
    journeyInProgress,
    self,
    environment,
    onSignIn,
    onChooseParty,
    sessionEnded = false,
    onSignOut,
    onSwitchParty,
    onRetryBootstrap,
}: AppRoutesProps): ReactNode {
    const shell: ShellActions = { onSignOut, onSwitchParty, self: self ?? null, environment };
    const { t } = useTranslation();

    if (gate.status === 'loading' || session.status === 'loading') {
        return <Centred>{t('common.loading')}</Centred>;
    }

    if (gate.status === 'unreachable') {
        return (
            <Centred>
                <div className="w-full max-w-[420px]">
                    <Notice tone="error">{t('gate.unreachable', { reason: gate.reason })}</Notice>
                    <div className="flex justify-center">
                        <Button variant="secondary" onClick={onRetryBootstrap}>
                            {t('gate.retry')}
                        </Button>
                    </div>
                </div>
            </Centred>
        );
    }

    /*
     * The two setup flags are settings, and settings are read through a session,
     * while the rest of the bootstrap answer is read without one. So an answer
     * that names no account, or one the session has since left, says nothing
     * about the account in hand: acting on it would read a deployment that has
     * never been set up and put the wizard in front of somebody who has just
     * finished it. The answer is on its way, and nothing is decided until it
     * arrives.
     */
    const signedInAccountId = session.status === 'authenticated' ? session.session.accountId : '';
    if (gate.accountId !== signedInAccountId) {
        return <Centred>{t('common.loading')}</Centred>;
    }

    /*
     * A system administrator resuming a provisioner wizard that has not
     * recorded its finish stays on the rail. The mode is the session's own,
     * read from the login answer rather than derived from the tenant here.
     */
    const resumingSystemSetup =
        session.status === 'authenticated' &&
        session.session.mode === 'system-administration' &&
        !gate.onboardingComplete;

    /*
     * A session whose tenant is still bootstrapping stays on the tenant setup
     * screen. The fact is the session's, taken from the tenant's own lifecycle
     * status when the session opened, so it reads the same in every party of
     * the tenant. The setting this replaces lived under the tenant's system
     * party, and a session in any other party read it as unfinished forever.
     * The system tenant is never bootstrapping, so a super administrator is
     * never held here.
     */
    const resumingTenantSetup =
        session.status === 'authenticated' && session.session.tenantBootstrapping;

    /*
     * A person whose account waits for a decision holds a session that reaches
     * only their own state, so every route but the screen that states the wait
     * would answer with a refusal about a permission they do not hold. The wait
     * is therefore a place the person stays rather than one screen among many,
     * and it is stated for what it is: the identity was accepted and the access
     * is somebody's decision.
     */
    const awaiting =
        session.status === 'authenticated' && session.session.awaitingAuthorisation
            ? session.session
            : undefined;

    /*
     * The wait is decided before any rail. The setup flags are settings, and a
     * session with no permission is refused the read, so the answer says the
     * setup has not finished whether it has or not: a rail drawn from it would
     * hand the wizard to a person who may do none of its steps.
     */
    if (awaiting !== undefined) {
        return (
            <Routes>
                <Route
                    path="*"
                    element={
                        <PublicShell serverVersion={gate.version} environment={environment}>
                            <AwaitingAuthorisation
                                tenantName={awaiting.tenantName}
                                onSignOut={() => void onSignOut()}
                            />
                        </PublicShell>
                    }
                />
            </Routes>
        );
    }

    /*
     * A session with no party, for an account that does not wait, is a sign-in
     * that still owes a choice. It is asked here and before any rail, because
     * nothing the person may do is decided until the session acts for a party.
     * The sign-in page draws it, so the choice is one screen however the person
     * signed in.
     */
    if (session.status === 'authenticated' && session.session.party === null) {
        return (
            <Routes>
                <Route
                    path="*"
                    element={
                        <PublicShell serverVersion={gate.version} environment={environment}>
                            <SignInPage
                                onSignIn={onSignIn}
                                onChooseParty={onChooseParty}
                                owedChoice={{
                                    parties: session.session.availableParties,
                                    lifetimeSeconds: session.session.accessLifetimeSeconds,
                                }}
                            />
                        </PublicShell>
                    }
                />
            </Routes>
        );
    }

    /*
     * A rail is the one public screen somebody can be signed in on, so it
     * carries the way out a signed-in person owes. A setup that cannot be
     * finished, or a session the deployment has forgotten, must not be a room
     * with no door.
     */
    const railActions =
        session.status === 'authenticated' ? (
            <Button variant="secondary" onClick={() => void onSignOut()}>
                {t('nav.signOut')}
            </Button>
        ) : undefined;

    if (gate.inBootstrapMode || resumingSystemSetup || journeyInProgress) {
        return (
            <Routes>
                <Route
                    path="*"
                    element={
                        <PublicShell
                            wide
                            serverVersion={gate.version}
                            environment={environment}
                            actions={railActions}
                        >
                            {journey}
                        </PublicShell>
                    }
                />
            </Routes>
        );
    }

    if (resumingTenantSetup) {
        return (
            <Routes>
                <Route
                    path="*"
                    element={
                        <PublicShell
                            wide
                            serverVersion={gate.version}
                            environment={environment}
                            actions={railActions}
                        >
                            {tenantSetupJourney}
                        </PublicShell>
                    }
                />
            </Routes>
        );
    }

    return (
        <Routes>
            <Route
                path="/login"
                element={
                    session.status === 'authenticated' ? (
                        <Navigate to="/" replace />
                    ) : (
                        <PublicShell serverVersion={gate.version} environment={environment}>
                            <SignInPage
                                onSignIn={onSignIn}
                                onChooseParty={onChooseParty}
                                sessionEnded={sessionEnded}
                            />
                        </PublicShell>
                    )
                }
            />
            {/*
             * A client that asks to act for a person sends the browser here.
             * A visitor signs in at this address, so the request is still in
             * it when the session opens.
             */}
            <Route
                path="/consent"
                element={
                    <ConsentGate
                        authenticated={session.status === 'authenticated'}
                        refusal={(code) => (
                            <PublicShell serverVersion={gate.version} environment={environment}>
                                <ConsentRefused code={code} />
                            </PublicShell>
                        )}
                        visitor={
                            <PublicShell serverVersion={gate.version} environment={environment}>
                                <SignInPage
                                    onSignIn={onSignIn}
                                    onChooseParty={onChooseParty}
                                    sessionEnded={sessionEnded}
                                />
                            </PublicShell>
                        }
                        decide={signedIn(gate.version, session, shell, () => (
                            <ConsentPage />
                        ))}
                    />
                }
            />
            <Route
                path="/signup"
                element={
                    session.status === 'authenticated' ? (
                        <Navigate to="/" replace />
                    ) : (
                        <PublicShell wide serverVersion={gate.version} environment={environment}>
                            {signUpJourney}
                        </PublicShell>
                    )
                }
            />
            <Route
                path="/"
                element={
                    <ResumeConsent authenticated={session.status === 'authenticated'}>
                        {signedIn(gate.version, session, shell, (view) => (
                            <HomePage
                                username={view.username}
                                email={view.email}
                                tenantName={view.tenantName}
                                partyName={view.party.name}
                                mode={view.mode}
                                self={shell.self}
                            />
                        ))}
                    </ResumeConsent>
                }
            />
            {/*
             * The roster is a table, so it takes the room it is given: a list
             * bounded at the width a form wants leaves a dead margin on either
             * side of nothing.
             */}
            <Route
                path="/tenants"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <TenantsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/security"
                element={signedIn(gate.version, session, shell, (view) => (
                    <SecurityPage session={view} />
                ))}
            />
            {/*
             * The member's own profile, and the administrator's way into
             * somebody else's. It is one screen because it is one record: the
             * panels are the ones the person themselves sees, and the search
             * above them is the only difference.
             */}
            <Route
                path="/profile"
                element={signedIn(gate.version, session, shell, (view) => (
                    <ProfilePage session={view} />
                ))}
            />
            {/*
             * The administrator's half of the credentials topic. It is a
             * screen of its own rather than a panel beside Security, because
             * it acts on somebody else's account and Security is the member's
             * own.
             */}
            <Route
                path={PATHS.rescue}
                element={signedIn(gate.version, session, shell, () => (
                    <RescuePage />
                ))}
            />
            {/*
             * The record of what happened: the tenant's sessions, their
             * activity and the sign-ins that failed. It is the administrator's
             * third screen rather than a panel of Security, because it reads
             * the tenant and not the member.
             */}
            <Route
                path={PATHS.signIns}
                element={signedIn(gate.version, session, shell, () => (
                    <AuditPage />
                ))}
            />
            {/*
             * Every LLM agent grant in the administrator's parties. The
             * person's own grants are a panel of Security; this reads the
             * tenant's.
             */}
            <Route
                path={PATHS.agentGrants}
                element={signedIn(gate.version, session, shell, () => (
                    <Requires needs={NEEDS.agentGrants} screen={t('agentGrantsAdmin.title')}>
                        <AgentGrantsAdminPage />
                    </Requires>
                ))}
            />
            {/*
             * The development area: the tests a tester can run. No route here is
             * gated, and the menu draws the entry for everybody, because a trader
             * may run test scenarios. The BFF answers not found when it has no
             * doc root, and the screen says so.
             */}
            <Route
                path="/development"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DevelopmentArea />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/development/tests/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ScenarioPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/development/docs/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DocPage />
                    ),
                    'workspace',
                )}
            />
            {/*
             * The operations area: its hub, the versions screen the prototype
             * established, and the services, grid, bus and logs screens. No
             * route here is gated: any signed-in person who knows the URL
             * reaches them, and the menus decide only what is offered, not who
             * may look. The services, grid, bus and logs reads are refused by
             * their BFF routes unless the session acts on the deployment, so
             * that reachability is enforced where the data is. The hub, the
             * roster, the grid, the bus and the logs are grids, so they take
             * the width; the versions panels are a column of detail, so they
             * keep the default.
             */}
            <Route
                path="/operations"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <OperationsArea />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/services"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ServicesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/services/catalogue"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ServiceCataloguePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/services/catalogue/:serviceName"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ServiceCataloguePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.connectivity}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ConnectivityPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.identityShapes}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <IdentityShapesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.identityShapes}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <IdentityShapePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.fixingObservations}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FixingObservationsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.fixingSeries}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FixingSeriesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.publicRates}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublicRatesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.calibration}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalibrationPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.calibration}/:assetClass`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalibrationPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.calibration}/:assetClass/feeds/:configId`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalibrationFeedPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.calibration}/:assetClass/policy`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalibrationPolicyPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publicRates}/:publisher`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublicRatesPublisherPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.marketDataFeeds}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <MarketDataFeedsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/grid"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <GridPage mode={view.mode} parties={view.availableParties} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/grid/report-runs/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ReportRunRedirect />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/grid/app-versions/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <GridAppVersionPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/grid/jobs/:workunitId"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <GridJobPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/grid/nodes/:hostId"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <GridNodePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/bus"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <BusPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.housekeeping}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <HousekeepingPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.housekeepingCapacity}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <HousekeepingCapacityPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.housekeepingTables}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <HousekeepingTablesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.housekeeping}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <HousekeepingStorePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/logs"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <LogsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.authorisationQueue}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <AuthorisationQueuePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.fixingsManager}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FixingsManagerPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.authorisationQueue}/:requestId`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <AuthorisationRequestPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.subscriptions}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <SubscriptionsPage partyId={view.party.id} mode={view.mode} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.publishedCurves}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedCurvesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.publishedSurfaces}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedSurfacesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publishedSurfaces}/:blueprintId/:asOf`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedSurfacePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.publishedIrSurfaces}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedIrSurfacesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publishedIrSurfaces}/:blueprintId/resolve`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <SurfaceResolutionPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publishedIrSurfaces}/:blueprintId/:asOf`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedIrSurfacePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.publications}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublicationsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publications}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublicationPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.instruments}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <InstrumentFinderPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.rateLadder}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <RateLadderPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.quotes}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <QuotesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.fxMontage}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FxMontagePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.curveAnalytics}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveAnalyticsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.fxForwards}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FxForwardLadderPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.curveFamilies}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveFamiliesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.curveBlueprints}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveBlueprintsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.curveBlueprints}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveBlueprintPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.publishedCurves}/:curve`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishedCurvePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/market-data/evolution"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <EvolutionPage partyId={view.party.id} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/market-data/series"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <SeriesPage partyId={view.party.id} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/operations/versions"
                element={signedIn(gate.version, session, shell, (view, serverVersion) => (
                    <VersionsPage session={view} serverVersion={serverVersion} />
                ))}
            />
            <Route
                path="/tenants/new"
                element={signedIn(gate.version, session, shell, () => (
                    <NewTenantScreen>{newTenantJourney}</NewTenantScreen>
                ))}
            />
            <Route
                path="/setup-report"
                element={signedIn(gate.version, session, shell, () => (
                    <SetupReportPage />
                ))}
            />
            <Route
                path="/tenants/runs/:instanceId"
                element={signedIn(gate.version, session, shell, () => (
                    <TenantRunPage />
                ))}
            />
            <Route
                path="/tenants/:code/people/:username"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <TenantAccountPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/tenants/:code"
                element={signedIn(gate.version, session, shell, () => (
                    <TenantPage />
                ))}
            />
            <Route
                path={`${PATHS.counterparties}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CounterpartyPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.books}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <BooksPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.books}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <BookPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.portfolios}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PortfoliosPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.portfolios}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PortfolioPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.portfolioTree}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PortfolioTreePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.parties}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PartiesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.parties}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PartyPage />
                    ),
                    'workspace',
                )}
            />
            {/*
             * Reporting, the area and its screens: the area page draws the
             * cards of the area, the list is the reports the session's parties
             * run, and the third route is one definition's page, named by its
             * id because its name is shared across parties. Each screen sits
             * under the address of its area. The list and the page are tables,
             * so they take the width.
             */}
            <Route
                path={PATHS.reporting}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ReportingPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.reports}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ReportsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/reporting/runs/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ReportRunPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/reporting/runs/:id/files/:file"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <RunFilePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.reports}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ReportPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.pricingEngines}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PricingEnginesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.pricingEngines}/import`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PricingEngineImportPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.pricingEngineAuthoring}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="pricingEngineAuthoring">
                        <PricingEngineJourney />
                    </CardScreen>
                ))}
            />
            <Route
                path={PATHS.engineSettings}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <EngineSettingsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.engineSettings}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <EngineSettingsRecordPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.pricingEngines}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PricingEnginePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.curveConfigurations}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveConfigurationsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.curveConfigurations}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurveConfigurationPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.sensitivityTemplates}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <SensitivityTemplatesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.sensitivityTemplates}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <SensitivityTemplatePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.cuts}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CutsPage />
                    ),
                    'workspace',
                )}
            />
            {/*
             * The take is the one route under the cuts that is not a record, so
             * it is declared before the record's own address: a person opening
             * the flow is not opening a cut called "take".
             */}
            <Route
                path={takeCutPath()}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <TakeCutPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.cuts}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CutPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.cutTypes}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CutTypesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.cutTypes}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CutTypePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.configurations}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ConfigurationPage />
                    ),
                    'workspace',
                )}
            />
            {/*
             * Access: a person's own roles, and the administrator's people and
             * role catalogue. The lists are tables, so they take the width.
             */}
            <Route
                path="/access"
                element={signedIn(gate.version, session, shell, (view) => (
                    <MyAccessPage tenantName={view.tenantName} />
                ))}
            />
            {/*
             * Membership: the parties the signed-in person works in. The
             * reporting line is the tenant administrator's screen and sits
             * beside this one.
             */}
            <Route
                path="/where-i-work"
                element={signedIn(gate.version, session, shell, (view) => (
                    <WhereIWorkPage
                        tenantName={view.tenantName}
                        username={view.username}
                        email={view.email}
                        actingPartyId={view.party.id}
                        onSwitchParty={shell.onSwitchParty}
                    />
                ))}
            />
            <Route
                path={PATHS.hierarchy}
                element={signedIn(gate.version, session, shell, (view) => (
                    <Requires needs={NEEDS.hierarchy} screen={t('access.hub.hierarchy')}>
                        <ReportingLinesPage me={view.username} />
                    </Requires>
                ))}
            />
            <Route
                path="/organisation"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <OrganisationPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.people}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <FirstAvailable
                            screen={t('access.hub.staff')}
                            variants={[
                                { needs: NEEDS.people, screen: <PeoplePage mode={view.mode} /> },
                                { needs: NEEDS.staffOfMyParties, screen: <StaffOfMyParties /> },
                            ]}
                        />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.people}/:username`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <PersonPage me={view.username} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.people}/:username/sign-off`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <SignOffPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <RefdataPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.dataQuality}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DqArea />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.dataQualityCoverage}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CoveragePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.dataQualityPublish}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishStartPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.dataQualityPublications}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DqPublicationsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.dataQualityPublications}/:instance`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublicationRunPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.dataQualityPublish}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <PublishBundlePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.dataQualityDatasets}/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DatasetPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.secretsConsumers}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.vaultSecrets} screen={t('vault.consumers.title')}>
                            <ConsumersPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.secrets}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.vaultSecrets} screen={t('vault.secrets.title')}>
                            <SecretsPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.secrets}/:name`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.vaultSecrets} screen={t('vault.secrets.title')}>
                            <SecretPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/market-data"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <MarketDataPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.marketHealth}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.marketHealth} screen={t('marketdata.health.title')}>
                            <MarketHealthPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.marketReadiness}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires
                            needs={NEEDS.marketReadiness}
                            screen={t('marketdata.readiness.title')}
                        >
                            <MarketReadinessPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.synthetic}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <SyntheticScreen />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.fxFeed}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <FxFeedPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.irFeed}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <IrFeedPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.volFeed}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <VolFeedPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.latentObject}/:name`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <LatentObjectPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.volView}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <VolViewPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.volContributor}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <VolContributorPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/classifications"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ClassificationsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/classifications/:list"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ClassificationListPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/classifications/:list/:code"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ClassificationRowPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.trading}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <TradingPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.trading}/products/:code`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ProductPage />
                    ),
                    'workspace',
                )}
            />
            <Route path={PATHS.trades} element={<Navigate to={PATHS.blotter} replace />} />
            <Route
                path={PATHS.newTrade}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <BookTradePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.trades}/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <TradePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.blotter}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <BlotterPage />
                    ),
                    'workspace',
                )}
            />
            <Route path={PATHS.structures} element={<Navigate to={PATHS.blotter} replace />} />
            <Route
                path={PATHS.groupStructures}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <GroupStructuresPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.structures}/:reference`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <StructurePage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/currencies"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurrenciesPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/currencies/import"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurrencyImportPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/currencies/:code"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurrencyPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/desk-groups"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DeskGroupsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/desk-groups/:code"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <DeskGroupPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/currency-pairs"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurrencyPairsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/currency-pairs/:code"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CurrencyPairPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/calendars"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalendarsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/refdata/calendars/:code"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <CalendarPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/classifications"
                element={<Navigate to="/refdata/classifications" replace />}
            />
            <Route path="/classifications/:list" element={<ClassificationsRedirect />} />
            <Route
                path={PATHS.roles}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.roles} screen={t('shell.menu.roles')}>
                            <RolesPage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.roles}/:roleId`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <Requires needs={NEEDS.roles} screen={t('shell.menu.roles')}>
                            <RolePage />
                        </Requires>
                    ),
                    'workspace',
                )}
            />
            {/*
             * The approval requests: the administrator's queue, and the screen
             * one request is answered on. Both are tables and bundles, so both
             * take the width.
             */}
            <Route
                path="/requests"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <RequestsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/requests/:id"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    (view) => (
                        <RequestPage me={view.username} />
                    ),
                    'workspace',
                )}
            />
            <Route
                path="/requests/:id/story"
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <RequestStoryPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.newParty}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="newParty">{newPartyJourney}</CardScreen>
                ))}
            />
            <Route
                path={PATHS.onboardCounterparty}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="onboardCounterparty">{counterpartyJourney}</CardScreen>
                ))}
            />
            <Route
                path={PATHS.bookStructure}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="bookStructure">{bookStructureJourney}</CardScreen>
                ))}
            />
            <Route
                path={PATHS.conventions}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ConventionKindsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.conventionAuthoring}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="conventionAuthoring">{conventionJourney}</CardScreen>
                ))}
            />
            <Route
                path={`${PATHS.conventions}/:family`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ConventionDocumentsPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={`${PATHS.conventions}/:family/:id`}
                element={signedIn(
                    gate.version,
                    session,
                    shell,
                    () => (
                        <ConventionRecordPage />
                    ),
                    'workspace',
                )}
            />
            <Route
                path={PATHS.tenors}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="tenors">
                        <TenorResolutionPage />
                    </CardScreen>
                ))}
            />
            <Route
                path={PATHS.tenorAuthoring}
                element={signedIn(gate.version, session, shell, () => (
                    <CardScreen card="tenorAuthoring">{tenorJourney}</CardScreen>
                ))}
            />
            {MOVED.map(([from, to]) => (
                <Route key={from} path={from} element={<Moved to={to} />} />
            ))}
            <Route path="*" element={<Navigate to="/" replace />} />
        </Routes>
    );
}

/** The wiring: the two states, and the actions the screens can take. */
export function ConnectedApp(): ReactNode {
    const { state: gate, recheck, reading } = useBootstrap();
    const {
        state: session,
        ended,
        signIn,
        chooseParty,
        switchParty,
        refresh,
        signOut,
    } = useSession();
    const { environment } = useSite();
    const { t } = useTranslation();
    const server = useJourneyServer();
    const counterpartyServer = useCounterpartyServer();
    const booksServer = useBooksServer();
    const conventionsServer = useConventionsServer();
    const tenorsServer = useTenorsServer();
    const navigate = useNavigate();
    const [journeyInProgress, setJourneyInProgress] = useState(false);
    const username = session.status === 'authenticated' ? session.session.username : '';
    /*
     * The tenant's own party, which an agreement's fixed tenant side names. A
     * visitor with no session cannot reach the journey, so an empty id here is
     * only a screen that has not asked.
     */
    const partyId = session.status === 'authenticated' ? (session.session.party?.id ?? '') : '';
    /*
     * The gate's setup flags are read through the session, and the session they
     * were first read through was nobody's. Signing in changes what that answer
     * means, so the deployment is asked again whenever the answer names an
     * account other than the one in hand. The action is held in a ref so a
     * changed answer cannot ask again by changing the effect's own dependencies,
     * and the account the answer names is what ends the asking.
     *
     * A deployment that answers twice without naming the account this browser
     * holds does not know the session it is being shown, and the browser belongs
     * at the sign-in form: asking a third time would answer the same way, and a
     * screen whose one action cannot succeed is worse than a fresh sign-in. That
     * is what a browser left open across a restart sees, and what a rail nobody
     * can leave turns into.
     */
    const recheckNow = useRef(recheck);
    useEffect(() => {
        recheckNow.current = recheck;
    }, [recheck]);
    const signedInAs = session.status === 'authenticated' ? session.session.accountId : '';
    const askedFor = useRef<string | undefined>(undefined);
    useEffect(() => {
        const step = setupAnswerStep({
            answerAccountId: gate.status === 'ready' ? gate.accountId : signedInAs,
            answerSessionPresent: gate.status === 'ready' && gate.sessionPresent,
            signedInAs,
            reading,
            asked: askedFor.current === signedInAs,
        });
        if (step === 'ask') {
            askedFor.current = signedInAs;
            void recheckNow.current();
            return;
        }
        if (step === 'sign-out') {
            void signOut();
        }
    }, [gate, session, signedInAs, signOut, reading]);
    /*
     * The rail belongs to a setup that has not finished. Once the deployment
     * records that it has, this browser is done with the wizard whatever the tab
     * remembers, so a rail entered on an answer that was still being read cannot
     * hold it on a finished setup.
     */
    useEffect(() => {
        if (gate.status === 'ready' && gate.onboardingComplete) {
            setJourneyInProgress(false);
        }
    }, [gate]);
    /*
     * The signed-in person's own account: the shell's menu shows their name
     * and picture from it, and the profile screen reads the same answer for
     * its panels. A member may not hold the account read the route asks for,
     * so a refused answer is left alone here; the shell falls back to the
     * username and the initials, and the profile screen states the refusal.
     */
    /*
     * A session that still owes a choice of party holds a token that can choose
     * one and do nothing else, so the read would be refused as a session that
     * has ended and would undo the sign-in it belongs to. It waits for the party.
     */
    const choosingParty =
        session.status === 'authenticated' &&
        session.session.party === null &&
        !session.session.awaitingAuthorisation;
    const account = useQuery({
        queryKey: ['account', username],
        queryFn: () => api.account(username),
        enabled: username !== '' && !choosingParty,
        meta: { quiet: true },
    });

    return (
        <>
            {/*
             * The banner stands outside the boundary rather than inside it, so
             * a screen that cannot render at all still leaves what the request
             * said on the page beside the screen that stands in for it.
             */}
            <ErrorBanner />
            <ToastViewport />
            <ErrorBoundary title={t('journey.failedHeading')} hint={t('journey.reloadHint')}>
                <AppRoutes
                    gate={gate}
                    session={session}
                    self={account.data ?? null}
                    environment={environment}
                    journey={
                        <FirstRunJourney
                            server={server}
                            inBootstrapMode={gate.status === 'ready' && gate.inBootstrapMode}
                            signedIn={session.status === 'authenticated'}
                            onStarted={() => setJourneyInProgress(true)}
                            onFinished={() => {
                                setJourneyInProgress(false);
                                /*
                                 * The tenant the journey just made is the fact that
                                 * releases the gate, and this answer is what carries
                                 * it: without asking again the deployment would still
                                 * read as one with no tenant, and the journey would
                                 * keep the browser it has just finished with.
                                 */
                                void recheck();
                            }}
                        />
                    }
                    newTenantJourney={
                        <NewTenantJourney
                            server={server}
                            /*
                             * The journey ends either inside the new tenant or signed
                             * out, and both are places the route table already knows:
                             * the home page sends a signed-out visitor to sign in.
                             */
                            onFinished={() => navigate('/')}
                        />
                    }
                    tenantSetupJourney={
                        <TenantSetupJourney
                            server={server}
                            /*
                             * The run's finish is what makes the tenant active, so
                             * the session is read again rather than trusted: its
                             * answer is what lets this administrator into the
                             * application.
                             */
                            onFinished={() => {
                                void refresh();
                            }}
                        />
                    }
                    newPartyJourney={
                        <NewPartyJourney
                            server={server}
                            /*
                             * The journey ends working as the new party, or at the
                             * screen the person came from; both are the home page.
                             */
                            onFinished={() => navigate('/')}
                        />
                    }
                    signUpJourney={<SignUpJourney server={server} />}
                    counterpartyJourney={
                        <CounterpartyJourney
                            server={counterpartyServer}
                            partyId={partyId}
                            /*
                             * The journey ends at the counterparty list it opened
                             * on, or at the home page a person came from.
                             */
                            onFinished={() => navigate('/')}
                        />
                    }
                    bookStructureJourney={
                        <BookStructureJourney
                            server={booksServer}
                            partyId={partyId}
                            onFinished={() => navigate('/')}
                        />
                    }
                    conventionJourney={
                        <ConventionJourney
                            server={conventionsServer}
                            onFinished={() => navigate(PATHS.conventions)}
                        />
                    }
                    tenorJourney={
                        <TenorJourney
                            server={tenorsServer}
                            onFinished={() => navigate(PATHS.tenors)}
                        />
                    }
                    journeyInProgress={journeyInProgress}
                    onSignIn={signIn}
                    onChooseParty={chooseParty}
                    sessionEnded={ended}
                    onSignOut={() => {
                        void signOut();
                    }}
                    onSwitchParty={switchParty}
                    onRetryBootstrap={() => {
                        void recheck();
                    }}
                />
            </ErrorBoundary>
        </>
    );
}

/**
 * The application shell around a screen, and the guard in front of it.
 *
 * An unauthenticated visitor is sent to the sign-in screen rather than told
 * they may not look: they may, once they have signed in.
 */
/** What the shell around every signed-in screen knows and can do. */
interface ShellActions {
    readonly onSignOut: () => void;
    /**
     * Re-scopes the open session to another of the person's own parties. The
     * Where I work screen is the caller: switching is the session's, so the
     * screen is handed the action rather than reaching for the context.
     */
    readonly onSwitchParty: (partyId: string) => Promise<void>;
    readonly self: Account | null;
    /** The environment the deployment serves, which every shell states. */
    readonly environment: EnvironmentView | undefined;
}

/**
 * The session of an account that works in a party.
 *
 * The screens behind `signedIn` are a party's: they read its name, they scope
 * their reads to it, and they offer no way to work in another. The gate states
 * the two cases that reach this function without one -- a login that still has
 * to choose, and an account that waits for a decision -- so the narrowing is
 * made once, here, rather than every screen proving it again.
 */
export type ActingSessionView = SessionView & { readonly party: PartySummary };

function signedIn(
    serverVersion: string,
    session: SessionState,
    shell: ShellActions,
    screen: (session: ActingSessionView, serverVersion: string) => ReactNode,
    width: ShellWidth = 'column',
): ReactNode {
    if (session.status !== 'authenticated') {
        return <Navigate to="/login" replace />;
    }
    const view = session.session;
    /*
     * The session states the build it was opened against, which is newer than
     * the deployment's first answer; that answer is what a screen has before
     * anybody signs in. The screen and the footer both get this resolved value,
     * so the versions panel cannot state a build the footer disagrees with.
     */
    const version = view.version !== '' ? view.version : serverVersion;
    /*
     * A session that names no party cannot work in one. The two states that
     * reach this function that way are a login that never finished and an
     * account that waits, and the form is where both belong.
     */
    if (view.party === null) {
        return <Navigate to="/login" replace />;
    }
    const acting: ActingSessionView = { ...view, party: view.party };
    return (
        <EntityEventsProvider>
            <RouteTrail />
            <AppShell
                username={acting.username}
                tenantName={acting.tenantName}
                partyName={acting.party.name}
                partyId={acting.party.id}
                onSwitchParty={shell.onSwitchParty}
                mode={acting.mode}
                width={width}
                serverVersion={version}
                environment={shell.environment}
                onSignOut={shell.onSignOut}
                self={shell.self}
            >
                <RefusalGuard>{screen(acting, version)}</RefusalGuard>
            </AppShell>
        </EntityEventsProvider>
    );
}

/** The trail of the journey that adds a tenant: Home, Tenants, Add tenant. */
function NewTenantScreen({ children }: { readonly children: ReactNode }): ReactNode {
    const { t } = useTranslation();
    return (
        <>
            <AreaTrail area="tenants" screen={t('tenants.add')} />
            {children}
        </>
    );
}

function Centred({ children }: { readonly children: ReactNode }): ReactNode {
    return <div className="grid min-h-full place-items-center bg-bg-primary px-5">{children}</div>;
}

/**
 * The consent page's address, for whoever arrives at it. A refusal of the
 * authorization endpoint needs no session. A request does: a visitor gets the
 * sign-in form here, and the request is kept for the tab in case the sign-in
 * leaves the application for a provider.
 */
function ConsentGate({
    authenticated,
    refusal,
    visitor,
    decide,
}: {
    readonly authenticated: boolean;
    readonly refusal: (code: string) => ReactNode;
    readonly visitor: ReactNode;
    readonly decide: ReactNode;
}): ReactNode {
    const [params] = useSearchParams();
    const refused = params.get('refused');
    const request = params.get('request') ?? '';
    useEffect(() => {
        if (!authenticated && refused === null && request !== '') oauthConsent.remember(request);
    }, [authenticated, refused, request]);
    if (refused !== null) return refusal(refused);
    return authenticated ? decide : visitor;
}

/** Sends a person who signed in to decide a client's request back to it. */
function ResumeConsent({
    authenticated,
    children,
}: {
    readonly authenticated: boolean;
    readonly children: ReactNode;
}): ReactNode {
    const pending = authenticated ? oauthConsent.pending() : null;
    if (pending === null) return children;
    return <Navigate to={`${CONSENT_PATH}?request=${encodeURIComponent(pending)}`} replace />;
}

/** The first build's address for one list, kept so a saved link still opens it. */
/** An address a screen had before it moved under its area: go to the new one, keeping what followed it. */
function Moved({ to }: { readonly to: string }): ReactNode {
    const params = useParams();
    const { search } = useLocation();
    const target = to.replace(/:(\w+)/g, (_, name: string) =>
        encodeURIComponent(params[name] ?? ''),
    );
    return <Navigate to={`${target}${search}`} replace />;
}

function ClassificationsRedirect(): ReactNode {
    const { list } = useParams();
    return <Navigate to={`/refdata/classifications/${encodeURIComponent(list ?? '')}`} replace />;
}
